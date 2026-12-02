import argparse
import hashlib
import json
import random
from collections import Counter, defaultdict
from pathlib import Path

import chess

from validate_dataset import validate_file


def write_jsonl(path, records):
    with open(path, "w", encoding="utf-8") as file:
        for record in records:
            file.write(json.dumps(record) + "\n")


def group_games(records):
    games = defaultdict(list)
    for record in records:
        games[record["game_id"]].append(record)
    for game in games.values():
        game.sort(key=lambda record: record["ply"])
    return dict(games)


def game_fingerprint(records):
    positions = [record["fen"] for record in records]
    payload = json.dumps(positions, separators=(",", ":"))
    return hashlib.sha256(payload.encode("utf-8")).hexdigest()


def validate_game(records):
    if not records:
        raise ValueError("Game has no records")

    expected_plies = list(range(len(records)))
    actual_plies = [record["ply"] for record in records]
    if actual_plies != expected_plies:
        raise ValueError("Missing or non-contiguous plies")

    white_results = []
    for record in records:
        board = chess.Board(record["fen"])
        value = float(record["value"])
        white_results.append(value if board.turn == chess.WHITE else -value)
    if len(set(white_results)) != 1:
        raise ValueError("Inconsistent game outcome labels")

    for current, following in zip(records, records[1:]):
        board = chess.Board(current["fen"])
        next_board = chess.Board(following["fen"])
        next_fen = next_board.fen(en_passant="fen")
        matched_move = None

        for move in board.legal_moves:
            board.push(move)
            if board.fen(en_passant="fen") == next_fen:
                matched_move = move
                board.pop()
                break
            board.pop()

        if matched_move is None:
            raise ValueError("Invalid position transition")
        if current["policy"].get(matched_move.uci(), 0) <= 0:
            raise ValueError("Played move has zero probability")


def remove_duplicate_games(games):
    unique = {}
    seen = set()
    duplicates = 0
    for game_id, records in games.items():
        fingerprint = game_fingerprint(records)
        if fingerprint in seen:
            duplicates += 1
            continue
        seen.add(fingerprint)
        unique[game_id] = records
    return unique, duplicates


def limit_replay_buffer(games, max_positions):
    if max_positions <= 0:
        raise ValueError("Replay buffer limit must be positive")

    selected = {}
    total = 0
    for game_id, records in reversed(list(games.items())):
        if total + len(records) > max_positions:
            continue
        selected[game_id] = records
        total += len(records)
    return selected


def dataset_statistics(records):
    values = Counter(record["value"] for record in records)
    return {
        "positions": len(records),
        "games": len({record["game_id"] for record in records}),
        "win_positions": values[1],
        "draw_positions": values[0],
        "loss_positions": values[-1],
    }


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--input", default="data/selfplay.jsonl")
    parser.add_argument("--output-dir", default="data")
    parser.add_argument("--validation-ratio", type=float, default=0.2)
    parser.add_argument("--max-positions", type=int, default=10000)
    parser.add_argument("--seed", type=int, default=42)
    args = parser.parse_args()

    if not 0 < args.validation_ratio < 1:
        raise ValueError("Validation ratio must be between 0 and 1")
    if args.max_positions <= 0:
        raise ValueError("Replay buffer limit must be positive")

    records, errors = validate_file(args.input)
    if errors:
        raise ValueError(f"Dataset has {len(errors)} invalid records")

    games = group_games(records)
    for game_id, game in games.items():
        try:
            validate_game(game)
        except ValueError as error:
            raise ValueError(f"Game {game_id}: {error}") from error

    games, duplicates = remove_duplicate_games(games)
    games = limit_replay_buffer(games, args.max_positions)
    game_ids = list(games)
    if len(game_ids) < 2:
        raise ValueError(
            "At least two unique completed games are required for "
            "train/validation splitting"
        )

    rng = random.Random(args.seed)
    rng.shuffle(game_ids)
    validation_count = max(1, round(len(game_ids) * args.validation_ratio))
    validation_count = min(validation_count, len(game_ids) - 1)
    validation_ids = set(game_ids[:validation_count])
    training_ids = set(game_ids[validation_count:])

    train_records = [
        record
        for game_id, game in games.items()
        if game_id in training_ids
        for record in game
    ]
    validation_records = [
        record
        for game_id, game in games.items()
        if game_id in validation_ids
        for record in game
    ]
    rng.shuffle(train_records)

    output_dir = Path(args.output_dir)
    output_dir.mkdir(parents=True, exist_ok=True)
    write_jsonl(output_dir / "train.jsonl", train_records)
    write_jsonl(output_dir / "validation.jsonl", validation_records)

    statistics = {
        "duplicate_games_removed": duplicates,
        "replay_buffer_limit": args.max_positions,
        "training": dataset_statistics(train_records),
        "validation": dataset_statistics(validation_records),
        "game_overlap": len(training_ids & validation_ids),
    }
    with (output_dir / "dataset_stats.json").open("w", encoding="utf-8") as file:
        json.dump(statistics, file, indent=4)

    print("\nDATASET PREPARATION COMPLETE")
    print(json.dumps(statistics, indent=4))


if __name__ == "__main__":
    main()
