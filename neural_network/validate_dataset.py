import argparse
import json
import math
from collections import Counter
from pathlib import Path

import chess


def validate_record(record):
    required = {"game_id", "ply", "fen", "policy", "value"}
    if not isinstance(record, dict):
        raise ValueError("Record must be a JSON object")

    missing = required - record.keys()
    if missing:
        raise ValueError(f"Missing fields: {sorted(missing)}")

    if not isinstance(record["game_id"], str) or not record["game_id"].strip():
        raise ValueError("Invalid game ID")
    if type(record["ply"]) is not int or record["ply"] < 0:
        raise ValueError("Invalid ply")
    if not isinstance(record["fen"], str):
        raise ValueError("Invalid FEN")

    board = chess.Board(record["fen"])
    if not board.is_valid():
        raise ValueError("Invalid chess position")
    if board.is_game_over(claim_draw=True):
        raise ValueError("Terminal training position")

    policy = record["policy"]
    if not isinstance(policy, dict) or not policy:
        raise ValueError("Empty or invalid policy")

    legal_moves = {move.uci() for move in board.legal_moves}
    total = 0.0
    for uci, probability in policy.items():
        if not isinstance(uci, str) or uci not in legal_moves:
            raise ValueError(f"Illegal move: {uci}")
        if isinstance(probability, bool) or not isinstance(probability, (int, float)):
            raise ValueError(f"Invalid probability for move: {uci}")
        probability = float(probability)
        if not math.isfinite(probability):
            raise ValueError("Non-finite probability")
        if not 0 <= probability <= 1:
            raise ValueError("Probability outside valid range")
        total += probability

    if not math.isfinite(total) or abs(total - 1.0) > 1e-5:
        raise ValueError(f"Policy sum is {total}")

    value = record["value"]
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        raise ValueError("Invalid game outcome")
    if not math.isfinite(float(value)) or float(value) not in (-1.0, 0.0, 1.0):
        raise ValueError("Invalid game outcome")

    return True


def validate_file(path):
    path = Path(path)
    if not path.exists():
        raise FileNotFoundError(path)

    valid_records = []
    errors = []
    seen = set()

    with path.open("r", encoding="utf-8") as file:
        for line_number, line in enumerate(file, start=1):
            if not line.strip():
                continue
            try:
                record = json.loads(line)
                validate_record(record)
                key = (record["game_id"], record["ply"])
                if key in seen:
                    raise ValueError("Duplicate game/ply record")
                seen.add(key)
                valid_records.append(record)
            except (json.JSONDecodeError, KeyError, TypeError, ValueError) as error:
                errors.append((line_number, str(error)))

    return valid_records, errors


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--data", default="data/selfplay.jsonl")
    args = parser.parse_args()

    records, errors = validate_file(args.data)
    game_ids = {record["game_id"] for record in records}
    values = Counter(record["value"] for record in records)

    print("\nDATASET VALIDATION")
    print("-----------------------")
    print("Valid records:", len(records))
    print("Invalid records:", len(errors))
    print("Unique games:", len(game_ids))
    print("\nOutcome distribution:")
    print("Win positions:", values[1])
    print("Draw positions:", values[0])
    print("Loss positions:", values[-1])

    for line, error in errors[:20]:
        print(f"Line {line}: {error}")
    if errors:
        raise SystemExit("Dataset validation failed.")
    if not records:
        raise SystemExit("Dataset contains no training records.")

    print("\nDataset validation passed!")


if __name__ == "__main__":
    main()
