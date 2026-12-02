import copy
import unittest

import chess

from prepare_dataset import (
    group_games,
    limit_replay_buffer,
    remove_duplicate_games,
    validate_game,
)
from validate_dataset import validate_record


def make_test_record():
    board = chess.Board()
    return {
        "game_id": "test-game",
        "ply": 0,
        "fen": board.fen(),
        "policy": {"e2e4": 0.6, "d2d4": 0.4},
        "value": 1.0,
    }


class DatasetTests(unittest.TestCase):
    def test_valid_record(self):
        self.assertTrue(validate_record(make_test_record()))

    def test_invalid_fen(self):
        record = make_test_record()
        record["fen"] = "invalid"
        with self.assertRaises(ValueError):
            validate_record(record)

    def test_illegal_move(self):
        record = make_test_record()
        record["policy"] = {"e2e5": 1.0}
        with self.assertRaises(ValueError):
            validate_record(record)

    def test_policy_normalization(self):
        record = make_test_record()
        record["policy"] = {"e2e4": 0.3}
        with self.assertRaises(ValueError):
            validate_record(record)

    def test_invalid_value(self):
        record = make_test_record()
        record["value"] = 2
        with self.assertRaises(ValueError):
            validate_record(record)

    def test_missing_game_id(self):
        record = make_test_record()
        del record["game_id"]
        with self.assertRaises(ValueError):
            validate_record(record)

    def test_grouping(self):
        first = make_test_record()
        second = copy.deepcopy(first)
        second["game_id"] = "another-game"
        games = group_games([first, second])
        self.assertEqual(len(games), 2)

    def test_duplicate_games(self):
        first = make_test_record()
        second = copy.deepcopy(first)
        second["game_id"] = "duplicate-game"
        games = group_games([first, second])
        unique, duplicates = remove_duplicate_games(games)
        self.assertEqual(len(unique), 1)
        self.assertEqual(duplicates, 1)

    def test_replay_buffer(self):
        games = {}
        for index in range(5):
            record = make_test_record()
            record["game_id"] = str(index)
            games[str(index)] = [record]
        limited = limit_replay_buffer(games, 3)
        self.assertEqual(len(limited), 3)
        self.assertEqual(set(limited), {"2", "3", "4"})

    def test_position_transition(self):
        first = make_test_record()
        board = chess.Board()
        board.push_uci("e2e4")
        second = {
            "game_id": first["game_id"],
            "ply": 1,
            "fen": board.fen(en_passant="fen"),
            "policy": {"e7e5": 1.0},
            "value": -1.0,
        }
        validate_game([first, second])

    def test_inconsistent_outcome(self):
        first = make_test_record()
        board = chess.Board()
        board.push_uci("e2e4")
        second = {
            "game_id": first["game_id"],
            "ply": 1,
            "fen": board.fen(en_passant="fen"),
            "policy": {"e7e5": 1.0},
            "value": 1.0,
        }
        with self.assertRaises(ValueError):
            validate_game([first, second])

    def test_missing_ply(self):
        record = make_test_record()
        record["ply"] = 2
        with self.assertRaises(ValueError):
            validate_game([record])


if __name__ == "__main__":
    unittest.main(verbosity=2)
