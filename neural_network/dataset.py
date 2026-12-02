import json
import chess
import torch
from torch.utils.data import Dataset

from encoding import encode_board, move_to_index, POLICY_SIZE


class ChessDataset(Dataset):
    def __init__(self, file_path):
        self.samples = []
        with open(file_path, "r", encoding="utf-8") as file:
            for line in file:
                if line.strip():
                    self.samples.append(json.loads(line))

    def __len__(self):
        return len(self.samples)

    def __getitem__(self, index):
        sample = self.samples[index]
        board = chess.Board(sample["fen"])
        state = encode_board(board)

        policy = torch.zeros(POLICY_SIZE, dtype=torch.float32)
        for uci, probability in sample["policy"].items():
            move = chess.Move.from_uci(uci)
            if move not in board.legal_moves:
                raise ValueError(f"Illegal training move: {uci}")
            policy[move_to_index(move)] = float(probability)

        if policy.sum().item() <= 0:
            raise ValueError("Policy target cannot be empty")
        policy = policy / policy.sum()

        value = float(sample["value"])
        if not -1.0 <= value <= 1.0:
            raise ValueError("Value target must be between -1 and 1")

        return (
            torch.tensor(state, dtype=torch.float32),
            policy,
            torch.tensor([value], dtype=torch.float32),
        )
