import argparse
import json
import sys
import chess
import torch
import torch.nn.functional as F

from model import AlphaZeroNet
from encoding import encode_board, encode_legal_moves, move_to_index


def load_model(checkpoint_path, device):
    checkpoint = torch.load(checkpoint_path, map_location=device, weights_only=True)
    architecture = checkpoint.get("architecture", {})
    model = AlphaZeroNet(
        channels=architecture.get("channels", 64),
        residual_blocks=architecture.get("residual_blocks", 4),
    )
    model.load_state_dict(checkpoint["model_state_dict"])
    model.to(device)
    model.eval()
    return model


def predict(model, board, device):
    state = encode_board(board)
    tensor = torch.tensor(state, dtype=torch.float32).unsqueeze(0).to(device)
    legal_mask = encode_legal_moves(board)
    if not legal_mask.any():
        return [], 0.0

    with torch.no_grad():
        logits, value = model(tensor)
        mask_tensor = torch.tensor(legal_mask, dtype=torch.bool, device=device)
        masked_logits = logits[0].masked_fill(~mask_tensor, float("-inf"))
        probabilities = F.softmax(masked_logits, dim=0)

    moves = []
    for move in board.legal_moves:
        index = move_to_index(move)
        moves.append({"uci": move.uci(), "prior": float(probabilities[index].item())})
    moves.sort(key=lambda item: item["prior"], reverse=True)
    return moves, float(value.item())


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--fen", required=True)
    parser.add_argument("--checkpoint", default="checkpoints/best_model.pt")
    args = parser.parse_args()

    device = torch.device("cpu")
    print("Running neural network on CPU", file=sys.stderr)
    board = chess.Board(args.fen)
    if not board.is_valid():
        raise ValueError("Invalid chess position")

    model = load_model(args.checkpoint, device)
    moves, value = predict(model, board, device)
    print(json.dumps({"fen": args.fen, "value": value, "moves": moves}))


if __name__ == "__main__":
    main()
