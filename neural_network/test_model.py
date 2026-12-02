import torch
import chess
import numpy as np

from model import AlphaZeroNet
from encoding import (
    encode_board,
    move_to_index,
    POLICY_SIZE,
)
from inference import predict


def assert_test(name, condition):
    if not condition:
        raise AssertionError("FAILED: " + name)
    print("[PASS]", name)


def main():
    print("\nALPHAZERO NEURAL NETWORK TESTS\n")
    device = torch.device("cpu")
    model = AlphaZeroNet().to(device)
    model.eval()
    board = chess.Board()

    encoded = encode_board(board)
    assert_test("Board encoding shape", encoded.shape == (18, 8, 8))

    legal_moves = list(board.legal_moves)
    assert_test("Initial position has 20 legal moves", len(legal_moves) == 20)

    indices = [move_to_index(move) for move in legal_moves]
    assert_test("All initial action indices are unique", len(indices) == len(set(indices)))
    assert_test("Action indices are in range", all(0 <= i < POLICY_SIZE for i in indices))

    input_tensor = torch.tensor(encoded, dtype=torch.float32).unsqueeze(0)
    with torch.no_grad():
        policy_logits, value = model(input_tensor)

    assert_test("Policy output shape", policy_logits.shape == (1, POLICY_SIZE))
    assert_test("Value output shape", value.shape == (1, 1))
    assert_test("Value is within [-1, 1]", -1 <= value.item() <= 1)

    moves, predicted_value = predict(model, board, device)
    assert_test(
        "All predicted moves are legal",
        all(chess.Move.from_uci(item["uci"]) in board.legal_moves for item in moves),
    )
    assert_test(
        "Legal move probabilities sum to one",
        abs(sum(item["prior"] for item in moves) - 1.0) < 1e-5,
    )
    assert_test("Illegal moves are excluded", len(moves) == len(legal_moves))
    assert_test("Predicted value is bounded", -1 <= predicted_value <= 1)

    board.push_uci("e2e4")
    second_encoding = encode_board(board)
    assert_test(
        "Position encoding updates after a move",
        not np.array_equal(encoded, second_encoding),
    )
    print("\nAll neural network tests passed!")


if __name__ == "__main__":
    main()
