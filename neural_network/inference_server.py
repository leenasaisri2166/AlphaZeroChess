import argparse
import json
import math
import sys
from pathlib import Path

import chess
import torch

from inference import load_model, predict

BASE_DIR = Path(__file__).resolve().parent


def send_response(response):
    print(json.dumps(response, allow_nan=False), flush=True)


def process_request(request, model, device):
    if not isinstance(request, dict):
        raise ValueError("Request must be an object")

    if request.get("command") == "ping":
        return {"ok": True, "status": "ready", "device": str(device)}

    if "fen" not in request:
        raise ValueError("Missing FEN field")

    fen = request["fen"]
    if not isinstance(fen, str):
        raise ValueError("FEN must be a string")

    board = chess.Board(fen)
    if not board.is_valid():
        raise ValueError("Invalid chess position")

    outcome = board.outcome(claim_draw=False)
    if outcome is not None:
        value = 0.0 if outcome.winner is None else (1.0 if outcome.winner == board.turn else -1.0)
        return {"ok": True, "value": value, "moves": []}

    moves, value = predict(model, board, device)
    if not math.isfinite(value) or not -1.0 <= value <= 1.0:
        raise ValueError("Invalid value prediction")

    for move in moves:
        prior = move["prior"]
        if not math.isfinite(prior) or prior < 0:
            raise ValueError("Invalid policy prediction")

    if moves and not math.isclose(sum(move["prior"] for move in moves), 1.0, abs_tol=1e-5):
        raise ValueError("Policy probabilities do not sum to one")

    return {"ok": True, "value": value, "moves": moves}


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument(
        "--checkpoint",
        default=str(BASE_DIR / "checkpoints" / "initial_model.pt"),
    )
    parser.add_argument("--threads", type=int, default=2)
    args = parser.parse_args()
    if args.threads < 1:
        parser.error("--threads must be at least 1")

    torch.set_num_threads(args.threads)
    device = torch.device("cpu")
    model = load_model(args.checkpoint, device)
    model.eval()

    print("Neural inference server ready on CPU", file=sys.stderr, flush=True)
    for line in sys.stdin:
        if not line.strip():
            continue
        try:
            request = json.loads(line)
            if isinstance(request, dict) and request.get("command") == "shutdown":
                send_response({"ok": True, "status": "shutdown"})
                break
            with torch.inference_mode():
                response = process_request(request, model, device)
            send_response(response)
        except Exception as error:
            send_response({"ok": False, "error": str(error)})


if __name__ == "__main__":
    main()
