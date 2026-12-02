import json
import subprocess
import sys
from pathlib import Path

import chess

BASE_DIR = Path(__file__).resolve().parent


def request(process, payload):
    if process.stdin is None or process.stdout is None:
        raise RuntimeError("Server pipes are unavailable")
    process.stdin.write(json.dumps(payload) + "\n")
    process.stdin.flush()
    line = process.stdout.readline()
    if not line:
        raise RuntimeError("Server stopped unexpectedly")
    return json.loads(line)


def check(name, condition):
    if not condition:
        raise AssertionError(f"FAILED: {name}")
    print(f"[PASS] {name}")


def main():
    process = subprocess.Popen(
        [
            sys.executable,
            "-u",
            str(BASE_DIR / "inference_server.py"),
            "--checkpoint",
            str(BASE_DIR / "checkpoints" / "initial_model.pt"),
        ],
        stdin=subprocess.PIPE,
        stdout=subprocess.PIPE,
        text=True,
        encoding="utf-8",
    )

    try:
        response = request(process, {"command": "ping"})
        check("Server startup", response.get("ok") and response.get("device") == "cpu")

        board = chess.Board()
        response = request(process, {"fen": board.fen()})
        check("Initial position inference", response.get("ok") and len(response["moves"]) == 20)
        check(
            "Policy normalization",
            abs(sum(move["prior"] for move in response["moves"]) - 1.0) < 1e-5,
        )
        check("Value range", -1.0 <= response["value"] <= 1.0)

        predicted = {move["uci"] for move in response["moves"]}
        legal = {move.uci() for move in board.legal_moves}
        check("Legal move masking", predicted == legal)

        board.push_uci("e2e4")
        response = request(process, {"fen": board.fen()})
        check("Persistent server reuse", response.get("ok") and len(response["moves"]) == 20)

        response = request(
            process,
            {"fen": "7k/6Q1/5K2/8/8/8/8/8 b - - 0 1"},
        )
        check(
            "Terminal position evaluation",
            response.get("ok") and response["moves"] == [] and response["value"] == -1.0,
        )

        response = request(process, {"fen": "invalid"})
        check("Invalid FEN handling", not response.get("ok"))
        response = request(process, {"command": "ping"})
        check("Server error recovery", response.get("ok"))

        response = request(process, {"command": "shutdown"})
        check("Graceful shutdown", response.get("ok") and response.get("status") == "shutdown")
        process.wait(timeout=10)
        check("Server exits cleanly", process.returncode == 0)
        print("\nAll Python bridge tests passed!")
    finally:
        if process.poll() is None:
            process.terminate()
            process.wait(timeout=10)


if __name__ == "__main__":
    main()
