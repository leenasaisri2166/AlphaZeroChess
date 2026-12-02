import argparse
import json
import shutil
import subprocess
import sys
from pathlib import Path


BASE_DIR = Path(__file__).resolve().parent
PROJECT_ROOT = BASE_DIR.parent


def find_stack():
    stack = shutil.which("stack")
    if stack:
        return stack
    fallback = Path.home() / "AppData/Roaming/local/bin/stack.exe"
    if fallback.is_file():
        return str(fallback)
    raise FileNotFoundError(
        "Stack executable not found on PATH or in the standard Windows location"
    )


def run_command(command, cwd):
    printable = [str(item) for item in command]
    print("\nExecuting:")
    print(" ".join(printable))
    subprocess.run(printable, cwd=cwd, check=True)


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--games", type=int, default=20)
    parser.add_argument("--simulations", type=int, default=25)
    parser.add_argument("--max-plies", type=int, default=800)
    parser.add_argument("--epochs", type=int, default=5)
    parser.add_argument("--batch-size", type=int, default=16)
    parser.add_argument(
        "--checkpoint",
        default=str(BASE_DIR / "checkpoints/initial_model.pt"),
    )
    parser.add_argument("--smoke-test", action="store_true")
    parser.add_argument("--skip-selfplay", action="store_true")
    args = parser.parse_args()

    if min(args.games, args.simulations, args.max_plies, args.epochs, args.batch_size) <= 0:
        parser.error("Numeric settings must be positive")

    checkpoint = Path(args.checkpoint).resolve()
    if not checkpoint.is_file():
        raise FileNotFoundError(checkpoint)
    candidate = BASE_DIR / "checkpoints/candidate_model.pt"
    if checkpoint == candidate.resolve():
        raise ValueError("Source and candidate checkpoints must differ")

    python = sys.executable
    print("\nALPHAZERO TRAINING CYCLE")

    if not args.skip_selfplay:
        run_command(
            [
                find_stack(),
                "run",
                "selfplay",
                "--",
                args.games,
                args.simulations,
                args.max_plies,
                checkpoint,
            ],
            PROJECT_ROOT,
        )

    run_command([python, "validate_dataset.py"], BASE_DIR)
    run_command(
        [
            python,
            "prepare_dataset.py",
            "--validation-ratio",
            "0.2",
            "--max-positions",
            "10000",
        ],
        BASE_DIR,
    )

    stats_path = BASE_DIR / "data/dataset_stats.json"
    with stats_path.open("r", encoding="utf-8") as file:
        stats = json.load(file)
    training = stats["training"]
    decisive_positions = training["win_positions"] + training["loss_positions"]

    if not args.smoke_test:
        if training["games"] < 5:
            raise RuntimeError("Generate more completed training games")
        if decisive_positions == 0:
            raise RuntimeError(
                "Training split contains only draws. Generate more diverse self-play games."
            )
    else:
        print(
            "WARNING: Smoke-test training only. "
            "Results do not establish chess strength."
        )

    run_command(
        [
            python,
            "train.py",
            "--checkpoint",
            checkpoint,
            "--output",
            candidate,
            "--epochs",
            args.epochs,
            "--batch-size",
            args.batch_size,
        ],
        BASE_DIR,
    )
    run_command([python, "plot_training.py"], BASE_DIR)
    print("\nTRAINING CYCLE COMPLETED")
    print("Candidate model:", candidate)
    print("Next step: evaluate candidate against the source model.")


if __name__ == "__main__":
    main()
