import argparse
import json
from pathlib import Path

import matplotlib

matplotlib.use("Agg")

import matplotlib.pyplot as plt


BASE_DIR = Path(__file__).resolve().parent


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument(
        "--history",
        default=str(BASE_DIR / "results/training_history.json"),
    )
    parser.add_argument(
        "--output",
        default=str(BASE_DIR / "results/training_curves.png"),
    )
    args = parser.parse_args()

    with Path(args.history).open("r", encoding="utf-8") as file:
        data = json.load(file)
    history = data.get("history")
    if not isinstance(history, list) or not history:
        raise ValueError("Training history has no epoch records")

    epochs = [record["epoch"] for record in history]
    metrics = [
        ("total_loss", "Total Loss"),
        ("policy_loss", "Policy Loss"),
        ("value_loss", "Value Loss"),
        ("value_mae", "Value MAE"),
    ]
    figure, axes = plt.subplots(2, 2, figsize=(12, 8))
    for axis, (key, title) in zip(axes.flat, metrics):
        training = [record["training"][key] for record in history]
        validation = [record["validation"][key] for record in history]
        axis.plot(epochs, training, marker="o", label="Training")
        axis.plot(epochs, validation, marker="s", label="Validation")
        axis.set_title(title)
        axis.set_xlabel("Epoch")
        axis.set_ylabel(title)
        axis.grid(alpha=0.3)
        axis.legend()

    figure.suptitle("AlphaZero Chess - Neural Network Training")
    figure.tight_layout()
    output = Path(args.output)
    output.parent.mkdir(parents=True, exist_ok=True)
    figure.savefig(output, dpi=300, bbox_inches="tight")
    plt.close(figure)
    print("Training graph saved:", output)


if __name__ == "__main__":
    main()
