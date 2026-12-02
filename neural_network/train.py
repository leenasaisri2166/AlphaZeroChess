import argparse
import json
import math
import random
import time
from pathlib import Path

import numpy as np
import torch
import torch.nn.functional as F
from torch.utils.data import DataLoader

from dataset import ChessDataset
from model import AlphaZeroNet


BASE_DIR = Path(__file__).resolve().parent


def set_seed(seed):
    random.seed(seed)
    np.random.seed(seed)
    torch.manual_seed(seed)


def compute_loss(logits, predicted_values, target_policies, target_values):
    log_probabilities = F.log_softmax(logits, dim=1)
    policy_loss = -(target_policies * log_probabilities).sum(dim=1).mean()
    value_loss = F.mse_loss(predicted_values, target_values)
    return policy_loss + value_loss, policy_loss, value_loss


def load_training_model(checkpoint_path, device):
    checkpoint = torch.load(
        checkpoint_path,
        map_location=device,
        weights_only=True,
    )
    architecture = checkpoint.get(
        "architecture",
        {"channels": 64, "residual_blocks": 4},
    )
    model = AlphaZeroNet(**architecture).to(device)
    model.load_state_dict(checkpoint["model_state_dict"])
    return model, architecture, checkpoint.get("epoch", 0)


def run_epoch(model, loader, device, optimizer=None):
    training = optimizer is not None
    model.train(training)
    metrics = {
        "total_loss": 0.0,
        "policy_loss": 0.0,
        "value_loss": 0.0,
        "policy_accuracy": 0.0,
        "value_mae": 0.0,
    }
    total_samples = 0

    with torch.set_grad_enabled(training):
        for states, policies, values in loader:
            states = states.to(device)
            policies = policies.to(device)
            values = values.to(device)
            batch_size = states.size(0)

            if training:
                optimizer.zero_grad()

            logits, predictions = model(states)
            loss, policy_loss, value_loss = compute_loss(
                logits,
                predictions,
                policies,
                values,
            )
            if not torch.isfinite(loss):
                raise RuntimeError("Non-finite training loss detected")

            if training:
                loss.backward()
                torch.nn.utils.clip_grad_norm_(model.parameters(), max_norm=1.0)
                optimizer.step()

            accuracy = (
                logits.argmax(dim=1) == policies.argmax(dim=1)
            ).float().mean()
            value_mae = (predictions - values).abs().mean()

            metrics["total_loss"] += loss.item() * batch_size
            metrics["policy_loss"] += policy_loss.item() * batch_size
            metrics["value_loss"] += value_loss.item() * batch_size
            metrics["policy_accuracy"] += accuracy.item() * batch_size
            metrics["value_mae"] += value_mae.item() * batch_size
            total_samples += batch_size

    if total_samples == 0:
        raise ValueError("Dataset contains no samples")

    return {key: value / total_samples for key, value in metrics.items()}


def save_checkpoint(path, model, architecture, epoch, metrics, source_checkpoint):
    path = Path(path)
    path.parent.mkdir(parents=True, exist_ok=True)
    temporary = path.with_suffix(path.suffix + ".tmp")
    try:
        torch.save(
            {
                "model_state_dict": model.state_dict(),
                "architecture": architecture,
                "epoch": epoch,
                "trained": True,
                "validation_loss": metrics["total_loss"],
                "metrics": metrics,
                "source_checkpoint": str(source_checkpoint),
            },
            temporary,
        )
        temporary.replace(path)
    finally:
        if temporary.exists():
            temporary.unlink()


def train(args):
    set_seed(args.seed)
    torch.set_num_threads(args.threads)
    device = torch.device("cpu")

    print("\nALPHAZERO REINFORCEMENT TRAINING")
    print("--------------------------------")
    print("Device:", device)
    print("CPU threads:", args.threads)

    train_dataset = ChessDataset(args.data)
    validation_dataset = ChessDataset(args.validation)
    if len(train_dataset) == 0:
        raise ValueError("Training dataset is empty")
    if len(validation_dataset) == 0:
        raise ValueError("Validation dataset is empty")

    print("Training positions:", len(train_dataset))
    print("Validation positions:", len(validation_dataset))
    train_loader = DataLoader(
        train_dataset,
        batch_size=args.batch_size,
        shuffle=True,
        num_workers=0,
    )
    validation_loader = DataLoader(
        validation_dataset,
        batch_size=args.batch_size,
        shuffle=False,
        num_workers=0,
    )

    model, architecture, previous_epoch = load_training_model(
        args.checkpoint,
        device,
    )
    optimizer = torch.optim.AdamW(
        model.parameters(),
        lr=args.lr,
        weight_decay=args.weight_decay,
    )

    history = []
    best_validation_loss = float("inf")
    start_time = time.perf_counter()
    baseline = run_epoch(model, validation_loader, device)
    print("\nInitial validation loss:", round(baseline["total_loss"], 6))

    for epoch in range(1, args.epochs + 1):
        epoch_start = time.perf_counter()
        train_metrics = run_epoch(model, train_loader, device, optimizer)
        validation_metrics = run_epoch(model, validation_loader, device)
        elapsed = time.perf_counter() - epoch_start
        history.append(
            {
                "epoch": epoch,
                "global_epoch": previous_epoch + epoch,
                "training": train_metrics,
                "validation": validation_metrics,
                "seconds": elapsed,
            }
        )

        print(f"\nEpoch {epoch}/{args.epochs}")
        print(f"Train loss: {train_metrics['total_loss']:.6f}")
        print(f"Validation loss: {validation_metrics['total_loss']:.6f}")
        print(f"Policy loss: {validation_metrics['policy_loss']:.6f}")
        print(f"Value loss: {validation_metrics['value_loss']:.6f}")
        print(f"Policy agreement: {validation_metrics['policy_accuracy'] * 100:.2f}%")
        print(f"Value MAE: {validation_metrics['value_mae']:.6f}")
        print(f"Epoch time: {elapsed:.2f}s")

        current_loss = validation_metrics["total_loss"]
        if current_loss < best_validation_loss:
            best_validation_loss = current_loss
            save_checkpoint(
                args.output,
                model,
                architecture,
                previous_epoch + epoch,
                validation_metrics,
                args.checkpoint,
            )
            print("Candidate checkpoint saved.")

    total_time = time.perf_counter() - start_time
    results = {
        "device": str(device),
        "source_checkpoint": str(args.checkpoint),
        "candidate_checkpoint": str(args.output),
        "training_positions": len(train_dataset),
        "validation_positions": len(validation_dataset),
        "baseline_validation": baseline,
        "best_validation_loss": best_validation_loss,
        "total_training_seconds": total_time,
        "history": history,
    }
    history_path = Path(args.history)
    history_path.parent.mkdir(parents=True, exist_ok=True)
    with history_path.open("w", encoding="utf-8") as file:
        json.dump(results, file, indent=4)

    print("\nTRAINING COMPLETED")
    print("Best candidate validation loss:", best_validation_loss)
    print("Total training time:", round(total_time, 2), "seconds")
    print("Candidate:", args.output)
    print("Training history:", args.history)
    return results


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--data", default=str(BASE_DIR / "data/train.jsonl"))
    parser.add_argument(
        "--validation",
        default=str(BASE_DIR / "data/validation.jsonl"),
    )
    parser.add_argument(
        "--checkpoint",
        default=str(BASE_DIR / "checkpoints/initial_model.pt"),
    )
    parser.add_argument(
        "--output",
        default=str(BASE_DIR / "checkpoints/candidate_model.pt"),
    )
    parser.add_argument(
        "--history",
        default=str(BASE_DIR / "results/training_history.json"),
    )
    parser.add_argument("--epochs", type=int, default=5)
    parser.add_argument("--batch-size", type=int, default=16)
    parser.add_argument("--lr", type=float, default=0.001)
    parser.add_argument("--weight-decay", type=float, default=0.0001)
    parser.add_argument("--threads", type=int, default=4)
    parser.add_argument("--seed", type=int, default=42)
    args = parser.parse_args()

    if min(args.epochs, args.batch_size, args.threads) <= 0:
        parser.error("Epochs, batch size and threads must be positive")
    if not math.isfinite(args.lr) or args.lr <= 0:
        parser.error("Invalid learning rate")
    if not math.isfinite(args.weight_decay) or args.weight_decay < 0:
        parser.error("Invalid weight decay")
    if Path(args.checkpoint).resolve() == Path(args.output).resolve():
        parser.error("Output must not overwrite source checkpoint")

    train(args)


if __name__ == "__main__":
    main()
