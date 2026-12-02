from pathlib import Path

import torch

from model import AlphaZeroNet


def main():
    torch.manual_seed(42)
    torch.set_num_threads(2)
    device = torch.device("cpu")
    architecture = {"channels": 64, "residual_blocks": 4}
    checkpoint_dir = Path(__file__).resolve().parent / "checkpoints"
    checkpoint_dir.mkdir(parents=True, exist_ok=True)
    checkpoint_path = checkpoint_dir / "initial_model.pt"

    if checkpoint_path.exists():
        print("Initial checkpoint already exists.")
        return

    model = AlphaZeroNet(**architecture).to(device)
    model.eval()
    torch.save(
        {
            "model_state_dict": model.state_dict(),
            "architecture": architecture,
            "epoch": 0,
            "trained": False,
        },
        checkpoint_path,
    )

    parameters = sum(parameter.numel() for parameter in model.parameters())
    print("Initial model created successfully.")
    print("Device:", device)
    print("Parameters:", parameters)
    print("Checkpoint:", checkpoint_path)


if __name__ == "__main__":
    main()
