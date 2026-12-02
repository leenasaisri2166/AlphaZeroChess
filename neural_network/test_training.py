import tempfile
import unittest
from pathlib import Path

import chess
import torch

from encoding import POLICY_SIZE, encode_board, move_to_index
from model import AlphaZeroNet
from train import compute_loss, load_training_model, save_checkpoint


class TrainingTests(unittest.TestCase):
    def setUp(self):
        torch.manual_seed(42)
        torch.set_num_threads(2)
        self.device = torch.device("cpu")
        self.architecture = {"channels": 16, "residual_blocks": 1}
        self.model = AlphaZeroNet(**self.architecture)

        state = torch.tensor(encode_board(chess.Board()), dtype=torch.float32)
        self.states = state.unsqueeze(0).repeat(2, 1, 1, 1)
        self.policies = torch.zeros(2, POLICY_SIZE)
        self.policies[:, move_to_index(chess.Move.from_uci("e2e4"))] = 1.0
        self.values = torch.tensor([[1.0], [1.0]])

    def test_forward_pass(self):
        logits, values = self.model(self.states)
        self.assertEqual(logits.shape, (2, POLICY_SIZE))
        self.assertEqual(values.shape, (2, 1))

    def test_finite_loss(self):
        logits, predictions = self.model(self.states)
        loss, policy_loss, value_loss = compute_loss(
            logits,
            predictions,
            self.policies,
            self.values,
        )
        self.assertTrue(torch.isfinite(loss).item())
        self.assertGreaterEqual(policy_loss.item(), 0)
        self.assertGreaterEqual(value_loss.item(), 0)

    def test_backward_pass(self):
        logits, predictions = self.model(self.states)
        loss, _, _ = compute_loss(
            logits,
            predictions,
            self.policies,
            self.values,
        )
        loss.backward()
        gradients = [
            parameter.grad
            for parameter in self.model.parameters()
            if parameter.grad is not None
        ]
        self.assertTrue(gradients)
        self.assertTrue(all(torch.isfinite(gradient).all().item() for gradient in gradients))
        self.assertTrue(
            any(gradient.abs().sum().item() > 0 for gradient in gradients)
        )

    def test_weight_update(self):
        before = [parameter.detach().clone() for parameter in self.model.parameters()]
        optimizer = torch.optim.AdamW(self.model.parameters(), lr=0.001)
        optimizer.zero_grad()
        logits, predictions = self.model(self.states)
        loss, _, _ = compute_loss(
            logits,
            predictions,
            self.policies,
            self.values,
        )
        loss.backward()
        optimizer.step()
        changed = any(
            not torch.equal(old, new)
            for old, new in zip(before, self.model.parameters())
        )
        self.assertTrue(changed)

    def test_checkpoint_roundtrip(self):
        with tempfile.TemporaryDirectory() as folder:
            path = Path(folder) / "test_model.pt"
            save_checkpoint(
                path,
                self.model,
                self.architecture,
                1,
                {"total_loss": 1.0},
                "initial_model.pt",
            )
            restored, architecture, epoch = load_training_model(path, self.device)
            self.assertEqual(epoch, 1)
            self.assertEqual(architecture, self.architecture)
            for original, loaded in zip(
                self.model.state_dict().values(),
                restored.state_dict().values(),
            ):
                self.assertTrue(torch.equal(original, loaded))

    def test_value_bounds(self):
        _, values = self.model(self.states)
        self.assertTrue((values >= -1).all().item())
        self.assertTrue((values <= 1).all().item())


if __name__ == "__main__":
    unittest.main(verbosity=2)
