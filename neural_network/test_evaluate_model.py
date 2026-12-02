import unittest

from evaluate_model import evaluate


def make_results(wins, draws, losses, truncated):
    return {
        "wins": wins,
        "draws": draws,
        "losses": losses,
        "truncated": truncated,
        "games_attempted": wins + draws + losses + truncated,
    }


class EvaluationTests(unittest.TestCase):
    def test_truncated_smoke_match_is_rejected(self):
        report = evaluate(make_results(0, 0, 0, 2), minimum_games=1)
        self.assertFalse(report["candidate_accepted"])
        self.assertIsNone(report["match_score"])
        self.assertEqual(report["completion_rate"], 0)

    def test_good_score_without_quality_verification_is_rejected(self):
        report = evaluate(make_results(60, 20, 20, 0), minimum_games=100)
        self.assertAlmostEqual(report["match_score"], 0.7)
        self.assertFalse(report["candidate_accepted"])
        self.assertTrue(
            any("quality" in reason for reason in report["reasons"])
        )

    def test_verified_candidate_meets_acceptance_criteria(self):
        report = evaluate(
            make_results(60, 20, 20, 0),
            threshold=0.55,
            minimum_games=100,
            quality_verified=True,
        )
        self.assertTrue(report["candidate_accepted"])
        self.assertAlmostEqual(report["relative_elo"], 147.19, places=1)

    def test_counts_must_match_attempted_games(self):
        results = make_results(1, 0, 0, 0)
        results["games_attempted"] = 2
        with self.assertRaises(ValueError):
            evaluate(results)

    def test_invalid_counts_are_rejected(self):
        with self.assertRaises(ValueError):
            evaluate(make_results(True, 0, 0, 0))


if __name__ == "__main__":
    unittest.main(verbosity=2)
