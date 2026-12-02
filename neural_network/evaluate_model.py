import argparse
import json
import math
import shutil
from pathlib import Path


BASE_DIR = Path(__file__).resolve().parent
PROJECT_ROOT = BASE_DIR.parent


def evaluate(results, threshold=0.55, minimum_games=100, quality_verified=False):
    counts = [
        results["wins"],
        results["draws"],
        results["losses"],
        results["truncated"],
    ]
    if any(type(count) is not int or count < 0 for count in counts):
        raise ValueError("Invalid match counts")
    if type(results["games_attempted"]) is not int or results["games_attempted"] < 0:
        raise ValueError("Invalid games_attempted")

    wins, draws, losses, truncated = counts
    completed = wins + draws + losses
    attempted = completed + truncated
    if attempted != results["games_attempted"]:
        raise ValueError("Inconsistent game counts")

    score = (wins + 0.5 * draws) / completed if completed else None
    win_rate = wins / completed if completed else None
    completion_rate = completed / attempted if attempted else 0.0
    elo = None
    if score is not None and 0 < score < 1:
        elo = 400 * math.log10(score / (1 - score))

    reasons = []
    if completed < minimum_games:
        reasons.append("Insufficient completed games")
    if wins + losses == 0:
        reasons.append("No decisive games")
    if truncated > 0:
        reasons.append("Evaluation contains truncated games")
    if score is None or score < threshold:
        reasons.append("Candidate score below acceptance threshold")
    if not quality_verified:
        reasons.append(
            "Training quality and diverse paired openings have not been verified"
        )

    return {
        "wins": wins,
        "draws": draws,
        "losses": losses,
        "truncated": truncated,
        "completed_games": completed,
        "win_rate": win_rate,
        "match_score": score,
        "relative_elo": elo,
        "completion_rate": completion_rate,
        "acceptance_threshold": threshold,
        "candidate_accepted": not reasons,
        "reasons": reasons,
    }


def promote_candidate(candidate_path, destination):
    source = Path(candidate_path)
    if not source.is_absolute():
        source = PROJECT_ROOT / source
    source = source.resolve()
    destination = Path(destination).resolve()
    if source == destination:
        raise ValueError("Candidate and destination are identical")
    if not source.is_file():
        raise FileNotFoundError(source)

    destination.parent.mkdir(parents=True, exist_ok=True)
    temporary = destination.with_suffix(destination.suffix + ".tmp")
    try:
        shutil.copy2(source, temporary)
        temporary.replace(destination)
    finally:
        if temporary.exists():
            temporary.unlink()


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument(
        "--results",
        default=str(BASE_DIR / "results/arena_results.json"),
    )
    parser.add_argument("--threshold", type=float, default=0.55)
    parser.add_argument("--minimum-games", type=int, default=100)
    parser.add_argument("--quality-verified", action="store_true")
    parser.add_argument("--promote", action="store_true")
    args = parser.parse_args()

    if not math.isfinite(args.threshold) or not 0.5 < args.threshold < 1:
        parser.error("Threshold must be between 0.5 and 1")
    if args.minimum_games <= 0:
        parser.error("Minimum games must be positive")

    with Path(args.results).open("r", encoding="utf-8") as file:
        results = json.load(file)
    report = evaluate(
        results,
        args.threshold,
        args.minimum_games,
        args.quality_verified,
    )
    report["candidate"] = results["candidate"]
    report["incumbent"] = results["incumbent"]
    report["promoted"] = False

    if args.promote:
        if report["candidate_accepted"]:
            destination = BASE_DIR / "checkpoints/best_model.pt"
            promote_candidate(results["candidate"], destination)
            report["promoted"] = True
        else:
            print("Promotion blocked.")

    output = BASE_DIR / "results/evaluation.json"
    output.parent.mkdir(parents=True, exist_ok=True)
    with output.open("w", encoding="utf-8") as file:
        json.dump(report, file, indent=4)

    print("\nMODEL EVALUATION")
    print(json.dumps(report, indent=4))
    print("\nReport saved:", output)


if __name__ == "__main__":
    main()
