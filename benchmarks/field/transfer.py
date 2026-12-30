"""Freeze a three-arm field trial before dispatch. Never pass held inputs to a worker."""
import argparse
import concurrent.futures
import hashlib
import json
from pathlib import Path

from paired import HERE, MODELS, RULES, box, docker, replay, run_driver
from transfer_score import controls

QUESTIONS = {
    "housing": "Across the last two calendar years in the Texas file, where did average sale price rise most, comparing only months with positive sales and reported volume in both years and showing every city with at least five matched months, its month count, both volume-per-sale figures and percentage change?",
    "storms": "By year, how many storm tracks reached 64 knots and how long did that typically take, counting each name within a year as one track and showing total tracks, qualifying tracks and median elapsed hours from first observation to first qualifying reading among those that got there?",
    "labor": "For each year with twelve valid year-over-year comparisons, when did median unemployment duration rise most versus the same month a year earlier, and can you show the earliest peak month as a number, the peak change and the average change across the year in the original units?",
    "counties": "In each state, how much higher was the poverty rate outside metro counties than inside them, showing each group's population with known poverty status, the two population-weighted rates and the nonmetro minus metro gap in percentage points?",
    "mileage": "Which manufacturers improved highway mileage most between 1999 and 2008 when each model sold by the same manufacturer in both years gets equal weight after averaging its trim rows, and can you show every qualifying manufacturer, matched model count, both averages and the gain?",
}
ARMS = ("cli", "base", "current")


def digest(file):
    return hashlib.sha256(file.read_bytes()).hexdigest()


def trial(cfg, job):
    case, model, arm = job.split("-")
    dest = cfg.out / job
    dest.mkdir()
    name = case + ".csv"
    (dest / "question.txt").write_text(QUESTIONS[case] + "\n")
    (dest / "rules.txt").write_text(RULES + "\n")
    data = (cfg.root / name).read_bytes()
    (dest / "input.sha256").write_text(hashlib.sha256(data).hexdigest())
    with box(cfg.image, name, data) as cid:
        ok = run_driver(cfg.out / "trial.R", cid, "cli" if arm == "cli" else "isolated",
                        MODELS[model], dest, 18, 4096, library=cfg.libs[arm])
    if (dest / "analysis.R").is_file():
        script = (dest / "analysis.R").read_bytes()
        replay(cfg.image, name, data, script, dest / "clean")
        replay(cfg.image, name, (cfg.root / "hold" / name).read_bytes(), script, dest / "hold")
    if not ok:
        raise RuntimeError(job)


def main():
    p = argparse.ArgumentParser()
    p.add_argument("root", type=Path)
    p.add_argument("out", type=Path)
    p.add_argument("--image", required=True)
    p.add_argument("--base", type=Path, required=True)
    p.add_argument("--current", type=Path, required=True)
    p.add_argument("--models", nargs="+", choices=MODELS, default=["ds", "qwen"])
    p.add_argument("--workers", type=int, default=3)
    cfg = p.parse_args()
    if cfg.workers < 1 or len(set(cfg.models)) != len(cfg.models):
        p.error("Provide positive worker count and unique models")
    cfg.libs = {"base": cfg.base.resolve(), "cli": cfg.base.resolve(), "current": cfg.current.resolve()}
    libs = {arm: digest(path / "aisdk/R/aisdk.rdb") for arm, path in cfg.libs.items()}
    if libs["base"] == libs["current"]:
        p.error("Use distinct baseline and candidate installations")
    controls(cfg.root)
    cfg.image = docker("image", "inspect", cfg.image, "--format", "{{.Id}}").decode().strip()
    cfg.out.mkdir(parents=True)
    # Interleave models. Rotate arm order within each model and case.
    jobs = [f"{case}-{model}-{ARMS[(i + j + k) % 3]}"
            for i, case in enumerate(QUESTIONS) for k in range(3)
            for j, model in enumerate(cfg.models)]
    scripts = ["trial.R", "paired.py", "transfer.py", "transfer_data.R", "transfer_score.py", "score.py"]
    for name in scripts:
        (cfg.out / name).write_bytes((HERE / name).read_bytes())
    manifest = dict(jobs=jobs, image=cfg.image, models={m: MODELS[m] for m in cfg.models},
                    questions=QUESTIONS, rules=RULES, libraries=libs, max_tokens=4096,
                    turns=18, calls=28, seconds=300, workers=cfg.workers,
                    scores=["original_ok", "clean_ok", "hold_ok", "complete"],
                    scripts={n: digest(cfg.out / n) for n in scripts},
                    inputs={str(f.relative_to(cfg.root)): digest(f)
                            for f in sorted(cfg.root.rglob("*.csv"))})
    frozen = cfg.out / "manifest.json"
    frozen.write_text(json.dumps(manifest, indent=2) + "\n")
    print("Manifest", digest(frozen), flush=True)
    with concurrent.futures.ThreadPoolExecutor(max_workers=cfg.workers) as pool:
        runs = {pool.submit(trial, cfg, job): job for job in jobs}
        errors = [runs[f] for f in concurrent.futures.as_completed(runs) if f.exception()]
    if errors:
        raise SystemExit(f"Runner errors {errors}. Keep all jobs in the denominator.")


if __name__ == "__main__":
    main()
