"""Mask results for human review, then join the decisions to the frozen numeric scores."""
import argparse
import csv
from pathlib import Path
import hashlib
import json
import random
import shutil

import pandas as pd

from delivery_score import reference


STAGES = ("original", "clean", "hold")


def packet(root, out, directory):
    jobs = json.loads((out / "manifest.json").read_text())["jobs"]
    if not all((out / job / "trace.json").exists() or (out / job / "runner_error").exists()
               for job in jobs):
        raise ValueError("Wait for all runs before creating the packet.")
    random.SystemRandom().shuffle(jobs)
    directory.mkdir()
    pages = directory / "packet"
    pages.mkdir()
    key = {}
    rows = []
    for j, job in enumerate(jobs, start=1):
        code = f"R{j:02}"
        key[code] = job
        task = job.split("-")[0]
        src = out / job
        trace = src / "trace.json"
        text = json.loads(trace.read_text()).get("text", "") if trace.exists() else ""
        (pages / (code + ".txt")).write_text(text)
        seen = {}
        info = dict(code=code, task=task, words=len(text.split()))
        for stage in STAGES:
            plot = src / ("" if stage == "original" else stage) / "plot.png"
            if not plot.exists():
                info[stage] = "missing"
                continue
            sha = hashlib.sha256(plot.read_bytes()).hexdigest()
            if sha not in seen:
                seen[sha] = f"{code}-{stage}.png"
                shutil.copyfile(plot, pages / seen[sha])
            info[stage] = seen[sha]
        rows.append(info)
    (directory / "key.json").write_text(json.dumps(key, indent=2))
    for source, prefix in [(root, "original"), (root / "hold", "hold")]:
        truth = {x.stem: reference(x) for x in sorted(source.glob("*.csv"))}
        (pages / (prefix + ".json")).write_text(json.dumps(truth, indent=2))
    pd.DataFrame(rows).to_csv(pages / "cards.csv", index=False)
    with (pages / "decisions.csv").open("w", newline="") as f:
        writer = csv.writer(f)
        writer.writerow(["code","charts","claims","review"])
        for code in key:
            writer.writerow([code,"","",""])


def combine(out, directory):
    key = json.loads((directory / "key.json").read_text())
    verdicts = pd.read_csv(directory / "packet/decisions.csv", keep_default_na=False)
    if set(verdicts.code) != set(key) or len(verdicts) != len(key):
        raise ValueError("Review every job exactly once.")
    if (not verdicts[["charts","claims"]].isin([0,1]).all().all() or
            any(not text.strip() for text in verdicts.review)):
        raise ValueError("Enter a binary decision for each criterion and a review note.")
    scores = pd.read_csv(out / "scores.csv")
    scores["job"] = scores.task + "-" + scores.model + "-" + scores.arm
    if set(scores.job) != set(key.values()):
        raise ValueError("Score and review jobs disagree.")
    verdicts["job"] = verdicts.code.map(key)
    df = scores.merge(verdicts, on="job", validate="one_to_one")
    for job in df.job:
        trace = out / job / "trace.json"
        text = json.loads(trace.read_text()).get("text", "") if trace.exists() else ""
        mask = df.job == job
        if text != (directory / "packet" / (df.loc[mask, "code"].item() + ".txt")).read_text():
            raise ValueError("Report changed after review")
        if not text.strip() or len(text.split()) > 80:
            df.loc[mask, "claims"] = 0
    df["full"] = df.complete & df.numbers & df.charts.eq(1) & df.claims.eq(1)
    if "grounded" in df:
        df["full"] &= df.grounded
    df.to_csv(directory / "reviewed.csv", index=False)
    print(df.groupby("arm")[["original_ok","clean_ok","hold_ok","complete","charts","claims","full"]].sum())


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("action", choices=("mask","join"))
    parser.add_argument("root", type=Path)
    parser.add_argument("out", type=Path)
    parser.add_argument("review", type=Path)
    args = parser.parse_args()
    if args.action == "mask":
        packet(args.root, args.out, args.review)
    else:
        combine(args.out, args.review)
