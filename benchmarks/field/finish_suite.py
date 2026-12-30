"""Pre-register unseen tasks under the existing paired delivery protocol."""
import argparse
from collections import defaultdict
import csv
import json
import math
from pathlib import Path
import random
from statistics import mean, median
import subprocess
import time

from analysis_score import grade, mask
from analysis_suite import HERE, LIMITS, MODELS, REPORT, RUBRIC, RULES, execute, setup, sha

DESIGN = {
    12: {
        "machines": ("percent", "Compare prediction error by processor cycle-time band (group). "
                     "Keep positive actual and prediction values. For each row take 200 times the absolute difference "
                     "between prediction and actual divided by their sum. Within a band, split into zero cache and "
                     "positive cache. Require at least three entries in each stratum. Report the mean of the two "
                     "stratum medians with equal weights, and n total retained entries."),
        "demand": ("percent", "Compare year-over-year gas demand volatility by calendar quarter (group). "
                   "Pair each observation only with that quarter in the immediately preceding year, with both "
                   "values positive. Measure 100 times the absolute change divided by earlier usage. Drop exactly "
                   "one largest change per quarter, even if tied. Report the mean remaining change and n pairs "
                   "BEFORE dropping one. Require at least ten original pairs."),
    },
    13: {
        "intervals": ("years", "Compare upper-tail waiting time between recorded events by era (group). "
                      "Within each era form all overlapping pairs with serial numbers exactly one apart. "
                      "Subtract earlier date from later date, retaining only strictly positive intervals. "
                      "Report their 90th percentile using R type 7 and n retained pairs. Require at least six such pairs."),
        "pricing": ("dollars per carat", "Compare typical unit price dispersion by cut grade (group). "
                    "Restrict to stones with 0.5 <= carat < 1 and positive price. Within each color in each grade "
                    "take the median of price divided by carat, retaining colors with at least 50 qualifying stones. "
                    "For each grade report the unweighted interquartile range (R type 7) of these color medians "
                    "and n total qualifying stones in retained colors. Require at least four retained colors."),
    },
    14: {
        "schools": ("rank positions", "Compare ranking disagreement between Drawing and Colour scores by school "
                    "(group). Use only complete pairs. Rank each score separately within the school in ascending order, "
                    "using the average rank for ties. Report n pairs and the root mean square of the differences "
                    "between the two ranks. Keep schools with at least five pairs."),
        "ground": ("log units", "Compare ground acceleration contrast across distance ranges within each "
                   "magnitude class (group). Keep positive accelerations. Split into near (distance <= 30) "
                   "and far (distance > 30). Compute the natural log of each acceleration, then the absolute "
                   "difference between mean near log and mean far log. Report this contrast and n total retained "
                   "records. Require at least four in each range."),
    },
    15: {
        "housing": ("price units", "Assess out-of-sample price prediction error by tax band (group). "
                    "Keep rows with finite rooms and price. Leave out each row once, fit ordinary least squares price "
                    "on rooms with intercept on all other rows of that band, and take absolute prediction error "
                    "on the left-out row. Report n held-out predictions and their median absolute error. "
                    "Require at least twenty rows per band. Use an intercept-only fit if training rooms are constant."),
        "solar": ("percent", "Compare within-year concentration of solar activity by era (group). "
                  "Keep years with all twelve distinct months and positive annual total. For each such year, "
                  "find the largest sum of three consecutive calendar months wholly inside the year, "
                  "then multiply by 100 and divide by the annual total. Report n retained years and the median "
                  "of these annual shares. Require at least four retained years."),
    },
}


def quantile(values, p):
    values = sorted(values)
    pos = (len(values) - 1) * p
    k = int(pos)
    return values[k] + (pos - k) * (values[math.ceil(pos)] - values[k])


def ranks(values):
    ordered = sorted(values)
    return [ordered.index(v) + (ordered.count(v) + 1) / 2 for v in values]


def measure(name, rows):
    if name == "machines":
        parts = [[], []]
        for r in rows:
            x, y = float(r["actual"]), float(r["prediction"])
            if min(x, y) > 0:
                parts[float(r["cache"]) > 0].append(200 * abs(x - y) / (x + y))
        if min(map(len, parts)) >= 3:
            return sum(map(len, parts)), mean(map(median, parts))
    elif name == "demand":
        gas = {int(r["year"]): float(r["usage"]) for r in rows}
        moves = sorted(100 * abs(v - gas[t-1]) / gas[t-1] for t, v in gas.items()
                       if t-1 in gas and min(v, gas[t-1]) > 0)
        if len(moves) >= 10:
            return len(moves), mean(moves[:-1])
    elif name == "intervals":
        stamp = {int(r["serial"]): float(r["date"]) for r in rows}
        gaps = [v - stamp[i-1] for i, v in stamp.items() if i-1 in stamp and v > stamp[i-1]]
        if len(gaps) >= 6:
            return len(gaps), quantile(gaps, .9)
    elif name == "pricing":
        colors = defaultdict(list)
        for r in rows:
            q, v = float(r["carat"]), float(r["price"])
            if .5 <= q < 1 and v > 0:
                colors[r["color"]].append(v / q)
        valid = [items for items in colors.values() if len(items) >= 50]
        if len(valid) >= 4:
            typical = list(map(median, valid))
            return sum(map(len, valid)), quantile(typical, .75) - quantile(typical, .25)
    elif name == "schools":
        pairs = [(int(r["Drawing"]), int(r["Colour"])) for r in rows if r["Drawing"] and r["Colour"]]
        if len(pairs) >= 5:
            x, y = map(ranks, zip(*pairs))
            return len(pairs), math.sqrt(mean((i-j)**2 for i, j in zip(x, y)))
    elif name == "ground":
        parts = [[], []]
        for r in rows:
            v = float(r["acceleration"])
            if v > 0:
                parts[float(r["distance"]) > 30].append(math.log(v))
        if min(map(len, parts)) >= 4:
            return sum(map(len, parts)), abs(mean(parts[0]) - mean(parts[1]))
    elif name == "housing":
        xy = [(float(r["rooms"]), float(r["price"])) for r in rows]
        xy = [p for p in xy if all(map(math.isfinite, p))]
        if len(xy) >= 20:
            # PRESS residuals use a single full-data fit, distinct from refitting n models.
            x0, y0 = map(mean, zip(*xy))
            ss = sum((x-x0)**2 for x, y in xy)
            slope = sum((x-x0)*(y-y0) for x, y in xy) / ss if ss else 0
            errors = []
            for i, (x, y) in enumerate(xy):
                leverage = 1/len(xy) + ((x-x0)**2/ss if ss else 0)
                if leverage >= 1 - 1e-12:
                    errors.append(abs(y - mean(b for j, (a, b) in enumerate(xy) if i != j)))
                else:
                    errors.append(abs(y-y0-slope*(x-x0))/(1-leverage))
            return len(xy), median(errors)
    elif name == "solar":
        years = defaultdict(dict)
        for r in rows:
            years[r["year"]][int(r["month"])] = float(r["activity"])
        shares = []
        for months in years.values():
            total = sum(months.values())
            if len(months) == 12 and total > 0:
                best = max(sum(months[m+i] for i in range(3)) for m in range(1, 11))
                shares.append(100 * best / total)
        if len(shares) >= 4:
            return len(shares), median(shares)
    else:
        raise ValueError(name)


def oracle(name, rows):
    groups = defaultdict(list)
    for r in rows:
        groups[int(r["group"])].append(r)
    result = []
    for key, part in sorted(groups.items()):
        pair = measure(name, part)
        if pair is not None:
            result.append([key, *pair])
    return result


def prepare(root, batch, image):
    settings = setup(root, image)
    data = root / "cases"
    data.mkdir()
    subprocess.run(["Rscript", "--vanilla", HERE/"finish_data.R", str(batch), data], check=True)
    jobs = []
    for i, (name, (unit, task)) in enumerate(DESIGN[batch].items()):
        with (data/f"{name}.csv").open() as f:
            reader = csv.DictReader(f)
            rows = list(reader)
        shuffled = rows.copy()
        random.Random(7319 + 2 * batch + i).shuffle(shuffled)
        held = shuffled[len(rows)//8:]
        with (data/f"{name}-held.csv").open("w", newline="") as f:
            writer = csv.DictWriter(f, fieldnames=reader.fieldnames)
            writer.writeheader()
            writer.writerows(held)
        for tag, sample in (("clean", rows), ("hold", held)):
            result = oracle(name, sample)
            assert len(result) >= 2 and min(r[2] for r in result) > 0, name
            (data/f"{name}-{tag}.json").write_text(json.dumps(result))
        (data/f"{name}.txt").write_text(f"{task} Unit: {unit}. {REPORT}\n")
        for j, key in enumerate(("qwen", "glm")):
            arms = ["cli", "isolated"] if (i+j+batch) % 2 else ["isolated", "cli"]
            jobs.append(dict(batch=batch, name=name, unit=unit, key=key, arms=arms))
    files = {str(p.relative_to(root)): sha(p) for src in (data, root/"runs") for p in src.glob("*")}
    scripts = {s: sha(HERE/s) for s in ("finish_data.R", "finish_suite.py", "analysis_suite.py",
                                        "audit_cases.py", "analysis_score.py", "delivery_gate.py", "paired.py")}
    plan = dict(settings=settings, schedule=jobs, sha256=files, models=MODELS, limits=LIMITS,
                rules=RULES, rubric=RUBRIC, registered=time.time(), scripts=scripts)
    (root/"plan.json").write_text(json.dumps(plan, indent=2))


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("root", type=Path)
    parser.add_argument("batch", type=int, choices=DESIGN)
    parser.add_argument("mode", choices=["prepare", "run", "mask", "grade"])
    parser.add_argument("--image")
    args = parser.parse_args()
    root = args.root.resolve()
    if args.mode == "prepare":
        if not args.image:
            parser.error("prepare requires --image")
        prepare(root, args.batch, args.image)
    plan = json.loads((root/"plan.json").read_text())
    assert all(j["batch"] == args.batch for j in plan["schedule"])
    assert all(sha(root/f) == h for f, h in plan["sha256"].items())
    assert all(sha(HERE/f) == h for f, h in plan["scripts"].items())
    if args.mode == "run":
        execute(root, args.batch)
    if args.mode in ("mask", "grade"):
        (mask if args.mode == "mask" else grade)(root, plan, args.batch, root/f"review-{args.batch}")
