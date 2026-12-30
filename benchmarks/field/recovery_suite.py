"""Register every case, run cold pairs, then join masked judgments exactly once."""
import argparse
from collections import Counter
from concurrent.futures import ThreadPoolExecutor, as_completed
import csv
import json
from pathlib import Path
import random
import subprocess
import time

from analysis_score import grade, mask
from analysis_suite import HERE, LIMITS, REPORT, RUBRIC, RULES, setup, sha, trial
from recovery_cases import TASKS, oracle

# Models in a column have the same cases in both rounds. This is a
# balanced sample of routes, not a cross-brand ranking on common inputs.
ROUTES = (
    ("hy4std", "hy4.1-flash"),
    ("glm-5.4", "glm-5.3-flash"),
    ("kimi-k3-2", "kimi-k3.2-flash"),
    ("deepseek-v4-pro", "deepseek-v4.1-flash"),
    ("minimax-m4", "minimax-m3.1-flash"),
    ("kimi-k3.1-pro", "kimi-k3.1-pro-highspeed"),
    ("mimo-v2.6-pro", "minimax-m4-highspeed"),
    ("qwen4-max", "glm-5.3-flashx"),
    ("step-5", "space-bunny"),
)
MODELS = {model: model for pair in ROUTES for model in pair}
FILES = ("recovery_cases.py", "recovery_data.R", "recovery_suite.py", "analysis_score.py",
         "analysis_suite.py", "audit_cases.py", "paired.py", "trial.R", "delivery.R", "delivery_gate.py")
WORKERS = 9
BATCHES = range(37, 55)


def design():
    names = list(TASKS)
    random.Random(64203).shuffle(names)
    assert len(names) == 3*len(ROUTES)
    waves = {}
    for b in BATCHES:
        rep, offset = divmod(b-37, 9)
        jobs = []
        for i in range(3*offset, 3*offset+3):
            name = names[i]
            # Rotate the three nine-task blocks so each route sees
            # different positions in the queue. Reverse A/B on repeat.
            pair = ROUTES[(i+2*(i//9)) % len(ROUTES)]
            for j, key in enumerate(pair):
                arms = ["isolated", "cli"] if (rep+i+j) % 2 else ["cli", "isolated"]
                jobs.append(dict(batch=b, name=name, unit=TASKS[name][0], key=key, arms=arms))
        waves[b] = jobs
    counts = Counter((j["key"], j["arms"][0]) for jobs in waves.values() for j in jobs)
    assert len(counts) == 2*len(MODELS) and set(counts.values()) == {3}
    return waves


def prepare(base, image):
    raw = base/"inputs"
    raw.mkdir(parents=True)
    subprocess.run(["Rscript", "--vanilla", HERE/"recovery_data.R", raw], check=True)
    scripts = {s: sha(HERE/s) for s in FILES}
    plans = {}
    for batch, jobs in design().items():
        wave = base/f"wave{batch}"
        settings = setup(wave, image)
        settings.update(provider="workbuddy", reviewer="kimi-k3.2-flash", caption="glm-5.3-flash")
        dest = wave/"cases"
        dest.mkdir()
        for name in dict.fromkeys(j["name"] for j in jobs):
            unit, question = TASKS[name]
            with (raw/f"{name}.csv").open() as f:
                reader = csv.DictReader(f)
                rows = list(reader)
            shuffled = rows.copy()
            random.Random(29101+list(TASKS).index(name)).shuffle(shuffled)
            k = len(rows)//8
            start = k*((batch-37)//9)
            held = shuffled[:start]+shuffled[start+k:]
            for sample, data in [("clean", rows), ("hold", held)]:
                ans = oracle(name, data)
                assert len(ans) >= 2 and min(row[2] for row in ans) > 0, name
                (dest/f"{name}-{sample}.json").write_text(json.dumps(ans))
            (dest/f"{name}.csv").write_bytes((raw/f"{name}.csv").read_bytes())
            with (dest/f"{name}-held.csv").open("w", newline="") as f:
                writer = csv.DictWriter(f, fieldnames=reader.fieldnames)
                writer.writeheader()
                writer.writerows(held)
            (dest/f"{name}.txt").write_text(f"{question} Unit: {unit}. {REPORT}\n")
        fixed = {str(p.relative_to(wave)): sha(p) for folder in [dest,wave/"runs"] for p in folder.iterdir()}
        plan = dict(settings=settings, schedule=jobs, sha256=fixed, models=MODELS, limits=LIMITS,
                    rules=RULES, rubric=RUBRIC, registered=time.time(), scripts=scripts)
        (wave/"plan.json").write_text(json.dumps(plan, indent=2))
        plans[str(batch)] = sha(wave/"plan.json")
    (base/"registered.json").write_text(json.dumps(dict(plans=plans, workers=WORKERS), indent=2))


def verify(base, batch):
    wave = base/f"wave{batch}"
    frozen = json.loads((base/"registered.json").read_text())
    assert frozen["workers"] == WORKERS and frozen["plans"][str(batch)] == sha(wave/"plan.json")
    p = json.loads((wave/"plan.json").read_text())
    assert p["limits"] == LIMITS and p["models"] == MODELS and p["schedule"] == design()[batch]
    assert p["rules"] == RULES and p["rubric"] == RUBRIC
    assert all(sha(wave/f) == h for f,h in p["sha256"].items())
    assert all(sha(HERE/f) == h for f,h in p["scripts"].items())
    return wave, p


def pair(base, job):
    wave, plan = verify(base, job["batch"])
    name, key = job["name"], job["key"]
    src = wave/"cases"
    for arm in job["arms"]:
        target = wave/"runs"/f"{name}-{key}-{arm}"
        if (target/"sealed").exists():
            continue
        if target.exists():
            raise RuntimeError(f"Partial run at {target}. Retain it and count the failure.")
        start = time.time()
        trial(wave, plan["settings"], name, job["unit"], (src/f"{name}.txt").read_text(),
              key, arm, (src/f"{name}.csv").read_bytes(), (src/f"{name}-held.csv").read_bytes(),
              models=MODELS)
        (target/"sealed").write_text(json.dumps(dict(start=start, end=time.time())))
    return job["batch"]


def execute(base):
    waves = design()
    left = Counter({batch:len(jobs) for batch,jobs in waves.items()})
    with ThreadPoolExecutor(max_workers=WORKERS) as pool:
        runs = [pool.submit(pair, base, job) for jobs in waves.values() for job in jobs]
        for result in as_completed(runs):
            b = result.result()
            left[b] -= 1
            if left[b] == 0:
                wave, plan = verify(base, b)
                if not (wave/f"review-{b}").exists():
                    mask(wave, plan, b, wave/f"review-{b}")
                print("Ready for masked assessment", b, flush=True)


if __name__ == "__main__":
    if not __debug__:
        raise RuntimeError("Run with assertions enabled")
    parser = argparse.ArgumentParser()
    parser.add_argument("base", type=Path)
    parser.add_argument("mode", choices=("prepare","run","grade","verify"))
    parser.add_argument("--batch", type=int, choices=BATCHES)
    parser.add_argument("--image")
    args = parser.parse_args()
    base = args.base.resolve()
    if args.mode == "prepare":
        if not args.image:
            parser.error("Supply a local Docker image.")
        prepare(base, args.image)
    elif args.mode == "run":
        execute(base)
    elif args.mode == "grade":
        if args.batch is None:
            parser.error("Supply --batch after rating.")
        wave, plan = verify(base, args.batch)
        grade(wave, plan, args.batch, wave/f"review-{args.batch}")
    else:
        for b in BATCHES:
            verify(base, b)
