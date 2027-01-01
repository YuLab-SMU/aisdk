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


def prepare(base, image, papers=None, replication=False, grounding=False, proof=False, logic=False, invariants=False):
    process = replication or grounding or proof or logic or invariants
    models = MODELS
    raw = base/"inputs"
    raw.mkdir(parents=True)
    if papers:
        if invariants:
            from invariants.design import MODELS as models, schedule
            from invariants.questions import TASKS as tasks, oracle as reference, PROBE
            from invariants.sources import materialize
        elif logic:
            from logic.design import MODELS as models, schedule
            from logic.questions import TASKS as tasks, oracle as reference, PROBE
            from logic.sources import materialize
        elif proof:
            from proof.design import schedule
            from proof.questions import TASKS as tasks, oracle as reference, PROBE
            from proof.sources import materialize
        elif grounding:
            from grounding.design import schedule
            from grounding.questions import TASKS as tasks, oracle as reference, PROBE
            from grounding.sources import materialize
        elif replication:
            from replication.design import schedule
            from replication.questions import TASKS as tasks, oracle as reference, PROBE
            from replication.sources import materialize
        else:
            from papers.design import schedule
            from papers.questions import TASKS as tasks, oracle as reference
            from papers.sources import materialize
        import shutil
        cli = shutil.which("claude")
        if not cli:
            raise FileNotFoundError("Install Claude Code for a three-arm study")
        version = subprocess.check_output([cli, "--version"], text=True).strip()
        (base/"cli-version.txt").write_text(version+"\n"+sha(Path(cli))+"\n")
        waves, seed = schedule(), 104739
        materialize(papers, raw)
        files = FILES[2:] + ("papers/design.py", "papers/sources.py", "papers/questions.py",
                             "papers/check_tables.R", "claude_trial.py")
        if invariants:
            seed = 741953
            files = FILES[2:] + ("invariants/design.py", "invariants/sources.py",
                                 "invariants/questions.py", "invariants/check_tables.R",
                                 "replication/sources.py", "papers/sources.py", "claude_trial.py")
        elif logic:
            seed = 628711
            files = FILES[2:] + ("logic/design.py", "logic/sources.py",
                                 "logic/questions.py", "logic/check_tables.R",
                                 "replication/sources.py", "papers/sources.py", "claude_trial.py")
        elif proof:
            seed = 942811
            files = FILES[2:] + ("proof/design.py", "proof/sources.py",
                                 "proof/questions.py", "proof/check_tables.R",
                                 "replication/sources.py", "papers/sources.py", "claude_trial.py")
        elif grounding:
            seed = 561737
            files = FILES[2:] + ("grounding/design.py", "grounding/sources.py",
                                 "grounding/questions.py", "grounding/check_tables.R",
                                 "replication/sources.py", "papers/sources.py", "claude_trial.py")
        elif replication:
            seed = 115049
            files = FILES[2:] + ("replication/design.py", "replication/sources.py",
                                 "replication/questions.py", "replication/check_tables.R",
                                 "papers/sources.py", "claude_trial.py")
    else:
        subprocess.run(["Rscript", "--vanilla", HERE/"recovery_data.R", raw], check=True)
        waves, seed, tasks, reference, files = design(), 29101, TASKS, oracle, FILES
    scripts = {s: sha(HERE/s) for s in files}
    plans = {}
    for batch, jobs in waves.items():
        wave = base/f"wave{batch}"
        settings = setup(wave, image)
        settings.update(provider="workbuddy", reviewer="kimi-k3.2-flash", caption="glm-5.3-flash")
        if logic or invariants:
            settings.update(record_queries=True, propositions=True)
        if grounding or proof or logic or invariants:
            settings["inspect_source"] = True
        dest = wave/"cases"
        dest.mkdir()
        for name in dict.fromkeys(j["name"] for j in jobs):
            unit, question = tasks[name]
            with (raw/f"{name}.csv").open() as f:
                reader = csv.DictReader(f)
                rows = list(reader)
            shuffled = rows.copy()
            random.Random(seed+list(tasks).index(name)).shuffle(shuffled)
            k = len(rows)//8
            start = k*((batch-min(waves))//(len(waves)//2))
            held = shuffled[:start]+shuffled[start+k:]
            samples = [("clean", rows), ("hold", held)]
            if process:
                probe = PROBE[name](rows)[::-1]
                assert 0 < len(probe) < len(rows)
                assert reference(name, probe) != reference(name, rows)
                samples.append(("process", probe))
                with (dest/f"{name}-process.csv").open("w", newline="") as f:
                    writer = csv.DictWriter(f, fieldnames=reader.fieldnames)
                    writer.writeheader()
                    writer.writerows(probe)
            for sample, data in samples:
                ans = reference(name, data)
                assert len(ans) >= 2 and min(row[2] for row in ans) > 0, name
                (dest/f"{name}-{sample}.json").write_text(json.dumps(ans))
            (dest/f"{name}.csv").write_bytes((raw/f"{name}.csv").read_bytes())
            with (dest/f"{name}-held.csv").open("w", newline="") as f:
                writer = csv.DictWriter(f, fieldnames=reader.fieldnames)
                writer.writeheader()
                writer.writerows(held)
            (dest/f"{name}.txt").write_text(f"{question} Unit: {unit}. {REPORT}\n")
        fixed = {str(p.relative_to(wave)): sha(p) for folder in [dest,wave/"runs"] for p in folder.iterdir()}
        plan = dict(settings=settings, schedule=jobs, sha256=fixed, models=models, limits=LIMITS,
                    rules=RULES, rubric=RUBRIC, registered=time.time(), scripts=scripts)
        if process:
            plan["process"] = ("Require an unchanged submitted program to reproduce the full numeric "
                               "target on a third, directed omission with reordered records. "
                               "Verify the input digest and a clean exit in a new container.")
        (wave/"plan.json").write_text(json.dumps(plan, indent=2))
        plans[str(batch)] = sha(wave/"plan.json")
    registry = dict(plans=plans, workers=WORKERS)
    if papers:
        series = "invariants" if invariants else "logic" if logic else "proof" if proof else "grounding" if grounding else "replication" if replication else "papers"
        if process:
            registry[series] = True
        subprocess.run(["Rscript", "--vanilla", HERE/series/"check_tables.R"], cwd=base, check=True)
        registry.update(sources=sha(raw/"provenance.json"), cli=sha(base/"cli-version.txt"))
    (base/"registered.json").write_text(json.dumps(registry, indent=2))


def registered_design(base):
    frozen = json.loads((base/"registered.json").read_text())
    if "cli" not in frozen:
        return design()
    if frozen.get("invariants"):
        from invariants.design import schedule
    elif frozen.get("logic"):
        from logic.design import schedule
    elif frozen.get("proof"):
        from proof.design import schedule
    elif frozen.get("grounding"):
        from grounding.design import schedule
    elif frozen.get("replication"):
        from replication.design import schedule
    else:
        from papers.design import schedule
    assert frozen["sources"] == sha(base/"inputs/provenance.json")
    assert frozen["cli"] == sha(base/"cli-version.txt")
    return schedule()


def verify(base, batch):
    wave = base/f"wave{batch}"
    frozen = json.loads((base/"registered.json").read_text())
    assert frozen["workers"] == WORKERS and frozen["plans"][str(batch)] == sha(wave/"plan.json")
    p = json.loads((wave/"plan.json").read_text())
    models = MODELS
    if frozen.get("invariants"):
        from invariants.design import MODELS as models
        settings = p["settings"]
        assert settings["provider"] == "workbuddy"
        assert all(key.endswith("-flash") and value == key for key, value in models.items())
        assert all(settings[k] in models for k in ("reviewer", "caption"))
        assert all(settings[k] is True for k in ("inspect_source", "record_queries", "propositions"))
    elif frozen.get("logic"):
        from logic.design import MODELS as models
        settings = p["settings"]
        assert settings["provider"] == "workbuddy"
        assert all(key.endswith("-flash") and value == key for key, value in models.items())
        assert all(settings[k] in models for k in ("reviewer", "caption"))
        assert all(settings[k] is True for k in ("inspect_source", "record_queries", "propositions"))
    assert p["limits"] == LIMITS and p["models"] == models and p["schedule"] == registered_design(base)[batch]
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
              models=plan["models"])
        if "process" in plan and (target/"analysis.R").is_file():
            from paired import replay
            replay(plan["settings"]["image"], "input.csv", (src/f"{name}-process.csv").read_bytes(),
                   (target/"analysis.R").read_bytes(), target/"process", attest=True)
        (target/"sealed").write_text(json.dumps(dict(start=start, end=time.time())))
    return job["batch"]


def execute(base):
    waves = registered_design(base)
    if any("claude" in j["arms"] for jobs in waves.values() for j in jobs):
        import shutil
        if sha(Path(shutil.which("claude"))) != (base/"cli-version.txt").read_text().splitlines()[-1]:
            raise RuntimeError("Claude Code changed after registration")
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
    parser.add_argument("--batch", type=int)
    parser.add_argument("--image")
    parser.add_argument("--papers", type=Path, help="Prepare a Claude Code study from JATS XML")
    parser.add_argument("--replication", action="store_true", help="Use the second literature study with --papers")
    parser.add_argument("--grounding", action="store_true", help="Audit source records on the third literature study")
    parser.add_argument("--proof", action="store_true", help="Use the fourth independent article cohort")
    parser.add_argument("--logic", action="store_true", help="Flash-only proposition study")
    parser.add_argument("--invariants", action="store_true", help="Sixth cohort: Flash-only runtime invariants study")
    args = parser.parse_args()
    if args.invariants and (not args.papers or args.logic or args.grounding or args.proof or args.replication):
        parser.error("Use --invariants with --papers only")
    if args.logic and (not args.papers or args.grounding or args.proof or args.replication):
        parser.error("Use --logic with --papers only")
    if args.proof and (args.grounding or args.replication or not args.papers):
        parser.error("Use --proof with --papers only")
    if args.grounding and (args.replication or not args.papers):
        parser.error("Use --grounding with --papers only")
    if args.replication and not args.papers:
        parser.error("Use --replication with --papers")
    base = args.base.resolve()
    if args.papers and args.mode != "prepare":
        parser.error("--papers only applies to preparation")
    if args.mode == "prepare":
        if not args.image:
            parser.error("Supply a local Docker image.")
        prepare(base, args.image, args.papers, args.replication, args.grounding, args.proof, args.logic, args.invariants)
    elif args.mode == "run":
        execute(base)
    elif args.mode == "grade":
        if args.batch is None:
            parser.error("Supply --batch after rating.")
        wave, plan = verify(base, args.batch)
        grade(wave, plan, args.batch, wave/f"review-{args.batch}")
    else:
        for b in registered_design(base):
            verify(base, b)
