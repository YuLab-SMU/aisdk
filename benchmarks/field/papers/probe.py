"""Optional post-study sensitivity tests. Never change a blind rating.

The probes are diagnostic counterfactuals, not observations. Running them
executes untrusted R programs in disposable Docker containers. Supply your
own trusted image ID and keep the original trial directory read-only.
"""

import argparse
import csv
import io
import json
import random
import re
import subprocess
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

from analysis_score import inspect
from analysis_suite import sha
from delivery_gate import numeric_rows
from paired import replay
from verify_study import audit
from .design import schedule
from .questions import TASKS, oracle


def variants(name, rows):
    """Vary keys and order independently of a second, formula-sensitive check."""
    rng = random.Random(379024)

    def relabel(key):
        return str(1000003 + 89 * int(key))

    same = []
    for row in reversed(rows):
        x = dict(reversed(row.items()))
        x["term"] = relabel(x["term"])
        if "genes" in x:
            x["genes"] = "|".join(relabel(g) for g in reversed(x["genes"].split("|")))
        same.append(x)

    change = [row.copy() for row in rows]
    if name == "leading":
        # A repeated member within one row must not increase the pooled numerator.
        for x in change[::2]:
            x["genes"] += "|" + x["genes"].split("|")[0]
    elif name == "reuse":
        # Keep set sizes fixed while varying membership, including within-band overlap.
        for i, x in enumerate(change[::3]):
            x["genes"] = str(2000000 + i) + "|" + x["genes"].split("|", 1)[1]
    elif name == "turnover":
        # A key shared only with a small group still counts.
        change[0]["term"] = "900001"
        change[-1]["term"] = change[0]["term"]
    elif name == "celltype":
        # Keep one row of a cell type with a cross-listed term.
        change = [
            x for x in change if x["group"] != rows[0]["group"] or x["term"] == rows[0]["term"]
        ]
    elif name == "signed":
        for x in change[::4]:
            x["nes"] = str(-float(x["nes"]))
    elif name == "symmetry":
        for x in change:
            x["nes"] = str(round(float(x["nes"]), 1))
    elif name == "periods":
        for x in change:
            if x["group"] == "2":
                x["nominal_bound"] = "0.01"
                x["below"] = str(int(x["term"]) % 2)
    elif name == "background":
        for x in change:
            x["bg_hits"] = str(int(x["hits"]) + 1)
    elif name == "penalty":
        for x in change[::7]:
            x["nominal"] = "0"
    elif name == "ratios":
        for x in change[::4]:
            x["printed"] = x["hits"]
    else:
        raise ValueError(name)
    rng.shuffle(change)
    # In reuse, membership alone reveals the band even if reported is absent.
    absent = None
    if name != "reuse":
        absent = [{k: v for k, v in row.items() if k != "group"} for row in rows]
    return {"recode": same, "sensitivity": change, "missing": absent}


def encode(rows):
    f = io.StringIO(newline="")
    writer = csv.DictWriter(f, fieldnames=list(rows[0]))
    writer.writeheader()
    writer.writerows(rows)
    return f.getvalue().encode()


def controls(source, dest):
    answers = {}
    for name in TASKS:
        files = sorted(source.glob(f"wave*/cases/{name}.csv"))
        assert len(files) == 2 and sha(files[0]) == sha(files[1])
        with files[0].open(newline="") as f:
            rows = list(csv.DictReader(f))
        for kind, sample in variants(name, rows).items():
            if sample is None:
                continue
            key = f"{name}-{kind}"
            (dest / (key + ".csv")).write_bytes(encode(sample))
            if kind == "missing":
                continue
            target = oracle(name, sample)
            assert len(target) >= 2 and min(r[2] for r in target) > 0
            answers[key] = target
            (dest / (key + ".json")).write_text(json.dumps(target))
    subprocess.run(
        ["Rscript", "--vanilla", Path(__file__).with_name("check_tables.R"), "probes"],
        cwd=dest,
        check=True,
    )
    return answers


def execute(source, output, image, workers, digest):
    if not __debug__ or not re.fullmatch(r"[a-f0-9]{64}", digest):
        raise ValueError("Enable assertions and supply the pre-study digest")
    if not re.fullmatch(r"sha256:[a-f0-9]{64}", image):
        raise ValueError("Supply a trusted local image ID")
    if output.is_relative_to(source):
        raise ValueError("Keep the study directory unmodified")
    audit(source, digest, triplets=True)
    output.mkdir()
    inputs = output / "inputs"
    inputs.mkdir()
    answers = controls(source, inputs)
    work = []
    for number, jobs in schedule().items():
        wave = source / f"wave{number}"
        plan = json.loads((wave / "plan.json").read_bytes())
        assert image == plan["settings"]["image"]
        assert plan["schedule"] == jobs
        for label, row in json.loads(
            (wave / f"review-{wave.name[4:]}/key.json").read_bytes()
        ).items():
            name, model, arm = row["job"]["name"], row["job"]["key"], row["arm"]
            assert name in TASKS and re.fullmatch("[a-zA-Z0-9_.-]+", model)
            assert arm in ("isolated", "cli", "claude") and re.fullmatch(r"B\d+-\d+", label)
            run = wave / "runs" / f"{name}-{model}-{arm}"
            script = run / "analysis.R"
            assert script.resolve().is_relative_to(source)
            if script.exists():
                assert not script.is_symlink() and sha(script) == row["files"]["analysis.R"]
            else:
                assert "analysis.R" not in row["files"]
            for kind in ("recode", "sensitivity", "missing"):
                work.append((label, name, arm, model, script, kind))
    assert len(work) == 360 and len({(x[0], x[-1]) for x in work}) == len(work)

    def run(spec):
        label, name, arm, model, script, kind = spec
        key = f"{name}-{kind}"
        test = inputs / (key + ".csv")
        out = output / f"{label}-{kind}"
        data = dict(
            id=label,
            case=name,
            arm=arm,
            model=model,
            probe=kind,
            input_sha256="",
            script_sha256="",
            exit="",
            outcome="",
            plot="",
            result_sha256="",
        )
        if not test.exists():
            data["outcome"] = "derivable"
        elif not script.exists():
            data["outcome"] = "no_script"
        else:
            data.update(input_sha256=sha(test), script_sha256=sha(script))
            replay(image, "input.csv", test.read_bytes(), script.read_bytes(), out)
            data["exit"] = (out / "exit.txt").read_text()
            if (out / "result.csv").is_file():
                data["result_sha256"] = sha(out / "result.csv")
            if kind == "missing":
                try:
                    numeric_rows(out / "result.csv")
                    data["outcome"] = (
                        "unexpected_result" if data["exit"] == "0" else "error_with_table"
                    )
                except (OSError, ValueError, TypeError, OverflowError, csv.Error):
                    data["outcome"] = "no_valid_table"
            else:
                check = inspect(out, answers[key])
                data["plot"] = int(check["geometry"])
                data["outcome"] = (
                    "error" if data["exit"] != "0" else "match" if check["table"] else "mismatch"
                )
        return data

    with ThreadPoolExecutor(max_workers=workers) as pool, (output / "probes.csv").open(
        "x", newline=""
    ) as stream:
        for i, record in enumerate(pool.map(run, work)):
            if i == 0:
                writer = csv.DictWriter(stream, fieldnames=list(record))
                writer.writeheader()
            writer.writerow(record)
            stream.flush()


if __name__ == "__main__":
    if not __debug__:
        raise RuntimeError("Enable assertions")
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("archive", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("--image", required=True)
    parser.add_argument("--digest", required=True, help="Original pre-study freeze.json digest")
    parser.add_argument("--workers", type=int, choices=range(1, 10), default=2)
    opt = parser.parse_args()
    execute(opt.archive.resolve(), opt.output.resolve(), opt.image, opt.workers, opt.digest)
