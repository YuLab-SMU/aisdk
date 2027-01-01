"""Audit an extracted WorkBuddy field study using the checkout's scorer.

Never import a module from the archive or launch a generated script.
This validates internal consistency. Keep the pre-launch digest separately.
"""

import argparse
from collections import Counter, defaultdict
import csv
import json
import re
import shutil
from pathlib import Path
from tempfile import TemporaryDirectory

from analysis_score import grade, read
from analysis_suite import LIMITS, RULES, RUBRIC, sha


def check_split(original, first, second):
    """Rows may repeat. The same individual record may not be withheld twice."""
    items = Counter(original)
    k = len(original) // 8
    assert k > 0
    dropped = Counter()
    for sample in (first, second):
        subset = Counter(sample)
        assert len(sample) == len(original) - k and subset <= items
        dropped.update(items - subset)
    assert dropped <= items


def check_bindings(schedule, records, triplets=False):
    """Require a bijection, even if several models share a question."""
    required = ["claude", "cli", "isolated"] if triplets else ["cli", "isolated"]
    expected = Counter()
    for job in schedule:
        assert sorted(job["arms"]) == required
        for arm in job["arms"]:
            expected[json.dumps(job, sort_keys=True), arm] += 1
    actual = Counter((json.dumps(row["job"], sort_keys=True), row["arm"]) for row in records)
    assert expected == actual and set(actual.values()) == {1}


def check_usage(requests, provider, worker, reviewers, arm, limit):
    assert 0 < len(requests) <= limit
    for item in requests:
        role = item["role"]
        assert role == "worker" or (role == "review" and arm == "isolated")
        if arm == "claude":
            assert item["requested"] == f"{provider}/{worker}"
            assert set(item["tools"]) <= {"mcp__bench__terminal", "EndConversation", "ToolSearch"}
        allowed = [worker] if role == "worker" else reviewers
        if item.get("returned_model") or not item.get("error_class"):
            assert item.get("returned_model") in [f"{provider}/{name}" for name in allowed]
        if item.get("tokens") is None:
            assert item.get("error_class")
        else:
            assert item["tokens"] == item["prompt"] + item["output"]
            assert min(item["prompt"], item["output"]) >= 0


def read_csv(path):
    with path.open(encoding="utf-8-sig", newline="") as f:
        return list(csv.DictReader(f))


def files_match(root, hashes):
    for k, digest in hashes.items():
        file = (root / k).resolve()
        assert file.is_relative_to(root.resolve()) and sha(file) == digest, file


def check_samples(roots):
    def rows(p):
        with p.open(newline="") as f:
            return list(map(tuple, csv.reader(f)))

    for case, sources in roots.items():
        a, b = sources
        x, y = [d / f"{case}.csv" for d in sources]
        assert sha(x) == sha(y)
        raw = rows(x)
        first, second = [rows(d / f"{case}-held.csv") for d in (a, b)]
        assert raw[0] == first[0] == second[0]
        check_split(raw[1:], first[1:], second[1:])


def check_packet(wave, review, keys):
    """Bind each masked answer, reference table and displayed image back to its run."""
    packet = review / "packet"
    reports = read(packet / "reports.json")
    assert len(reports) == len(keys) and {x["id"] for x in reports} == set(keys)
    for report in reports:
        label = report["id"]
        assert re.fullmatch(r"B[0-9]+-[0-9]+", label)
        record = keys[label]
        job = record["job"]
        name = job["name"]
        run = wave / "runs" / f"{name}-{job['key']}-{record['arm']}"
        assert all((run / file).resolve().is_relative_to(run.resolve()) for file in record["files"])
        trace = read(run / "trace.json", {})
        assert report == dict(id=label, case=name, answer=trace.get("text", ""))
        for suffix in [".txt", "-clean.json", "-hold.json"]:
            assert sha(packet / (name + suffix)) == sha(wave / "cases" / (name + suffix))
        for tag, folder in (("original", run), ("held", run / "hold")):
            shown = packet / f"{label}-{tag}.png"
            if shown.exists():
                assert sha(shown) == sha(folder / "plot.png")


def audit(source, digest=None, *, triplets=False):
    frozen = read(source / "freeze.json")
    if digest:
        assert sha(source / "freeze.json") == digest
    files_match(source, {k: frozen["sha256"][k] for k in ("registered.json", "protocol.txt")})
    if triplets:
        files_match(source, {"cli-version.txt": frozen["sha256"]["cli-version.txt"]})
    locked = read(source / "ratings-sha.json")
    files_match(source, locked)
    registry = read(source / "registered.json")
    assert registry["plans"] and registry["workers"] > 0
    expected_ratings = set()
    intervals = []
    arms = defaultdict(list)
    samples = defaultdict(list)
    results = {}
    for number, h in sorted(registry["plans"].items(), key=lambda i: int(i[0])):
        b = int(number)
        wave = source / f"wave{b}"
        cases = wave / "cases"
        review = wave / f"review-{b}"
        expected_ratings.add(str((review / "ratings.csv").relative_to(source)))
        assert sha(wave / "plan.json") == h
        plan = read(wave / "plan.json")
        assert plan["limits"] == LIMITS and plan["rules"] == RULES and plan["rubric"] == RUBRIC
        assert plan["registered"] <= frozen["frozen"]
        files_match(wave, plan["sha256"])
        files_match(source / "field", plan["scripts"])
        keys = read(review / "key.json")
        check_bindings(plan["schedule"], keys.values(), triplets)
        settings = plan["settings"]
        reviewers = [settings[k] for k in ("reviewer", "caption")]
        assert settings["provider"] == "workbuddy"
        if registry.get("invariants"):
            from invariants.design import MODELS as flash
            assert plan["models"] == flash
            assert all(m == k and k.endswith("-flash") for k, m in flash.items())
            assert all(m in flash for m in reviewers)
            assert all(settings[k] is True for k in ("inspect_source", "record_queries", "propositions"))
        elif registry.get("logic"):
            from logic.design import MODELS as flash
            assert plan["models"] == flash
            assert all(m == k and k.endswith("-flash") for k, m in flash.items())
            assert all(m in flash for m in reviewers)
            assert all(settings[k] is True for k in ("inspect_source", "record_queries", "propositions"))
        expected_runs = set()
        for job in plan["schedule"]:
            name, key = job["name"], job["key"]
            assert job["batch"] == b and all(
                re.fullmatch(r"[a-zA-Z0-9_.-]+", k) for k in [name, key]
            )
            arms[name, key].append(job["arms"])
            if cases not in samples[name]:
                samples[name].append(cases)
            last = frozen["frozen"]
            for arm in job["arms"]:
                loc = wave / "runs" / f"{name}-{key}-{arm}"
                expected_runs.add(loc)
                stamp = read(loc / "sealed")
                assert last <= stamp["start"] <= stamp["end"]
                intervals.extend([(stamp["start"], 1), (stamp["end"], -1)])
                last = stamp["end"]
                assert sha(loc / "visible.csv") == sha(cases / f"{name}.csv")
                assert (loc / "rules.txt").read_text().strip() == RULES
                assert (loc / "question.txt").read_text().strip() == (
                    cases / f"{name}.txt"
                ).read_text().strip()
                assert len(read(loc / "commands.json", [])) <= LIMITS["tools"]
                if arm == "claude":
                    trace = read(loc / "trace.json")
                    assert trace["requests"] == read(loc / "usage.json")
                    if trace["status"] == "completed":
                        cli = trace["claude"]
                        assert cli["exit"] == 0 and cli["subtype"] == "success"
                        assert trace["requests"][-1]["reason"] == "stop"
                check_usage(
                    read(loc / "usage.json"),
                    settings["provider"],
                    plan["models"][key],
                    reviewers,
                    arm,
                    LIMITS["calls"],
                )
        assert expected_runs == {
            p for p in (wave / "runs").iterdir() if p.is_dir() and p.name != "__pycache__"
        }
        check_packet(wave, review, keys)
        with TemporaryDirectory() as tmp:
            staging = Path(tmp)
            for name in ("ratings.csv", "key.json"):
                shutil.copyfile(review / name, staging / name)
            grade(wave, plan, b, staging)
            for row in read_csv(staging / "scores.csv"):
                assert row["id"] not in results
                results[row["id"]] = row
    active = 0
    for _, change in sorted(intervals):
        active += change
        assert 0 <= active <= registry["workers"]
    assert active == 0
    assert expected_ratings == set(locked)
    assert all(len(seq) == 2 and seq[0] == seq[1][::-1] for seq in arms.values())
    assert set(Counter(name for name, key in arms).values()) == {2}
    check_samples(samples)
    saved = read_csv(source / "results/trials.csv")
    assert len(saved) == len(results) == len(set(row["id"] for row in saved))
    for row in saved:
        score = results[row["id"]]
        assert all(row[k] == v for k, v in score.items()), row["id"]
    size, label = (3, "triplets,") if triplets else (2, "pairs,")
    print(len(samples), "tasks,", len(results) // size, label, len(results), "trials verified")
    return samples


if __name__ == "__main__":
    if not __debug__:
        raise RuntimeError("Run with assertions enabled.")
    args = argparse.ArgumentParser(description=__doc__)
    args.add_argument("archive", type=Path, help="Extracted study directory")
    args.add_argument("--digest", help="Recorded SHA-256 of freeze.json")
    mode = args.add_mutually_exclusive_group()
    mode.add_argument("--papers", type=Path, help="Rebuild article triplets using local JATS XML")
    mode.add_argument("--triplets", action="store_true", help="Require Claude Code on every task")
    mode.add_argument("--workshop", type=Path, help="Optional Intro-to-DGE-master/data folder")
    opts = args.parse_args()
    samples = audit(
        opts.archive.resolve(), opts.digest, triplets=bool(opts.triplets or opts.papers)
    )
    if opts.papers:
        from papers.verify import check_papers

        check_papers(opts.papers, opts.archive.resolve(), samples)
    if opts.workshop:
        from workshop.verify import check_workshop

        check_workshop(opts.workshop, opts.archive.resolve(), samples)
