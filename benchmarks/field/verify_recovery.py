"""Offline protocol and known-answer controls. No inference or Docker needed."""
from collections import Counter
import csv
import json
from math import isclose
from pathlib import Path
from tempfile import TemporaryDirectory

from analysis_score import grade
from recovery_cases import TASKS, measure, oracle
from recovery_suite import BATCHES, MODELS, design, verify


def controls():
    jobs = design()
    half = len(BATCHES)//2
    for b in list(BATCHES)[:half]:
        for left, right in zip(jobs[b], jobs[b+half]):
            assert left["key"] == right["key"] and left["name"] == right["name"]
            assert left["arms"] == right["arms"][::-1]
    counts = Counter(job["name"] for group in jobs.values() for job in group)
    assert set(counts) == set(TASKS) and set(counts.values()) == {4}
    assert len(MODELS) == 18
    # Neither the middle of the fitted points nor a ratio of pooled
    # sums gives the mean pairwise distance. Include ties and duplicates.
    assert measure("voices", [{"height": h} for h in [1,1,1,1,3,3,3,3]]) == (8, 32/28)
    assert measure("paired", [{"measured": 3, "reported": None}]*25) is None
    clipped = [{"measured": 3, "reported": 2}]*19 + [{"measured": 4, "reported": 1}]
    assert measure("paired", clipped) == (20, 40)
    cross = [dict(active=a, time=t) for a,t in [(0,1),(0,2),(1,4),(1,8)]]
    n, q = measure("motors", cross)
    assert n == 4 and isclose(q, 5.4)
    # An observed model belonging to a different provider invalidates
    # the ledger even if the model name and token totals look correct.
    with TemporaryDirectory() as tmp:
        b = Path(tmp)
        folder = b/"runs"/"test-route-cli"
        folder.mkdir(parents=True)
        job = dict(key="route", name="test")
        plan = dict(models=dict(route="model"),settings=dict(
            provider="workbuddy",reviewer="reviewer",caption="judge"), limits=dict(calls=12))
        (b/"key.json").write_text(json.dumps({"masked":dict(job=job,arm="cli",files={})}))
        (b/"ratings.csv").write_text("id,original,held,prose,notes\nmasked,0,0,0,missing\n")
        charge = dict(role="worker",tokens=10,prompt=5,output=5,returned_model="westlakehpc/model")
        (folder/"usage.json").write_text(json.dumps([charge]))
        try:
            grade(b, plan, 1, b)
        except AssertionError:
            pass
        else:
            raise AssertionError("unexpected provider accepted")


def validate_inputs(base):
    for b in BATCHES:
        wave, plan = verify(base, b)
        for name in set(j["name"] for j in plan["schedule"]):
            for tag, suffix in (("clean",""), ("hold","-held")):
                with (wave/"cases"/f"{name}{suffix}.csv").open() as f:
                    rows = list(csv.DictReader(f))
                table = json.loads((wave/"cases"/f"{name}-{tag}.json").read_text())
                other = oracle(name, list(reversed(rows)))
                assert len(table) == len(other) and all(
                    x[:2] == y[:2] and isclose(x[2], y[2], rel_tol=1e-10, abs_tol=1e-10)
                    for x,y in zip(table,other))


if __name__ == "__main__":
    import sys
    controls()
    if len(sys.argv) > 1:
        validate_inputs(Path(sys.argv[1]))
    print("Recovery protocol controls passed.")
