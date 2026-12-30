"""Compare the registered workshop projections to the local course files."""

from pathlib import Path
import csv
import hashlib
import json
import math
import subprocess
from tempfile import TemporaryDirectory

from .questions import TASKS, oracle
from .sources import materialize
from audit_cases import REPORT


def check_workshop(source, root, samples):
    assert set(samples) == set(TASKS)
    with TemporaryDirectory() as temp:
        out = Path(temp)
        materialize(source, out)
        meta = json.loads((out / "provenance.json").read_bytes())
        evidence = root / "inputs/provenance.json"
        assert meta == json.loads(evidence.read_bytes())
        assert (
            hashlib.sha256(evidence.read_bytes()).hexdigest()
            == json.loads((root / "registered.json").read_bytes())["sources"]
        )
        for name, paths in samples.items():
            units, question = TASKS[name]
            for folder in paths:
                assert (
                    folder / f"{name}.txt"
                ).read_text().strip() == f"{question} Unit: {units}. {REPORT}"
                assert (folder / f"{name}.csv").read_bytes() == (out / f"{name}.csv").read_bytes()
                for tag, suffix in (("clean", ""), ("hold", "-held")):
                    with (folder / f"{name}{suffix}.csv").open(newline="") as stream:
                        actual = oracle(name, list(csv.DictReader(stream)))
                    supplied = json.loads((folder / f"{name}-{tag}.json").read_bytes())
                    assert len(actual) == len(supplied)
                    for a, b in zip(actual, supplied):
                        assert a[:2] == b[:2] and math.isclose(a[2], b[2], abs_tol=1e-8, rel_tol=0)
    script = Path(__file__).resolve().with_name("check_tables.R")
    subprocess.run(["Rscript", "--vanilla", script], cwd=root, check=True)
    print("Workshop source hashes, projections, prompts and both numeric implementations agree.")
