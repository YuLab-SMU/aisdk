"""Check the projections and numeric targets against local papers files."""

from pathlib import Path

from .questions import TASKS, oracle
from .sources import materialize
from verify_inputs import verify_inputs


def check_papers(source, root, samples):
    import json
    from .design import schedule

    expected = schedule()
    assert {str(b) for b in expected} == set(
        json.loads((root / "registered.json").read_bytes())["plans"]
    )
    for b, jobs in expected.items():
        assert json.loads((root / f"wave{b}/plan.json").read_bytes())["schedule"] == jobs
    script = Path(__file__).resolve().with_name("check_tables.R")
    verify_inputs(source, root, samples, TASKS, materialize, oracle, script)
    print("Papers source hashes, projections, prompts and both numeric implementations agree.")
