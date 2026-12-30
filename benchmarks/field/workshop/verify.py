"""Check the projections and numeric targets against local workshop files."""

from pathlib import Path

from .questions import TASKS, oracle
from .sources import materialize
from verify_inputs import verify_inputs


def check_workshop(source, root, samples):
    script = Path(__file__).resolve().with_name("check_tables.R")
    verify_inputs(source, root, samples, TASKS, materialize, oracle, script)
    print("Workshop source hashes, projections, prompts and both numeric implementations agree.")
