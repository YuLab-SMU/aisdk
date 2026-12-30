"""Export a local, read-only comparison of sealed agent trajectories."""
import argparse
import base64
from collections import defaultdict
import json
from pathlib import Path

from analysis_score import read
from verify_study import audit, read_csv

STAGES = ("draft", "first_review", "interrupted", "recovery", "repair", "recheck")
FIELDS = ("role", "returned_model", "reason", "elapsed", "error_class", "prompt", "output", "tokens")


def project(usage, delivery):
    """Only publish billing metadata. Model content and tool results stay separate."""
    events = []
    for seq, item in enumerate(usage, start=1):
        event = {k: item.get(k) for k in FIELDS}
        event["stages"] = [k for k in STAGES if delivery.get(k + "_call") == seq]
        events.append(event)
    return events


def audit_rows(delivery):
    # The judge may review a draft which never became a final answer.
    # Retain its verdicts without publishing the candidate or reasoning.
    return [
        {key: item.get(key) for key in ("id", "status", "rows", "caveat")}
        for item in delivery.get("claim_audit") or []
    ]


def artifact(path):
    if path.is_symlink():
        raise ValueError("Unexpected symbolic link")
    if not path.exists():
        return None
    raw = path.read_bytes()
    if not raw.startswith(b"\x89PNG\r\n\x1a\n"):
        raise ValueError("Expected PNG")
    return base64.b64encode(raw).decode("ascii")


def load_study(source, digest, triplets=False):
    """Project one group per planned question and worker, independent of input order."""
    audit(source, digest, triplets=triplets)
    required = ("isolated", "cli", "claude") if triplets else ("isolated", "cli")
    results = source / "results"
    stops = {r["id"]: r["diagnosis"] for r in read_csv(results / "stops.csv")}
    groups = defaultdict(dict)
    for row in read_csv(results / "trials.csv"):
        batch, case, model = (row[k] for k in ("batch", "case", "model"))
        arm, label = row["arm"], row["id"]
        wave = source / ("wave" + batch)
        packet = wave / ("review-" + batch) / "packet"
        run = wave / "runs" / f"{case}-{model}-{arm}"
        trace = read(run / "trace.json", {})
        usage = read(run / "usage.json")
        # Do not attach input paths, credentials, private intermediate responses
        # or tool arguments. Commands have a separate ledger with no call index.
        tools = [
            ["view" if t["command"] == "view_plot" else "shell", t.get("status")]
            for t in read(run / "commands.json", [])
        ]
        if len(usage) != int(row["calls"]) or len(tools) != int(row["tools"]):
            raise ValueError(f"Ledger mismatch for {label}")
        entry = groups[batch, case, model]
        if not entry:
            entry.update(
                case=case, model=model, round=row["round"], batch=batch,
                question=(packet / (case + ".txt")).read_text(),
                original=read(packet / (case + "-clean.json")),
                held=read(packet / (case + "-hold.json")),
            )
        if arm in entry or arm not in required:
            raise ValueError(f"Duplicate or unknown arm for {label}")
        visible = ("id", "position", "strict", "completed", "reason", "status", "calls", "seconds",
                   "missing", "tokens", "table", "replay", "refresh", "chart", "held_chart", "prose",
                   "notes", "ready", "failure", "timeouts", "retried", "recovery_call", "repair_call")
        delivery = trace.get("delivery") or {}
        entry[arm] = dict(
            {key: row[key] for key in visible},
            answer=trace.get("text", ""), diagnosis=stops.get(label),
            original=artifact(packet / (label + "-original.png")),
            held=artifact(packet / (label + "-held.png")),
            events=project(usage, delivery), commands=tools, claims=audit_rows(delivery),
        )
    if not all(all(k in pair for k in required) for pair in groups.values()):
        raise ValueError("Missing comparison")
    return list(groups.values())


def render(pairs):
    serialized = json.dumps(pairs, ensure_ascii=False, separators=(",", ":"), allow_nan=False)
    template = Path(__file__).with_name("replay.html").read_text(encoding="utf-8")
    return template.replace("%%PAIRS%%", serialized.replace("<", r"\u003c"))


if __name__ == "__main__":
    if not __debug__:
        raise RuntimeError("Run with assertions enabled.")
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--study", nargs=2, action="append", required=True, metavar=("DIR", "SHA256"))
    parser.add_argument("--output", required=True, type=Path)
    parser.add_argument("--triplets", action="store_true", help="Include Claude Code")
    args = parser.parse_args()
    records = [r for path, sha in args.study for r in load_study(Path(path).resolve(), sha, args.triplets)]
    ids = [r[arm]["id"] for r in records for arm in ("isolated", "cli", "claude") if arm in r]
    if len(ids) != len(set(ids)):
        raise ValueError("Study IDs must be unique")
    html = render(records)
    with args.output.open("x", encoding="utf-8") as f:
        f.write(html)
    print(len(records), "groups saved")
