"""Offline checks on saved deliveries. This module never executes submitted code."""
import csv
from functools import lru_cache
import hashlib
import json
from pathlib import Path
import re
import sys

import numpy as np
import pandas as pd
from PIL import Image

from delivery_gate import numeric_rows, bar_check, plot_feedback


@lru_cache(None)
def reference(path):
    x = pd.read_csv(path)
    if path.stem == "weather":
        keys = ["year", "month", "day", "hour"]
        hourly = x.groupby(keys + ["origin"]).temp.mean().unstack().dropna()
        assert hourly.shape[1] == 3
        ranges = hourly.max(axis=1) - hourly.min(axis=1)
        days = ranges.groupby(level=[0, 1, 2]).agg(["max", "size"])
        valid = days[days["size"] >= 18]
        out = valid.groupby(level="month")["max"].agg(["size", "mean"])
    elif path.stem == "survey":
        d = x.dropna(subset=["ageGroup", "vocab"]).copy()
        d["hit"] = d.vocab.ge(8)
        bands = d.groupby(["year", "ageGroup"]).hit.agg(["mean", "size"])
        counts = bands["size"].unstack(fill_value=0)
        assert len(counts.columns) == 5
        weights = counts.sum() / len(d)
        rates = bands["mean"].unstack().mul(weights).sum(axis=1) * 100
        out = pd.DataFrame(dict(size=counts.sum(axis=1), mean=rates))[counts.min(axis=1) >= 80]
    elif path.stem == "quakes":
        d = x[x.stations >= 15].copy()
        d["band"] = (d.depth // 100) * 100
        by = d.groupby("band").mag
        # Independent shortcut: leave-one-out distance is n/(n-1) times
        # distance to the full group mean.
        n = by.transform("size")
        d["error"] = (d.mag - by.transform("mean")).abs() * n / (n - 1)
        out = d.groupby("band").error.agg(["size", "mean"])
        out = out[out["size"] >= 35]
    elif path.stem == "ratings":
        by = x.groupby(["dept", "d", "service"]).y.agg(["size", "mean"])
        eligible = by["size"].unstack(fill_value=0).min(axis=1) >= 3
        means = by["mean"].unstack()[eligible]
        out = (means[1] - means[0]).abs().groupby(level="dept").agg(["size", "median"])
        out = out[out["size"] >= 5].rename(columns={"median": "mean"})
    elif path.stem == "markets":
        levels = x.set_index("day").sort_index()[["DAX", "SMI", "CAC", "FTSE"]]
        levels = levels.reindex(range(levels.index.min(), levels.index.max()+1))
        drops = (1 - levels / levels.rolling(20).max()) * 100
        out = pd.DataFrame(dict(size=drops.count(), mean=drops.quantile(.9)))
        out.index = range(1, 5)
    elif path.stem == "growth":
        z = x.pivot(index=["Diet","Chick"], columns="Time", values="weight")[[0,8,20]].dropna()
        delta = ((z[20]-z[8])/12 - (z[8]-z[0])/8).abs()
        out = delta.groupby(level="Diet").agg(["size", "median"]).rename(columns={"median":"mean"})
    else:
        from claims_suite import compute
        out = compute(path.stem, x)
    return [(int(g), int(r["size"]), float(r["mean"])) for g, r in out.iterrows()]


def table_ok(path, ref):
    try:
        data = numeric_rows(path)
        return len(ref) == len(data) and all(
            a == k and b == n and abs(c - v) <= 1e-7 * max(1, abs(v))
            for (a, b, c), (k, n, v) in zip(data, ref))
    except (ValueError, OSError, TypeError, csv.Error, OverflowError):
        return False


def reported_numbers(text, ref):
    """Check presence, with rounding tolerance. Review association, meaning and units separately."""
    cleaned = re.sub(r"(?<=\d),(?=\d{3}\b)", "", text)
    nums = [float(a) for a in re.findall(r"\d+(?:\.\d+)?", cleaned)]
    peak = max(v for _, _, v in ref)
    return (all(g in nums and n in nums for g, n, v in ref if v == peak) and
            any(abs(a - peak) < .00501 for a in nums))


def trial_usage(folder, trace):
    # A ledger proves that requests started. It cannot prove completion.
    ledger = folder / "usage.json"
    if "requests" in trace:
        requests = trace["requests"]
    else:
        requests = json.loads(ledger.read_text()) if ledger.is_file() else []
    missing = sum(q.get("tokens") is None for q in requests)
    return dict(calls=len(requests), missing_usage=missing,
                usage_complete=bool(trace and requests and not missing),
                interrupted=sum(q.get("reason") == "transport_error" for q in requests),
                tokens=sum(q.get("tokens") or 0 for q in requests))


def score(folder, root):
    task, model, arm = folder.name.split("-")
    t = json.loads((folder / "trace.json").read_text()) if (folder / "trace.json").is_file() else {}
    row = dict(task=task, model=model, arm=arm, status=t.get("status", "runner_error"),
               reason=(t.get("decision") or {}).get("reason", t.get("status", "runner_error")),
               seconds=t.get("seconds"), views=t.get("views", 0), **trial_usage(folder, t))
    ref = reference(root / (task + ".csv"))
    row["numbers"] = reported_numbers(t.get("text", ""), ref)
    for stage in ["original", "clean", "hold"]:
        out = folder if stage == "original" else folder / stage
        truth = ref if stage != "hold" else reference(root / "hold" / (task + ".csv"))
        png = out / "plot.png"
        row[stage+"_table"] = table_ok(out / "result.csv", truth)
        row[stage+"_bars"] = bar_check(png, truth)
        rc = out / "exit.txt"
        ok = stage == "original" or (rc.is_file() and rc.read_text() == "0")
        row[stage+"_ok"] = ok and row[stage+"_table"] and row[stage+"_bars"] != "no image"
    row["complete"] = (row["status"] == "completed" and row["original_ok"] and
                       row["clean_ok"] and row["hold_ok"])
    if (folder / "claims.txt").exists():
        from claims_suite import assertions
        answer = t.get("text", "")
        expected = assertions(ref, root / (task + ".csv"))
        lines = [x.strip() for x in answer.splitlines() if x.strip()]
        for key, value in expected.items():
            row["claim_" + key] = lines.count(f"[{key}] {value}") == 1
        row["grounded"] = (len(lines) == len(expected) and
                           all(row["claim_" + k] for k in expected))
    return row


def controls(root):
    from tempfile import TemporaryDirectory
    from PIL import ImageDraw
    with TemporaryDirectory() as tmp:
        folder = Path(tmp)
        assert not trial_usage(folder, {})["usage_complete"]
        calls = [dict(tokens=31), dict(reason="transport_error", tokens=None)]
        (folder / "usage.json").write_text(json.dumps(calls))
        assert trial_usage(folder, {}) == dict(calls=2, missing_usage=1, interrupted=1,
                                              tokens=31, usage_complete=False)
        # A complete trace supersedes the ledger, never double count it.
        complete = trial_usage(folder, dict(requests=[dict(tokens=31), dict(tokens=8)]))
        assert complete["usage_complete"] and complete["tokens"] == 39
        for name in sorted(x.stem for x in root.glob("*.csv")):
            orig, held = [reference(folder / (name + ".csv")) for folder in (root, root / "hold")]
            assert orig != held
            for truth in (orig, held):
                assert len(truth) >= 3 and np.isfinite(truth).all()
                table = Path(tmp) / "result.csv"
                img = Path(tmp) / "plot.png"
                for i in [None, 0, 1, 2]:
                    data = [list(v) for v in truth]
                    if i is not None:
                        data[0][i] += 1
                    pd.DataFrame(data[::-1], columns=["group","n","value"]).to_csv(table,index=False)
                    assert table_ok(table, truth) == (i is None)
                # Unit controls only. Every field-trial image is produced by a real R script.
                peak = max(t[2] for t in truth)
                for bad in [False, True]:
                    canvas = Image.new("RGB", (1200, 600), "white")
                    draw = ImageDraw.Draw(canvas)
                    for j, (_, _, v) in enumerate(truth):
                        x = int(1100 * j / len(truth)) + 10
                        height = int(500 * v / peak * (.4 if bad and v == peak else 1))
                        draw.rectangle((x,550-height,x+int(490/len(truth)),550), fill="steelblue")
                    canvas.save(img)
                    assert (bar_check(img, truth) == "match") != bad
                    assert bool(plot_feedback(img, truth)) == bad
                    if not bad:
                        draw.line((2,0,50,0),fill="black",width=2)
                        canvas.save(img)
                        assert "margin" in plot_feedback(img, truth)
                assert not reported_numbers("no results", truth)
                assert reported_numbers(" ".join(f"{g} {n} {v:.2f}" for g,n,v in truth if v == peak), truth)


if __name__ == "__main__":
    root = Path(sys.argv[1])
    controls(root)
    if len(sys.argv) > 2:
        out = Path(sys.argv[2])
        manifest = json.loads((out / "manifest.json").read_text())
        for key in ["scripts", "inputs"]:
            for file, expected in manifest[key].items():
                path = (root if key == "inputs" else out) / file
                if hashlib.sha256(path.read_bytes()).hexdigest() != expected:
                    raise ValueError(f"Changed {file}")
        df = pd.DataFrame([score(out / job, root) for job in manifest["jobs"]])
        df.to_csv(out / "scores.csv", index=False)
        print(df.groupby("arm")[["clean_ok","hold_ok","complete","numbers","interrupted"]].sum())
