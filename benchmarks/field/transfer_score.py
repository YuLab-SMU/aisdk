"""Independent column-wise transfer checks. Model code runs only in paired.replay."""
import csv
import json
import sys
from functools import lru_cache
from pathlib import Path

import numpy as np
import pandas as pd

from score import inspect_png


@lru_cache(None)
def reference(path):
    x = pd.read_csv(path)
    if path.stem == "housing":
        end = x.year.max()
        x = x[x.sales.gt(0) & x.volume.notna()]
        pairs = x[x.year.eq(end - 1)].merge(x[x.year.eq(end)], on=["city", "month"],
                                            validate="one_to_one")
        groups = pairs.groupby("city")
        out = groups.size().to_frame("months")
        for key in ("x", "y"):
            out[key] = groups["volume_" + key].sum() / groups["sales_" + key].sum()
        out["change"] = out.y / out.x - 1
        return out[out.months >= 5]
    if path.stem == "storms":
        x["when"] = pd.to_datetime(x[["year", "month", "day", "hour"]], utc=True)
        x["first64"] = x.when.where(x.wind.ge(64))
        storms = x.groupby(["year", "name"])[["when", "first64"]].min()
        storms["hours"] = (storms.first64 - storms.when).dt.total_seconds() / 3600
        return storms.groupby(level=0).hours.agg(["size", "count", "median"]).dropna()
    if path.stem == "labor":
        d = x.set_index(pd.to_datetime(x.date).dt.to_period("M")).uempmed
        delta = (d - d.shift(12, freq="M")).dropna().sort_index()
        rows = []
        for year, part in delta.groupby(delta.index.year):
            if len(part) == 12:
                # The source is in tenths. Binary roundoff cannot break ties.
                part = part.round(1)
                rows.append((year, part.idxmax().month, part.max(), part.mean()))
        return pd.DataFrame(rows, columns=["year", "month", "peak", "average"]).set_index("year")
    if path.stem == "counties":
        x["poor"] = x.poppovertyknown * x.percbelowpoverty / 100
        by = x.groupby(["state", "inmetro"])[["poor", "poppovertyknown"]].sum()
        n = by.poppovertyknown.unstack()
        rates = (by.poor / by.poppovertyknown).unstack()
        return pd.DataFrame(dict(nonmetro=n[0], metro=n[1], rate0=rates[0], rate1=rates[1],
                                 gap=rates[0] - rates[1]))
    if path.stem == "mileage":
        both = x.groupby(["manufacturer", "model", "year"]).hwy.mean().unstack().dropna()
        groups = both.groupby(level=0)
        out = groups.mean()
        out["pairs"] = groups.size()
        out["gain"] = out[2008] - out[1999]
        return out
    raise ValueError(path)


def compare(path, ref):
    """Match by complete vectors, consuming a different column for each metric."""
    if not path.is_file():
        return "missing"
    try:
        with path.open(encoding="utf-8-sig", newline="") as fp:
            header = next(csv.reader(fp))
        if len(header) > 128 or len(set(header)) != len(header):
            return "invalid headers"
        data = pd.read_csv(path, nrows=len(ref) + 1)
        if len(data) != len(ref):
            return "row count"
        candidates = [c for c in data if set(data[c]) == set(ref.index)]
        if not candidates:
            return "keys"
        for key in candidates:
            table = data.set_index(key, verify_integrity=True).reindex(ref.index)
            num = table.select_dtypes(include="number")
            matches = {}
            for metric, truth in ref.items():
                factors = (1, 100) if metric in ("change", "rate0", "rate1", "gap") else (1,)
                matches[metric] = [c for c in num if any(
                    np.allclose(num[c], truth * scale, rtol=1e-7, atol=1e-10)
                    for scale in factors)]
            # At most five metrics. Find an injective assignment.
            used = {}
            def assign(metric, seen):
                for col in matches[metric]:
                    if col in seen:
                        continue
                    seen.add(col)
                    if col not in used or assign(used[col], seen):
                        used[col] = metric
                        return True
                return False
            if all(assign(metric, set()) for metric in matches):
                return "match"
        return "values " + ",".join(str(k) for k, v in matches.items() if not v)
    except (StopIteration, OSError, ValueError, TypeError, csv.Error):
        return "invalid CSV"


def score(root, folder):
    case, model, arm = folder.name.split("-")
    trace = folder / "trace.json"
    run = json.loads(trace.read_text()) if trace.is_file() else {}
    reqs = run.get("requests", [])
    cmds = folder / "commands.json"
    commands = json.loads(cmds.read_text()) if cmds.is_file() else []
    status = run.get("status", "runner_failure")
    row = dict(case=case, model=model, arm=arm, status=status, calls=len(reqs),
               seconds=run.get("seconds"), tokens=sum(r.get("tokens") or 0 for r in reqs),
               commands=len(commands), views=run.get("views"),
               transport_errors=sum(r.get("reason") == "transport_error" for r in reqs),
               length=sum(r.get("reason") == "length" for r in reqs))
    ok = True
    for mode in ("original", "clean", "hold"):
        target = folder if mode == "original" else folder / mode
        ref = reference((root / "hold" if mode == "hold" else root) / (case + ".csv"))
        code = target / "exit.txt"
        exit_ok = mode == "original" or (code.is_file() and code.read_text().strip() == "0")
        png, edges = inspect_png(target / "plot.png")
        value = compare(target / "result.csv", ref)
        row[mode] = value
        row[mode + "_png"] = png
        row[mode + "_edges"] = edges
        row[mode + "_ok"] = exit_ok and value == "match" and png
        ok = ok and row[mode + "_ok"]
    row["complete"] = ok and status == "completed"
    return row


def controls(root):
    from tempfile import TemporaryDirectory
    with TemporaryDirectory() as tmp:
        f = Path(tmp) / "result.csv"
        for source in sorted(root.glob("*.csv")):
            ref = reference(source)
            held = reference(root / "hold" / source.name)
            for actual, other in [(ref, held), (held, ref)]:
                assert len(actual) and np.isfinite(actual).all().all()
                actual.iloc[::-1, ::-1].to_csv(f)
                assert compare(f, actual) == "match"
                assert compare(f, other) != "match"
                for k in actual:
                    bad = actual.copy()
                    bad.iloc[0, bad.columns.get_loc(k)] += 1
                    bad.to_csv(f)
                    assert compare(f, actual) != "match"
                actual.iloc[:-1].to_csv(f)
                assert compare(f, actual) != "match"
            print(source.stem, len(ref), len(held))


if __name__ == "__main__":
    root = Path(sys.argv[1])
    controls(root)
    if len(sys.argv) > 2:
        out = Path(sys.argv[2])
        manifest = json.loads((out / "manifest.json").read_text())
        rows = [score(root, out / name) for name in manifest["jobs"]]
        table = pd.DataFrame(rows)
        table.to_csv(out / "scores.csv", index=False)
        print(table.groupby("arm")[["clean_ok", "hold_ok", "complete", "transport_errors"]].sum())
