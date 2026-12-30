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

from delivery_gate import numeric_rows, digest_plot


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
    else:
        raise ValueError(path)
    return [(int(g), int(r["size"]), float(r["mean"])) for g, r in out.iterrows()]


def table_ok(path, ref):
    try:
        data = numeric_rows(path)
        return len(ref) == len(data) and all(
            a == k and b == n and abs(c - v) <= 1e-7 * max(1, abs(v))
            for (a, b, c), (k, n, v) in zip(data, ref))
    except (ValueError, OSError, TypeError, csv.Error, OverflowError):
        return False


def bar_check(path, ref):
    """Recover the solid bar silhouettes and compare with the oracle, in order.
    The printed labels, units, text collisions and axis range need visual review."""
    try:
        digest_plot(path)
        with Image.open(path) as im:
            rgb = np.array(im.convert("RGB"), dtype=np.int32)
    except (ValueError, OSError, Image.DecompressionBombError):
        return "no image"
    # Detect a common non-background fill, ignoring axes and anti-aliased edges.
    h, w, _ = rgb.shape
    index = (rgb[:, :, 0] << 16) + (rgb[:, :, 1] << 8) + rgb[:, :, 2]
    colors, areas = np.unique(index, return_counts=True)
    target = np.array([r[2] for r in ref])
    for color in colors[np.argsort(areas)[::-1][:8]]:
        if min(color >> 16, (color >> 8) & 255, color & 255) > 225:
            continue
        pixels = index == color
        valid = pixels.sum(axis=0) >= max(6, int(0.012 * h))
        starts = np.where(valid & ~np.r_[False, valid[:-1]])[0]
        ends = np.where(valid & ~np.r_[valid[1:], False])[0] + 1
        spans = [(a, b) for a, b in zip(starts, ends) if b - a >= max(3, w * .10 / len(ref))]
        if len(spans) != len(ref):
            continue
        bounds = []
        for a, b in spans:
            lines = np.flatnonzero(pixels[:, a:b].mean(axis=1) > .46)
            if len(lines) == 0:
                break
            bounds.append((lines[0], lines[-1]))
        if len(bounds) != len(ref):
            continue
        tops, bases = np.array(bounds).T
        heights = bases - tops + 1
        fit = np.dot(target, heights) / np.dot(target, target)
        if (np.ptp(bases) <= max(3, .01*h) and heights.max() >= .2*h and
                np.max(np.abs(heights - fit * target)) <= max(3, .018*heights.max())):
            return "match"
    return "review"


def reported_numbers(text, ref):
    """Check presence, with rounding tolerance. Review association, meaning and units separately."""
    cleaned = re.sub(r"(?<=\d),(?=\d{3}\b)", "", text)
    nums = [float(a) for a in re.findall(r"\d+(?:\.\d+)?", cleaned)]
    peak = max(v for _, _, v in ref)
    return (all(g in nums and n in nums for g, n, v in ref if v == peak) and
            any(abs(a - peak) < .00501 for a in nums))


def score(folder, root):
    task, model, arm = folder.name.split("-")
    t = json.loads((folder / "trace.json").read_text()) if (folder / "trace.json").is_file() else {}
    requests = t.get("requests", [])
    row = dict(task=task, model=model, arm=arm, status=t.get("status", "runner_error"),
               reason=t.get("decision", {}).get("reason", t.get("status", "runner_error")),
               calls=len(requests), seconds=t.get("seconds"), views=t.get("views", 0),
               missing_usage=sum(q.get("tokens") is None for q in requests),
               interrupted=sum(q.get("reason") == "transport_error" for q in requests),
               tokens=sum(q.get("tokens") or 0 for q in requests))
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
    return row


def controls(root):
    from tempfile import TemporaryDirectory
    from PIL import ImageDraw
    with TemporaryDirectory() as tmp:
        for name in ("quakes", "survey", "weather"):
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
                        height = int(500 * v / peak * (.4 if bad and j == 0 else 1))
                        draw.rectangle((x,550-height,x+24,550), fill="steelblue")
                    canvas.save(img)
                    assert (bar_check(img, truth) == "match") != bad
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
