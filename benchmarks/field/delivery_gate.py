"""Public, task-independent preflight. No access to reference answers or replacement data."""
import csv
import hashlib
import json
import math
from pathlib import Path
import sys
from tempfile import TemporaryDirectory

import numpy as np
from PIL import Image
from paired import collect, replay


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def numeric_rows(path):
    with path.open(encoding="utf-8-sig", newline="") as handle:
        data = csv.DictReader(handle)
        if sorted(data.fieldnames or []) != ["group", "n", "value"]:
            raise ValueError("schema")
        rows = []
        for row in data:
            if len(row) != 3 or len(rows) >= 100:
                raise ValueError("size")
            g, n, v = (float(row[c]) for c in ("group", "n", "value"))
            if not g.is_integer() or not n.is_integer() or n <= 0 or not math.isfinite(v):
                raise ValueError("non-numeric")
            rows.append([int(g), int(n), v])
    if not rows or len({row[0] for row in rows}) != len(rows):
        raise ValueError("keys")
    return sorted(rows)


def digest_plot(path):
    if path.stat().st_size > 1500000:
        raise ValueError("image too large")
    with Image.open(path) as image:
        if image.format != "PNG" or min(image.size) < 250 or image.width * image.height > 8000000:
            raise ValueError("image size")
        rgba = image.convert("RGBA")
        canvas = Image.new("RGB", image.size, "white")
        canvas.paste(rgba, mask=rgba.getchannel("A"))
        if all(high - low < 40 for low, high in canvas.getextrema()):
            raise ValueError("image contrast")
        return hashlib.sha256(canvas.tobytes()).hexdigest(), canvas.size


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


def plot_feedback(path, table):
    # These checks compare *only* with the worker's visible table.
    with Image.open(path) as im:
        rgba = im.convert("RGBA")
        canvas = Image.new("RGB", im.size, "white")
        canvas.paste(rgba, mask=rgba.getchannel("A"))
        border = max(3, int(min(im.size) * .007))
        ink = np.min(np.asarray(canvas), axis=2) < 195
        if any(region.any() for region in
               (ink[:border], ink[-border:], ink[:, :border], ink[:, -border:])):
            return ("Ink at the image margin suggests clipping. Use a wider canvas, short title "
                    "and units. Check labels and leave blank space on every edge.")
    if bar_check(path, table) != "match":
        return ("Bar shapes could not be matched to your table in increasing group order. "
                "Use solid vertical bars on white with a shared zero baseline and clear spacing.")
    return None


def preflight(folder, cid, signature):
    config = json.loads((folder / "delivery.json").read_text())
    with TemporaryDirectory() as tmp:
        root = Path(tmp)
        collect(cid, root)
        files = ["analysis.R", "result.csv", "plot.png"]
        if [sha(root / f) for f in files] != signature:
            return None
        try:
            table = numeric_rows(root / "result.csv")
        except (ValueError, csv.Error, OverflowError):
            return dict(feedback="Write the exact headers group,n,value with unique numeric keys, "
                        "positive integer counts and finite values. Regenerate both outputs.")
        plot = digest_plot(root / "plot.png")
        check = root / "check"
        replay(config["image"], "input.csv", (folder / "visible.csv").read_bytes(),
               (root / "analysis.R").read_bytes(), check)
        if ((check / "exit.txt").read_text() != "0" or
                numeric_rows(check / "result.csv") != table or
                digest_plot(check / "plot.png") != plot):
            return None
        (folder / "inspected.png").write_bytes((root / "plot.png").read_bytes())
        # The analysis policy checks the rendered image against independently
        # recomputed values. Comparing pixels to a wrong table here can cause
        # a loop of cosmetic repairs before the calculation ever gets checked.
        if (folder / "analysis.json").is_file():
            (folder / "inspected.R.txt").write_bytes((root / "analysis.R").read_bytes())
            return dict(table=table)
        feedback = plot_feedback(root / "plot.png", table)
        return dict(feedback=feedback, preview=True) if feedback else dict(table=table)


if __name__ == "__main__":
    try:
        result = preflight(Path(sys.argv[1]), sys.argv[2], sys.argv[3:])
    except (OSError, UnicodeError, ValueError, TypeError, csv.Error, OverflowError):
        result = None
    if result is None:
        result = dict(feedback="Clean replay failed to reproduce a valid table and chart. "
                      "Run analysis.R from input.csv alone and check both outputs.")
    print(json.dumps(result))
