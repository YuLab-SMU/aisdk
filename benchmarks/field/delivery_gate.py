"""Public, task-independent preflight. No access to reference answers or replacement data."""
import csv
import hashlib
import json
import math
from pathlib import Path
import sys
from tempfile import TemporaryDirectory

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


def preflight(folder, cid, signature):
    config = json.loads((folder / "delivery.json").read_text())
    with TemporaryDirectory() as tmp:
        root = Path(tmp)
        collect(cid, root)
        files = ["analysis.R", "result.csv", "plot.png"]
        if [sha(root / f) for f in files] != signature:
            return None
        table = numeric_rows(root / "result.csv")
        plot = digest_plot(root / "plot.png")
        check = root / "check"
        replay(config["image"], "input.csv", (folder / "visible.csv").read_bytes(),
               (root / "analysis.R").read_bytes(), check)
        if ((check / "exit.txt").read_text() != "0" or
                numeric_rows(check / "result.csv") != table or
                digest_plot(check / "plot.png") != plot):
            return None
        (folder / "inspected.png").write_bytes((root / "plot.png").read_bytes())
        return table


if __name__ == "__main__":
    try:
        result = preflight(Path(sys.argv[1]), sys.argv[2], sys.argv[3:])
    except (OSError, UnicodeError, ValueError, TypeError, csv.Error, OverflowError):
        result = None
    print(json.dumps(result))
