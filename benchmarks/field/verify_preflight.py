"""Offline regression for the handoff from clean replay to independent review."""
import json
from pathlib import Path
import shutil
from tempfile import TemporaryDirectory
from unittest.mock import patch

from PIL import Image, ImageDraw

from delivery_gate import preflight, sha


def check():
    with TemporaryDirectory() as directory:
        folder = Path(directory)
        (folder/"delivery.json").write_text(json.dumps({"image": "fixture"}))
        (folder/"visible.csv").write_text("group,x\n1,2\n2,4\n")
        files = ("analysis.R", "result.csv", "plot.png")
        (folder/"analysis.R").write_text("# Never executed\n")
        (folder/"result.csv").write_text("group,n,value\n1,1,2\n2,1,-4\n")
        im = Image.new("RGB", (400, 300), "white")
        draw = ImageDraw.Draw(im)
        draw.rectangle((60, 100, 140, 160), fill="navy")
        draw.rectangle((220, 160, 300, 280), fill="navy")
        im.save(folder/"plot.png")
        signature = [sha(folder/name) for name in files]

        def collect(cid, root):
            for name in files:
                shutil.copyfile(folder/name, root/name)

        def replay(image, name, data, code, check):
            check.mkdir()
            collect(None, check)
            (check/"exit.txt").write_text("0")

        with patch("delivery_gate.collect", collect), patch("delivery_gate.replay", replay):
            assert "feedback" in preflight(folder, "fake", signature)
            (folder/"analysis.json").write_text("{}")
            # The policy must see the conflicting number and actual image
            # together. Passing the replay alone does not approve delivery.
            result = preflight(folder, "fake", signature)
            assert result["table"] == [[1, 1, 2], [2, 1, -4]]
            assert sha(folder/"inspected.png") == signature[-1]
            assert sha(folder/"inspected.R.txt") == signature[0]
            assert preflight(folder, "fake", signature[::-1]) is None
            with patch("delivery_gate.numeric_rows", side_effect=[result["table"], []]):
                assert preflight(folder, "fake", signature) is None


if __name__ == "__main__":
    check()
