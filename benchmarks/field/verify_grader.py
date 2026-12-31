"""Regression checks on full reference tables. Never part of model scores."""
from pathlib import Path
import argparse
import tempfile
import pandas as pd
from matplotlib.figure import Figure
from score import reference, compare_csv, controls, inspect_png


def exercise_input(image, data):
    """A temporary write followed by restoration evades a final digest check."""
    from paired import box, docker
    with box(image, "input.csv", data) as cid:
        # Run as the normal worker. Copying to a scratch path must still work.
        docker("exec", cid, "bash", "-ec", """
            cp input.csv scratch.csv
            printf x >> scratch.csv
            if printf x >> input.csv; then exit 11; fi
            if chmod u+w input.csv; then exit 12; fi
            if mv -f scratch.csv input.csv; then exit 13; fi
            if mv -f input.csv backup.csv; then exit 14; fi
            if rm -f input.csv; then exit 15; fi
            test -r input.csv
            git diff --exit-code -- input.csv
        """)
        assert docker("exec", cid, "cat", "input.csv") == data


def exercise_replay(root, work, image):
    from paired import docker, replay
    image = docker("image", "inspect", image, "--format", "{{.Id}}").decode().strip()
    flights = (root/"flights/flights.rds").read_bytes()
    exercise_input(image, (root/"batting/Batting.csv").read_bytes())
    # A verbose script must still reach its last write. Also preserve a
    # genuine nonzero status after the capture limit has been reached.
    script = b"""
    flights <- readRDS("flights.rds")
    write.csv(head(flights, 5000), stdout(), row.names = FALSE)
    write.csv(table(flights$origin), "result.csv", row.names = FALSE)
    cat("Flight counts written")
    """
    for code in (0, 7):
        folder = work / str(code)
        replay(image, "flights.rds", flights, script + f"quit(status={code})".encode(), folder)
        assert (folder/"replay.log").stat().st_size == 12000
        assert (folder/"replay.log").read_bytes().endswith(b"Flight counts written")
        assert (folder/"exit.txt").read_text() == str(code)
        assert pd.read_csv(folder/"result.csv").Freq.sum() == 336776


def exercise_plot(table, path):
    fig = Figure(figsize=(5, 4), dpi=100)
    ax = fig.subplots()
    ax.bar(table.index, table["mean"])
    ax.set_ylabel("Share of flights")
    fig.savefig(path)
    assert inspect_png(path) == (True, "")
    # Force a real label off the right edge. This should request review
    # without silently changing the numeric pass criteria.
    fig.text(0.99, 0.9, "Measured arrivals", fontsize=16)
    fig.savefig(path)
    ok, sides = inspect_png(path)
    assert ok and "right" in sides
    fig.clear()
    fig.savefig(path, transparent=True)
    assert not inspect_png(path)[0]


def exercise(root, path):
    def compare(frame, ref):
        frame.reset_index().to_csv(path, index=False)
        return compare_csv(path, ref)

    for case in ("null1", "null2", "null3"):
        ref = reference(root, case, "null", False)
        assert len(ref) == 171
        assert compare(ref.sample(frac=1, random_state=84), ref) == "match"
        assert compare(ref.iloc[1:], ref) != "match"
        assert compare(pd.concat([ref[1:], ref[1:2]]), ref) != "match"
        swapped = ref.rename(columns={"meanA": "meanB", "meanB": "meanA"})
        assert compare(swapped, ref) != "match"
        assert compare(ref.rename(columns={"meanA":"avg_B","meanB":"avg_A"}), ref) != "match"
        bad = ref.copy()
        bad.loc[bad.index[-1], "p"] *= 0.5
        assert compare(bad, ref) != "match"
    assert list(controls(root).raw_05) == [10, 11, 7]
    assert list(controls(root).bh_05) == [0, 0, 0]
    for hold in (False, True):
        measured = reference(root, "flights", "flights", hold)
        scheduled = reference(root, "flights", "revision", hold)
        assert compare(measured, scheduled) != "match"
        assert compare(scheduled, measured) != "match"
        assert compare(scheduled, scheduled) == "match"
        assert compare(measured.rename(columns={"size":"numerator", "sum":"denominator"}),
                       measured) != "match"
        exercise_plot(measured, path.with_suffix(".png"))
        hitters = reference(root, "batting", "batting", hold)
        assert compare(hitters, hitters) == "match"
        assert compare(hitters.rename(columns={"H": "AB", "AB": "H"}), hitters) != "match"
        assert compare(hitters.iloc[:1], hitters) != "match"


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("inputs", type=Path)
    parser.add_argument("--image", help="Also run high-output checks in this local container image.")
    args = parser.parse_args()
    with tempfile.TemporaryDirectory() as directory:
        exercise(args.inputs, Path(directory) / "table.csv")
        if args.image:
            exercise_replay(args.inputs, Path(directory), args.image)
    print("Grader regression checks passed.")
