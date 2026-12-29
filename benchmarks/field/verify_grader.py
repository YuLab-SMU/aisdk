"""Regression checks on full reference tables. Never part of model scores."""
from pathlib import Path
import sys
import tempfile
import pandas as pd
from matplotlib.figure import Figure
from score import reference, compare_csv, controls, inspect_png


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
    with tempfile.TemporaryDirectory() as directory:
        exercise(Path(sys.argv[1]), Path(directory) / "table.csv")
    print("Grader regression checks passed.")
