"""Regression checks on full reference tables. Never part of model scores."""
from pathlib import Path
import sys
import tempfile
import pandas as pd
from score import reference, compare_csv, controls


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
        hitters = reference(root, "batting", "batting", hold)
        assert compare(hitters, hitters) == "match"
        assert compare(hitters.rename(columns={"H": "AB", "AB": "H"}), hitters) != "match"
        assert compare(hitters.iloc[:1], hitters) != "match"


if __name__ == "__main__":
    with tempfile.TemporaryDirectory() as directory:
        exercise(Path(sys.argv[1]), Path(directory) / "table.csv")
    print("Grader regression checks passed.")
