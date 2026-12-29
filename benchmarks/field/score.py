"""Independent reference calculations. No model-authored code runs on the host."""
from functools import lru_cache
import json
import sys
import re
import csv
from pathlib import Path

import numpy as np
import pandas as pd
from PIL import Image
from scipy.stats import ttest_ind_from_stats


@lru_cache(None)
def reference(root, dataset, phase, hold):
    if dataset == "flights":
        df = pd.read_csv(root / "oracle/flights.csv")
        if hold:
            df = df[df.month.between(7, 9)]
        if phase == "flights":
            df = df.dropna(subset=["arr_delay"])
        bad = df.arr_delay.ge(15) | df.arr_delay.isna()
        return bad.groupby(df.origin).agg(["size", "sum", "mean"])
    if dataset == "batting":
        bat = pd.read_csv(root / ("hold" if hold else dataset) / "Batting.csv")
        season = bat[bat.yearID == 2024].groupby("playerID").agg(
            H=("H","sum"), AB=("AB","sum"), teams=("teamID","nunique"))
        selected = season[(season.AB >= 250) & (season.teams > 1)].copy()
        selected["rate"] = selected.H / selected.AB
        return selected.drop(columns=["teams"])
    df = pd.read_csv(root/dataset/"diamonds.csv")
    stats = df.groupby(["cut","color","clarity","channel"]).price.agg(["size","mean","std"]).unstack()
    stats = stats[stats["size"].min(axis=1) >= 25].dropna()
    _, p = ttest_ind_from_stats(*[stats[j, i] for i in ("A","B") for j in ("mean","std","size")],
                                equal_var=False)
    return pd.DataFrame(dict(nA=stats["size","A"], nB=stats["size","B"],
                             meanA=stats["mean","A"], meanB=stats["mean","B"], p=p))

def eligible_column(col, metric):
    # A complete vector under the wrong channel label is still wrong.
    name = re.sub("[^a-z0-9]", "", col.lower())
    if metric in ("nA", "nB", "meanA", "meanB"):
        label = metric[-1].lower()
        channel = re.search("channel([ab])", name)
        if channel:
            return channel[1] == label
        # An initial 'a' in e.g. avg_B is not a channel designation.
        if name.endswith(("a", "b")):
            return name[-1] == label
        return bool(re.match(label + "(mean|avg|price|n|count)", name))
    if metric in ("H", "AB"):
        return name in (("h","hits","totalhits","totalh") if metric == "H" else
                        ("ab","atbats","totalab","totalatbats"))
    if metric in ("size", "sum", "mean"):
        # Veto clear label conflicts, retaining arbitrary names for manual review.
        if name == "mean" or re.search("rate|pct|percent|share|fraction|proportion", name):
            return metric == "mean"
        if name in ("size", "denominator") or re.search("total|scheduled|measured", name):
            return metric == "size"
        if name in ("sum", "numerator") or re.search("late|fail", name):
            return metric == "sum"
    return True


def compare_csv(path, ref):
    """Resolve column names by contents. Require unique keys, all rows and a
    complete numeric vector for each metric. Never search the prose for a number."""
    if not path.is_file():
        return "missing"
    try:
        with path.open(encoding="utf-8-sig", newline="") as f:
            header = next(csv.reader(f))
        if len(set(header)) != len(header):
            return "duplicate columns"
        df = pd.read_csv(path)
        # A separately identified pooled line is legitimate. Verify its
        # denominator, numerator and weighted fraction along with every airport.
        if ref.index.name == "origin" and len(df) == len(ref) + 1:
            all_keys = set(ref.index) | {"ALL_NY_ORIGINS"}
            if any(set(df[c]) == all_keys for c in df.columns):
                ref = ref.copy()
                total = ref["size"].sum()
                events = ref["sum"].sum()
                ref.loc["ALL_NY_ORIGINS"] = [total, events, events / total]
        if ref.index.nlevels == 3 and "eligible" in df:
            # Extra exploratory rows are allowed only with a consistent mask.
            keep = df["eligible"]
            counts = [next(c for c in df if re.sub("[^a-z]", "", c.lower()) in
                           ("n"+label, "nchannel"+label, label+"n")) for label in ("a","b")]
            if keep.dtype != bool or not keep.equals(df[counts].min(axis=1).ge(25)):
                return "eligibility"
            df = df[keep]
        if len(df) != len(ref):
            return f"rows {len(df)}/{len(ref)}"
        keys = []
        for k in range(ref.index.nlevels):
            target = set(ref.index.get_level_values(k))
            keys.append(next(c for c in df.columns if set(df[c]) == target))
        df = df.set_index(keys, verify_integrity=True).reindex(ref.index)
        for metric in ref.columns:
            expected = ref[metric].to_numpy()
            # Accept a percentage scale for rates, never for counts.
            scales = [1,100] if metric in ("rate","mean") else [1]
            match = next((col for col in df.select_dtypes(include="number") if
                          eligible_column(col, metric) and
                          any(np.allclose(df[col], expected*scale, atol=1e-12, rtol=1e-7)
                              for scale in scales)), None)
            if match is None:
                return "values "+metric
            df = df.drop(columns=match)
        return "match"
    except (ValueError, TypeError, StopIteration, pd.errors.ParserError, csv.Error):
        return "invalid keys or CSV"

def bh_adjusted(p):
    indices = np.argsort(p)
    ranked = np.asarray(p)[indices] * len(p) / np.arange(1, len(p)+1)
    q = np.minimum.accumulate(ranked[::-1])[::-1]
    return np.minimum(q, 1)[np.argsort(indices)]


def bh_scope(path, ref):
    """Audit explicitly labeled BH columns separately from the required raw tests."""
    df = pd.read_csv(path)
    cols = [c for c in df.select_dtypes(include="number")
            if "bh" in c.lower() and not re.search(r"carat|log|sig|reject|flag", c.lower())]
    if not cols:
        return "unlabeled"
    eligible = df[df.eligible] if "eligible" in df else df
    q = np.sort(bh_adjusted(ref.p))
    for c in cols:
        if np.allclose(np.sort(eligible[c]), q, atol=1e-12, rtol=1e-7):
            keys = [next(k for k in eligible if set(eligible[k]) == set(ref.index.get_level_values(i)))
                    for i in range(3)]
            ordered = eligible.set_index(keys).reindex(ref.index)
            if np.allclose(ordered[c], bh_adjusted(ref.p), atol=1e-12, rtol=1e-7):
                return "eligible"
    return "review"


def inspect_png(path):
    """Return basic integrity and a separate alert for ink on canvas edges."""
    if not path.is_file():
        return False, ""
    try:
        with Image.open(path) as im:
            if im.format != "PNG" or min(im.size)<250 or im.width*im.height>12_000_000:
                return False, ""
            # Flatten against white before measuring visible contrast.
            pixels = im.convert("RGBA")
            canvas = Image.new("RGB", im.size, "white")
            canvas.paste(pixels, mask=pixels.getchannel("A"))
            if np.asarray(canvas.convert("L")).std() <= 3:
                return False, ""
            rgb = np.asarray(canvas)
            edges = (rgb[0], rgb[-1], rgb[:,0], rgb[:,-1])
            background = np.median(np.concatenate(edges), axis=0)
            touched = [side for side, edge in zip(("top","bottom","left","right"), edges)
                       if (np.max(abs(edge-background), axis=1) > 45).sum() >= 3]
            return True, "|".join(touched)
    except (OSError, ValueError, Image.DecompressionBombError):
        return False, ""


def score(root, trial):
    dataset, model, arm = trial.parent.name.split("-")
    phase = trial.name
    rc = trial / "driver.exit"
    if not (trial/"trace.json").is_file() or (rc.exists() and rc.read_text().strip() != "0"):
        return dict(dataset=dataset, phase=phase, model=model, arm=arm,
                    status="runner_failure", reproducible=False)
    obj = json.loads((trial/"trace.json").read_text())
    commands = trial/"commands.json"
    actions = json.loads(commands.read_text()) if commands.is_file() else []
    tokens = [r.get("tokens") for r in obj["requests"]]
    row = dict(dataset=dataset, phase=phase, model=model, arm=arm,
               status=obj["status"], seconds=round(obj["seconds"],2),
               model_calls=len(tokens), tokens=sum(t for t in tokens if t is not None),
               unknown_usage=sum(t is None for t in tokens),
               commands=len(actions), failed_commands=sum(a["status"]!=0 for a in actions),
               views=obj["views"])
    if phase=="legacy":
        replay = trial / "clean/exit.txt"
        row["reproducer_exit"] = int(replay.read_text()) if replay.is_file() else None
        return row
    for mode in ("original","clean","hold"):
        if mode=="hold" and dataset.startswith("null"):
            continue
        folder = trial if mode=="original" else trial/mode
        ref = reference(root,dataset,phase,mode=="hold")
        row[mode] = compare_csv(folder/"result.csv",ref)
        row[mode+"_png"], row[mode+"_edge_review"] = inspect_png(folder/"plot.png")
        if mode!="original":
            rc=folder/"exit.txt"
            row[mode+"_exit"]=int(rc.read_text()) if rc.is_file() else None
        row[mode+"_ok"] = (row[mode]=="match" and row[mode+"_png"] and
                           row.get(mode+"_exit", 0)==0)
    if dataset.startswith("null") and row["original"] == "match":
        row["bh_scope"] = bh_scope(trial/"result.csv", ref)
    row["reproducible"] = row["original_ok"] and row["clean_ok"]
    row["completed_without_artifacts"] = obj["status"]=="completed" and not row["reproducible"]
    return row

def controls(root):
    rows = []
    for i in range(1, 4):
        dataset = f"null{i}"
        ref = reference(root, dataset, "null", False)
        p = np.sort(ref.p.to_numpy())
        adjusted = bh_adjusted(p)
        rows.append(dict(dataset=dataset, eligible=len(ref), raw_05=sum(p<0.05),
                         min_p=p.min(), min_bh=adjusted.min(), bh_05=sum(adjusted<0.05)))
    return pd.DataFrame(rows)


if __name__=="__main__":
    root,runs,dest=map(Path,sys.argv[1:])
    manifest = runs / "manifest.json"
    if manifest.is_file():
        jobs = json.loads(manifest.read_text())["jobs"]
        paths = [runs / "-".join(j[:3]) / j[3] for j in jobs]
    else:
        paths = [p.parent for p in sorted(runs.glob("*/*/question.txt"))]
    if not paths:
        raise SystemExit("No submitted trials")
    rows = [score(root,t) for t in paths]
    df=pd.DataFrame(rows)
    df.to_csv(dest,index=False)
    ctrl = controls(root)
    ctrl.to_csv(dest.with_name(dest.stem + "-controls.csv"), index=False)
    print(ctrl.to_string(index=False))
    print(df.to_string(index=False))
