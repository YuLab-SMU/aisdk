"""Definitions and independent scoring for the grounded report comparisons."""
import numpy as np
import pandas as pd

SUITES = [
    dict(speed=(
        "For each group use periods 1 and 3 only. Compute the mean speed within each "
        "period by warning (1 or 2). Keep groups with at least 90 readings in each of "
        "the four cells. Report the total count across the cells and the absolute difference "
        "between the two warnings' changes in mean speed from period 1 to period 3.",
        "speed units"),
        school=(
        "For every School with at least 32 pupils compute the absolute gap in mean MathAch "
        "between pupils at or below its 25th SES percentile and those at or above its 75th "
        "SES percentile. Use type 7 quantiles within school. Within each group containing "
        "at least 10 eligible schools report the number of such schools and the unweighted "
        "median of their gaps.", "points"),
        grid=(
        "Within each latitude lat, for each longitude long with exact neighbors one degree "
        "on either side, predict the two components delta_lat and delta_long by averaging the "
        "two neighbors component by component. Use Euclidean distance from prediction to "
        "observed vector. Per group with at least 57 valid predictions report their count "
        "and their 90th percentile distance (R type 7) multiplied by 1000.", "millidegrees")),
    dict(wafer=(
        "Within each group and Site match current at voltages 0.8, 1.6 and 2.4. Discard "
        "incomplete triples. Measure absolute departure of the middle current from the "
        "average of the two endpoint currents. Per group with at least 7 valid sites "
        "report their count and the root mean square of those departures.", "current units"),
        pay=(
        "Keep positive wages with nonmissing education. Within each group separately trim "
        "by keeping wages between its 10th and 90th percentiles inclusive (R type 7), "
        "then compare education >= 13 against education < 13. If each side still has at "
        "least 60 records, report the combined retained count and the absolute difference "
        "in median wages between the two sides.", "wage units"),
        ozone=(
        "Within each monthly group form pairs of consecutive calendar days (Day difference "
        "exactly 1) with both Ozone readings present. Do not bridge gaps. For groups with "
        "at least 8 such pairs, report the pair count and the root mean squared difference "
        "in Ozone between consecutive days, weighting each pair equally.", "ppb")),
    dict(solar=(
        "Compute the absolute gap in mean activity between months 1-6 and months 7-12 "
        "in each year with all 12 months. In each group with 18 or more complete years, "
        "report their count and the 90th percentile (R type 7) of their annual gaps.",
        "sunspot units"),
        runs=(
        "Pair each Run from 1 to 10 with Run + 10 within the same group. Drop incomplete "
        "pairs. In each group with at least 7 pairs, report their number and the root mean "
        "square of the paired differences in Speed.", "speed units"),
        geyser=(
        "In each group, trim eruptions to the inclusive 10th to 90th percentiles (type 7) "
        "of that group, retaining ties. For groups with at least 10 retained events, report "
        "their number and the root mean squared deviation of retained eruptions from "
        "their retained median.", "minutes")),
    dict(gas=(
        "Use only years containing all four quarters. For each such year take the geometric "
        "mean of consumption in quarters 1 and 4 divided by the geometric mean in quarters "
        "2 and 3. Subtract one from this ratio and multiply by 100. In groups with at least "
        "3 complete years report their count and the median of those annual percentages.",
        "percentage points"))
]

TASKS = {name: spec for suite in SUITES for name, spec in suite.items()}


def compute(name, x):
    if name == "speed":
        cells = x.loc[x.period.isin([1, 3])].groupby(["group", "period", "warning"]).speed
        counts = cells.size().unstack([1, 2], fill_value=0)
        a = cells.mean().unstack([1, 2])
        v = abs((a[3, 1] - a[1, 1]) - (a[3, 2] - a[1, 2]))
        return pd.DataFrame(dict(size=counts.sum(axis=1), mean=v))[counts.min(axis=1) >= 90]
    if name == "school":
        by = x.groupby(["group", "School"])
        stats = by.SES
        low = x.SES <= stats.transform("quantile", .25)
        high = x.SES >= stats.transform("quantile", .75)
        means = lambda ok: x.MathAch.where(ok).groupby([x.group, x.School]).mean()
        gaps = abs(means(low) - means(high))[by.size() >= 32]
        out = gaps.groupby(level=0).agg(["size", "median"])
        return out[out["size"] >= 10].rename(columns={"median": "mean"})
    if name == "grid":
        s = x.sort_values(["lat", "long"])
        v = s.groupby("lat")
        ok = v.long.diff().sub(1).abs().lt(1e-7) & v.long.diff(-1).add(1).abs().lt(1e-7)
        def error(col):
            return s[col] - (v[col].shift(1) + v[col].shift(-1)) / 2
        errors = np.hypot(error("delta_lat"), error("delta_long"))[ok].groupby(s.group)
        out = pd.DataFrame(dict(size=errors.size(), mean=errors.quantile(.9) * 1000))
        return out[out["size"] >= 57]
    if name == "wafer":
        z = x.pivot(index=["group", "Site"], columns="voltage", values="current")[[.8,1.6,2.4]].dropna()
        sq = (z[1.6] - (z[.8] + z[2.4]) / 2)**2
        out = sq.groupby(level=0).agg(["size", "mean"])
        out["mean"] = np.sqrt(out["mean"])
        return out[out["size"] >= 7]
    if name == "pay":
        x = x.loc[x.wages.gt(0) & x.education.notna()]
        w = x.groupby("group").wages
        y = x[x.wages.between(w.transform("quantile", .1), w.transform("quantile", .9))]
        rates = y.groupby(["group", y.education.ge(13)]).wages
        n = rates.size().unstack(fill_value=0)
        q = rates.median().unstack()
        return pd.DataFrame(dict(size=n.sum(axis=1), mean=abs(q[True]-q[False])))[n.min(axis=1) >= 60]
    if name == "ozone":
        left = x.dropna(subset=["Ozone"])
        z = left.merge(left.assign(Day=left.Day+1), on=["group","Day"])
        out = (z.Ozone_x - z.Ozone_y).pow(2).groupby(z.group).agg(["size","mean"])
        out["mean"] = np.sqrt(out["mean"])
        return out[out["size"] >= 8]
    if name == "solar":
        z = x.pivot(index=["group","year"], columns="month", values="activity").dropna()
        v = abs(z.loc[:,1:6].mean(axis=1) - z.loc[:,7:12].mean(axis=1)).groupby(level=0)
        out = pd.DataFrame(dict(size=v.size(), mean=v.quantile(.9)))
        return out[out["size"] >= 18]
    if name == "runs":
        y = x[x.Run <= 10].merge(x.assign(Run=x.Run-10), on=["group","Run"])
        v = (y.Speed_x - y.Speed_y).pow(2).groupby(y.group)
        out = pd.DataFrame(dict(size=v.size(), mean=np.sqrt(v.mean())))
        return out[out["size"] >= 7]
    if name == "geyser":
        g = x.groupby("group").eruptions
        y = x[x.eruptions.between(g.transform("quantile",.1), g.transform("quantile",.9))]
        v = (y.eruptions - y.groupby("group").eruptions.transform("median")).pow(2).groupby(y.group)
        out = pd.DataFrame(dict(size=v.size(), mean=np.sqrt(v.mean())))
        return out[out["size"] >= 10]
    if name == "gas":
        y = x.pivot(index=["group","year"], columns="quarter", values="consumption").dropna()
        annual = (np.sqrt(y[1]*y[4]/(y[2]*y[3])) - 1)*100
        out = annual.groupby(level=0).agg(["size","median"]).rename(columns={"median":"mean"})
        return out[out["size"] >= 3]
    raise ValueError(name)


def assertions(ref, path):
    unit = TASKS[path.stem][1]
    a, b = sorted(ref, key=lambda r: (-r[2],r[0]))[:2]
    s = min(ref, key=lambda r: (r[1],r[0]))
    observed = pd.read_csv(path).group.nunique()
    return dict(peak=f"Group {a[0]} leads at {a[2]:.2f} {unit} (n={a[1]}).",
                gap=f"Group {b[0]} trails by {a[2]-b[2]:.2f} {unit}.",
                scope=f"{len(ref)} of {observed} observed groups qualify.",
                limit=f"Support is thinnest in group {s[0]} (n={s[1]}).")
