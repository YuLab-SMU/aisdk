"""Independent reference for the WorkBuddy field study. Runs on the host only."""
from collections import defaultdict
from itertools import combinations
from math import hypot, log, sqrt
from statistics import mean, median

# Each task uses a different, previously unused data source. No expected
# results, chart labels, program or prose templates are in the prompt.
TASKS = {
    "pay": ("pay units", "Compare pay differences across ranks (group). Within each field of a rank take the absolute difference between median pay for categories 1 and 2, provided at least three records of each category are present. Report n eligible fields and the weighted mean of the differences, weighting each field by its smaller category count. Require one eligible field."),
    "jobs": ("rating units", "Compare leave-one-out prediction of rating by occupation class (group). Within each class hold out each row once. On all remaining rows fit ordinary least squares with intercept, training and natural log of earnings as predictors. Calculate the absolute error for the held rating. Report n predictions and the 80th percentile of the errors by R type 7 interpolation. Require ten predictions."),
    "paired": ("percent", "Compare relative reporting discrepancy across groups. Keep positive complete pairs of measured and reported values. Form 200 times the absolute difference divided by the pair sum. Cap each discrepancy at its group 90th percentile using R type 7, without deleting rows. Report n complete pairs and the root mean square of capped discrepancies with denominator n. Require twenty complete pairs."),
    "routes": ("rate units", "Compare length and volume weighted rate variation by road class (group). Use the product of length_km and volume as weight. Compute the weighted mean rate, then report n roads and the square root of the weighted average squared deviation from that mean. Normalize by the sum of weights at both steps. Require four roads per class."),
    "layers": ("calcium units", "Compare calcium contrasts by contour (group). In each block compare shallow depth codes 1 and 2 combined against deep codes 3 and 4 combined. Require all four depths in that block. Compute the density weighted mean calcium within each half separately, then take the absolute difference. Report n complete blocks and the equally weighted mean of these differences. Require two complete blocks."),
    "kilns": ("log units", "Compare mineral dispersion across pottery sites (group). For each piece calculate the natural log of iron divided by the geometric mean of magnesium and sodium. Use all unordered pairs of different pieces within the site. Report n pairs and the median absolute difference between their log values. Keep sites with at least three pieces."),
    "boards": ("links per 1000 asset units", "Compare link intensity by nation (group). Within each nation pool links and assets in each industry having at least three firms. The industry rate is 1000 times total links divided by total assets, including firms with no links. Report n firms in retained industries and the equally weighted mean of industry rates. Require two eligible industries."),
    "partners": ("score units", "Compare matched score differences by category (group). For each row on side 1 find all side 2 rows at minimum absolute conformity distance in its category. Allow reuse, include ties, and take the mean of those side 2 scores. Use the absolute difference from the side 1 score. Report n matched side 1 rows and the median of these differences. Require three matches."),
    "trees": ("size units", "Compare departures from linear size growth by plot (group). Sort each tree by day. Between its first and last observations draw the straight line in day and size. For all interior days compute absolute deviations from this line. Keep trees with at least five interior days. Report n trees kept and the mean of their maximum absolute deviations. Require five trees kept."),
    "shocks": ("log units", "Compare signal contrasts by magnitude band (group). For each event split observations strictly below and strictly above that event's median distance, ignoring values on the median. Require at least two observations on each side. Take the absolute difference of the two side means of natural log signal. Report n qualifying events and the median difference. Require at least two qualifying events."),
    "paths": ("response units per cycle", "Compare slopes by path band (group). Within a path order by cycle. Compute slope of response against cycle between adjacent observed points when elapsed cycles are positive and at most 0.015. Take the median of absolute slopes for each path with at least four such intervals. Report n retained paths and the 75th percentile of their medians with R type 7. Require three paths."),
    "sides": ("intensity units", "Compare side imbalance by subject (group). Match side 1 and side 2 observations at the same day within subject. Compute absolute intensity difference for each matched day. Sort these differences by day. Integrate by the trapezoid rule in actual days, bridging gaps between matched days only. Report n matched days and area divided by elapsed time between first and last matches. Require three matched days."),
    "cuts": ("percent", "Compare relative output changes across varieties (group). Within a block use period 1 as baseline. Require this baseline and at least two other observed periods. Compute 100 times absolute output change relative to baseline for each other observed period. Use the median change per block. Report n eligible blocks and their equally weighted mean change. Require three blocks."),
    "grain": ("output units", "Compare stability across sites (group). Match each variety across both seasons at its site, omitting incomplete pairs. For each matched variety subtract 1931 output from 1932 output. Center these signed changes by their median at that site. Report n matched varieties and the mean absolute centered change. Require five matched varieties."),
    "fuel": ("emission units", "Compare emission deviations across settings (group). Collapse repeated ratio values to their mean emission. For every interior distinct ratio predict that mean by linear interpolation in ratio between its immediately smaller and larger distinct ratios. Report n predictions and the root mean square of prediction errors with denominator n. Require six predictions."),
    "voices": ("height units", "Compare height dispersion across voice parts (group). Compute the lower and upper quartiles of height by R type 7. Keep heights in the closed quartile interval, retaining ties and duplicate rows. Report n retained singers and the average absolute height difference across all unordered pairs of distinct retained singers, including pairs with equal height. Require at least six retained singers."),
    "glass": ("index units", "Compare prediction errors for the glass index by type (group). For each piece find all other pieces of the same type tied for the smallest raw squared distance in sodium, silicon and iron. Use distance tolerance 1e-10. Predict the index by the median of their indices. Report n predictions and the mean of their absolute errors. Require eight pieces per type."),
    "races": ("minutes per distance unit", "Compare pace sensitivity by climb band (group). Full pooled pace equals total minutes divided by total distance. Delete each race once and recompute pooled pace. Report n races and the maximum absolute change from the full pace. Require four or more races per band."),
    "transects": ("percent", "Compare middle reading deviations by surface band (group). Predict middle by linear interpolation of shallow and deep values at depths 0 and 80 evaluated at 30. Use 100 times the absolute error divided by the actual middle reading. Within band sort errors, remove the largest floor(n_raw/10) errors by position including any needed portion of a tie. Report n retained rows and the arithmetic mean of retained errors. Require twenty retained rows."),
    "absence": ("days", "Compare absence contrasts across age bands (group). Within each stream require two or more observations per category for both categories 1 and 2. Use all cross-category pairs in that stream. Take the median of absolute differences in days per stream, including zeros. Report n qualifying streams and the equally weighted mean of their medians. Require at least one qualifying stream."),
    "motors": ("time units", "Compare cross-status time dispersion by temperature (group). Use all pairs with one active=1 record and one active=0 record in that group. Calculate absolute time difference for each such pair. Report n pairs and the 60th percentile of those differences using R type 7. Require two or more records of each status."),
    "patches": ("coordinate units", "Compare second nearest distances across ages (group). Within an age calculate raw Euclidean distance in x and y from each point to every other point. Exclude only the point itself and count equal distances separately. Use the second smallest distance per point. Report n points and the median of those distances. Require 40 points."),
    "construction": ("cost units per capacity unit", "Compare delay weighted costs across date bands (group). Calculate cost divided by capacity per project. Center these ratios at their unweighted median within band. Report n projects and the delay weighted mean of absolute deviations from that center, normalized by total delay. Require three or more projects."),
    "schoolscores": ("score points", "Compare discrepancies between math and verbal scores across regions (group). Give each row weight population times participation. For each row first take math minus verbal. Subtract the regional weighted mean of this signed difference from each signed difference. Report n rows and the weighted average of the absolute centered differences, normalizing weights by their sum. Require four rows."),
    "cities": ("rating units", "Compare residual rating errors by region (group). Within each region estimate slope as the median of the pairwise slopes of rating against mobility over all unordered pairs with distinct mobility. Estimate intercept as the median of rating minus slope times mobility over all cities. Report n cities and the root mean square of the residuals of this line, dividing by n. Require five cities."),
    "blocks": ("percentage points", "Compare pooled hit rate differences across blocks (group). In each block select observations at or below the lower quartile of level and at or above the upper quartile, with R type 7 quartiles. Require unequal quartiles and five or more records per tail. Pool hits and count separately in each tail, then take 100 times total hits divided by total count. Report n records in both tails combined and the absolute difference between the two rates."),
    "minerals": ("log units", "Compare composition differences across bands (group). For each sample compute natural logs of a, f and m. Subtract their within-sample mean log from each of the three logs. Calculate Euclidean distances in these centered coordinates between all unordered pairs of samples within each band. Report n pairs and the arithmetic mean distance. Require three or more samples."),
}


def quantile(values, p):
    a = sorted(values)
    pos = (len(a)-1)*p
    lo = int(pos)
    return a[lo]+(a[min(lo+1, len(a)-1)]-a[lo])*(pos-lo)


def weighted(x, w):
    assert len(x) == len(w) and all(v > 0 for v in w)
    return sum(a*b for a, b in zip(x, w))/sum(w)


def parts(rows, name):
    by = defaultdict(list)
    for r in rows:
        by[r[name]].append(r)
    return by.values()


def leave_one_error(data, i):
    # Solve the centered two-predictor normal equations independently
    # of the model's R fit. No runtime reference code is reused here.
    (x0, y0, z0) = data[i]
    others = data[:i] + data[i+1:]
    a, b, c = map(mean, zip(*others))
    centered = [(x-a, y-b, z-c) for x, y, z in others]
    xx, xy, xz, yy, yz = map(sum, zip(*[(x*x, x*y, x*z, y*y, y*z) for x, y, z in centered]))
    det = xx*yy-xy**2
    return abs(z0-c-((xz*yy-xy*yz)*(x0-a)+(xx*yz-xy*xz)*(y0-b))/det)


def measure(name, r):
    n = len(r)
    if name == "pay":
        differences, weights = [], []
        for f in parts(r, "field"):
            sides = [[a["pay"] for a in f if a["category"] == k] for k in (1, 2)]
            w = min(map(len, sides))
            if w >= 3:
                weights.append(w)
                differences.append(abs(median(sides[0])-median(sides[1])))
        if weights:
            return len(weights), weighted(differences, weights)
    elif name == "jobs" and n >= 10:
        points = [(a["training"], log(a["earnings"]), a["rating"]) for a in r]
        return n, quantile([leave_one_error(points, i) for i in range(n)], .8)
    elif name == "paired":
        v = [200*abs(a-b)/(a+b) for a, b in ((p["measured"], p["reported"]) for p in r)
             if a and b and min(a, b) > 0]
        if len(v) >= 20:
            cap = quantile(v, .9)
            return len(v), sqrt(mean(min(t, cap)**2 for t in v))
    elif name == "routes" and n >= 4:
        v = [a["rate"] for a in r]
        w = [a["length_km"]*a["volume"] for a in r]
        center = weighted(v, w)
        return n, sqrt(weighted([(y-center)**2 for y in v], w))
    elif name == "layers":
        v = []
        for block in parts(r, "block"):
            if {p["depth"] for p in block} == {1, 2, 3, 4}:
                half = [[p for p in block if p["depth"] in levels] for levels in ((1, 2), (3, 4))]
                a, b = [weighted([p["calcium"] for p in h], [p["density"] for p in h]) for h in half]
                v.append(abs(a-b))
        if len(v) >= 2:
            return len(v), mean(v)
    elif name == "kilns" and n >= 3:
        v = [log(a["iron"])-.5*(log(a["magnesium"])+log(a["sodium"])) for a in r]
        return n*(n-1)//2, median(abs(a-b) for a, b in combinations(v, 2))
    elif name == "boards":
        cells = [g for g in parts(r, "industry") if len(g) >= 3]
        if len(cells) >= 2:
            return sum(map(len, cells)), mean(1000*sum(a["links"] for a in g)/sum(a["assets"] for a in g)
                                             for g in cells)
    elif name == "partners":
        v = []
        for p in (a for a in r if a["side"] == 1):
            by = defaultdict(list)
            for a in r:
                if a["side"] == 2:
                    by[abs(p["conformity"]-a["conformity"])].append(a["score"])
            if by:
                v.append(abs(p["score"]-mean(by[min(by)])))
        if len(v) >= 3:
            return len(v), median(v)
    elif name == "trees":
        v = []
        for tree in parts(r, "tree"):
            if len(tree) >= 7:
                pts = sorted((a["day"], a["size"]) for a in tree)
                x0, y0 = pts[0]
                x1, y1 = pts[-1]
                v.append(max(abs(y-y0-(x-x0)*(y1-y0)/(x1-x0)) for x, y in pts[1:-1]))
        if len(v) >= 5:
            return len(v), mean(v)
    elif name == "shocks":
        v = []
        for e in parts(r, "event"):
            cut = median(a["distance"] for a in e)
            near = [log(a["signal"]) for a in e if a["distance"] < cut]
            far = [log(a["signal"]) for a in e if a["distance"] > cut]
            if min(len(near), len(far)) >= 2:
                v.append(abs(mean(near)-mean(far)))
        if len(v) >= 2:
            return len(v), median(v)
    elif name == "paths":
        v = []
        for path in parts(r, "path"):
            pts = sorted((a["cycle"], a["response"]) for a in path)
            slopes = [abs((d-b)/(c-a)) for (a,b),(c,d) in zip(pts,pts[1:]) if 0 < c-a <= .015]
            if len(slopes) >= 4:
                v.append(median(slopes))
        if len(v) >= 3:
            return len(v), quantile(v, .75)
    elif name == "sides":
        x, y = [{a["day"]: a["intensity"] for a in r if a["side"] == i} for i in (1, 2)]
        t = sorted(x.keys() & y.keys())
        if len(t) >= 3:
            d = [abs(x[k]-y[k]) for k in t]
            area = sum((d[i]+d[i-1])*(t[i]-t[i-1])/2 for i in range(1, len(t)))
            return len(t), area/(t[-1]-t[0])
    elif name == "cuts":
        v = []
        for g in parts(r, "block"):
            by = {a["period"]: a["output"] for a in g}
            if 1 in by and len(by) >= 3:
                base = by.pop(1)
                v.append(median(100*abs(y/base-1) for y in by.values()))
        if len(v) >= 3:
            return len(v), mean(v)
    elif name == "grain":
        x, y = [{a["variety"]: a["output"] for a in r if a["season"] == i} for i in (1931, 1932)]
        v = [y[k]-x[k] for k in x.keys() & y.keys()]
        if len(v) >= 5:
            return len(v), mean(abs(t-median(v)) for t in v)
    elif name == "fuel":
        pts = sorted((g[0]["ratio"], mean(a["emission"] for a in g)) for g in parts(r, "ratio"))
        if len(pts) >= 8:
            return len(pts)-2, sqrt(mean((y-b-(x-a)*(d-b)/(c-a))**2 for (a,b),(x,y),(c,d)
                                         in zip(pts,pts[1:],pts[2:])))
    elif name == "voices":
        v = [a["height"] for a in r]
        lo, hi = quantile(v,.25), quantile(v,.75)
        kept = [y for y in v if lo <= y <= hi]
        if len(kept) >= 6:
            return len(kept), mean(abs(a-b) for a,b in combinations(kept,2))
    elif name == "glass" and n >= 8:
        errors = []
        for i, a in enumerate(r):
            pairs = [(sum((a[k]-b[k])**2 for k in ("sodium","silicon","iron")), b["index"])
                     for j,b in enumerate(r) if i != j]
            m = min(pairs)[0]
            errors.append(abs(a["index"]-median(y for d,y in pairs if d <= m+1e-10)))
        return n, mean(errors)
    elif name == "races" and n >= 4:
        t = sum(x["minutes"] for x in r)
        d = sum(x["distance"] for x in r)
        return n, max(abs((t-x["minutes"])/(d-x["distance"])-t/d) for x in r)
    elif name == "transects":
        v = sorted(100*abs((5*a["shallow"]+3*a["deep"])/8/a["middle"]-1) for a in r)
        v = v[:n-n//10]
        if len(v) >= 20:
            return len(v), mean(v)
    elif name == "absence":
        v = []
        for g in parts(r,"stream"):
            x,y = [[a["days"] for a in g if a["category"] == k] for k in (1,2)]
            if min(len(x),len(y)) >= 2:
                v.append(median(abs(a-b) for a in x for b in y))
        if v:
            return len(v), mean(v)
    elif name == "motors":
        x,y = [[a["time"] for a in r if a["active"] == k] for k in (0,1)]
        if min(len(x),len(y)) >= 2:
            return len(x)*len(y), quantile([abs(a-b) for a in x for b in y],.6)
    elif name == "patches" and n >= 40:
        pts = [(a["x"],a["y"]) for a in r]
        return n, median(sorted(hypot(x-a,y-b) for a,b in pts)[2] for x,y in pts)
    elif name == "construction" and n >= 3:
        v = [a["cost"]/a["capacity"] for a in r]
        return n, weighted([abs(y-median(v)) for y in v], [a["delay"] for a in r])
    elif name == "schoolscores" and n >= 4:
        v = [a["math"]-a["verbal"] for a in r]
        w = [a["population"]*a["participation"] for a in r]
        return n, weighted([abs(y-weighted(v,w)) for y in v], w)
    elif name == "cities" and n >= 5:
        pts = [(a["mobility"],a["rating"]) for a in r]
        slope = median((d-b)/(c-a) for (a,b),(c,d) in combinations(pts,2) if a != c)
        v = [y-slope*x for x,y in pts]
        return n, sqrt(mean((z-median(v))**2 for z in v))
    elif name == "blocks":
        levels = [a["level"] for a in r]
        lo,hi = quantile(levels,.25),quantile(levels,.75)
        x,y = [a for a in r if a["level"] <= lo], [a for a in r if a["level"] >= hi]
        if lo < hi and min(len(x),len(y)) >= 5:
            a,b = [sum(t["hits"] for t in v)/sum(t["count"] for t in v) for v in (x,y)]
            return len(x)+len(y),100*abs(a-b)
    elif name == "minerals" and n >= 3:
        z = [[log(p[k]) for k in "afm"] for p in r]
        centered = [[a-mean(v) for a in v] for v in z]
        return n*(n-1)//2,mean(hypot(*(a-b for a,b in zip(x,y))) for x,y in combinations(centered,2))


def oracle(name, records):
    assert name in TASKS
    by = defaultdict(list)
    for record in records:
        by[int(record["group"])].append({k: float(v) if v != "NA" else None for k,v in record.items()})
    result = []
    for group, rows in sorted(by.items()):
        pair = measure(name, rows)
        if pair is not None:
            result.append([group,*pair])
    return result
