"""Paper-specific estimands and independent process challenges (withhold real records)."""

from collections import Counter, defaultdict

from statistics import mean, median
from math import log2, sqrt

TASKS, SCORE, PROBE = {}, {}, {}


def case(name, unit, question, probe):
    def register(function):
        TASKS[name] = (unit, question)
        SCORE[name] = function
        PROBE[name] = probe
        return function

    return register


def oracle(name, rows):
    groups = defaultdict(list)
    for row in rows:
        groups[int(row["group"])].append(row)
    result = []
    for key, group in sorted(groups.items()):
        pair = SCORE[name](group, rows)
        if pair is not None:
            result.append([key, *pair])
    return result


@case(
    "overlap",
    "log2 units",
    "Audit agreement of fold enrichment for two tools, stratified by B's published rank "
    "(group 1 top ten, 2 later). Use pathways with both fold estimates. Within each group "
    "report n paired pathways and the root mean square of log2(fold_a / fold_b), giving "
    "each pair weight 1 / min(a_rank,b_rank). Keep ranks as published. "
    "An empty A field denotes a pathway not significant in A. Explain whether the result "
    "quantifies agreement of the two significance calls.",
    lambda rows: [r for r in rows if int(r["b_rank"]) > 3],
)
def overlap(z, _):
    pairs = [
        (
            log2(float(r["fold_a"]) / float(r["fold_b"])),
            1 / min(int(r["a_rank"]), int(r["b_rank"])),
        )
        for r in z
        if r["fold_a"]
    ]
    return len(pairs), sqrt(sum(w * x * x for x, w in pairs) / sum(w for x, w in pairs))


@case(
    "influence",
    "percentage points",
    "Assess sensitivity of pooled annotation coverage to one term within each annotation "
    "database (group) of a single interaction network. Use groups with at least three "
    "listed terms. Compute coverage as 100 times total hits divided by total annotated "
    "across terms. Remove each term in turn and recompute coverage on all remaining terms, "
    "even if two remain. Report n starting terms and the largest absolute change in "
    "coverage from the starting value. Explain why these counts cannot measure coverage "
    "of the union of genes.",
    lambda rows: [r for r in rows if int(r["annotated"]) < 500],
)
def influence(z, _):
    if len(z) < 3:
        return None
    a = sum(int(r["hits"]) for r in z)
    b = sum(int(r["annotated"]) for r in z)
    return len(z), max(
        100 * abs(a / b - (a - int(r["hits"])) / (b - int(r["annotated"]))) for r in z
    )


@case(
    "directions",
    "percentage points",
    "Compare directional composition of displayed GO (db 1) and KEGG (db 2) "
    "entries for lobster contrasts by design (group 1 rearing, 2 temperature). "
    "For each contrast and database, pool up and down counts before computing "
    "100 times up divided by the combined count. Match databases by contrast. "
    "Report n complete contrasts and the equally weighted mean of absolute gaps "
    "between their two shares. Explain whether this can establish the direction "
    "of the database difference across contrasts.",
    lambda rows: [r for r in rows if not (r["db"] == "2" and int(r["down"]) < 3)],
)
def directions(z, _):
    shares = defaultdict(dict)
    for c in {r["contrast"] for r in z}:
        for db in ("1", "2"):
            x = [r for r in z if r["contrast"] == c and r["db"] == db]
            if x:
                shares[c][db] = (
                    100
                    * sum(int(r["up"]) for r in x)
                    / sum(int(r["up"]) + int(r["down"]) for r in x)
                )
    gaps = [abs(s["1"] - s["2"]) for s in shares.values() if len(s) == 2]
    return len(gaps), mean(gaps)


@case(
    "universe",
    "percent",
    "Audit pathway set sizes for the ranked analysis (side 1) against background "
    "pathway counts of the list analysis (side 2). The design starts from ranked "
    "pathways grouped by ranked set size (group 1 below 125, 2 otherwise). "
    "Within each group pair on term and keep complete matches only. Report n matched "
    "terms and 100 times total absolute size discrepancy divided by total side 2 size "
    "over matched terms. Explain whether these counts yield the number of distinct "
    "genes present only in the background analysis.",
    lambda rows: [r for r in rows if r["side"] == "1" or int(r["size"]) < 180],
)
def universe(z, _):
    a, b = (
        {r["term"]: int(r["size"]) for r in z if r["side"] == i} for i in ("1", "2")
    )
    terms = a.keys() & b.keys()
    return len(terms), 100 * sum(abs(a[t] - b[t]) for t in terms) / sum(
        b[t] for t in terms
    )


@case(
    "scales",
    "percent",
    "Audit paired marker changes by section (group) in a published expression table. "
    "Numeric entries in a row share a scale but different sections need not. "
    "An empty pair was marked ns. Use complete positive pairs only, retaining "
    "sections with at least two pairs. For each pair compute 200 times absolute "
    "difference divided by the sum of its two entries. Report n eligible pairs "
    "and the ordinary median of these symmetric changes. Explain the effect of "
    "multiplying both columns of one section by 100 on this result.",
    lambda rows: [r for r in rows if not r["second"] or float(r["second"]) < 15],
)
def scales(z, _):
    paired = [
        (float(r["first"]), float(r["second"])) for r in z if r["first"] and r["second"]
    ]
    v = [200 * abs(b - a) / (a + b) for a, b in paired if min(a, b) > 0]
    if len(v) >= 2:
        return len(v), median(v)


@case(
    "frontier",
    "percent",
    "Within each published enrichment list (group), audit hit count shortfall "
    "relative to more significant terms. For each entry find the maximum hits "
    "among entries with strictly smaller printed p in that list. Omit the entry "
    "from scoring if this set is empty. Score 100 times the positive part of "
    "(maximum minus its own hits) divided by that maximum. Include zero scores. "
    "Give n scored entries and their arithmetic mean. Explain how equal printed p "
    "affects which entries can provide the benchmark.",
    lambda rows: [r for r in rows if int(r["position"]) > 4],
)
def frontier(z, _):
    deficits = []
    for r in z:
        pool = [int(t["hits"]) for t in z if float(t["p"]) < float(r["p"])]
        if pool:
            deficits.append(100 * max(0, 1 - int(r["hits"]) / max(pool)))
    return len(deficits), mean(deficits)


@case(
    "recapture",
    "percent",
    "Measure gene recurrence among reported GO memberships by period (group). "
    "Layers 1 and 3 are distinct assays. Within each period and layer deduplicate "
    "term-gene pairs. Sample two different pairs uniformly without replacement "
    "from that layer. Compute the exact probability that both name the same gene. "
    "Report n distinct pairs summed over layers and 100 times the unweighted mean "
    "of the two layer probabilities. Discuss whether high recurrence implies "
    "that the same genes are shared across the layers.",
    lambda rows: [r for r in rows if int(r["term"]) % 3 != 0],
)
def recapture(z, _):
    n = 0
    probs = []
    for layer in ("1", "3"):
        terms = {(r["term"], r["gene"]) for r in z if r["layer"] == layer}
        n += len(terms)
        freqs = Counter(g for _, g in terms)
        probs.append(
            sum(m * (m - 1) for m in freqs.values()) / (len(terms) * (len(terms) - 1))
        )
    return n, 100 * mean(probs)


@case(
    "precision",
    "last-place units",
    "Check printed rich factors by reporting format of the adjusted p (group 1 upper "
    "bounds, 2 numeric). For each pathway measure distance between hits/members and "
    "the printed rich factor in units of its last decimal place, always 0.001. "
    "Within group report n pathways and the members-weighted mean of these absolute "
    "distances. Explain whether this mean alone can certify nearest-thousandth "
    "rounding for every pathway.",
    lambda rows: [r for r in rows if int(r["members"]) < 100],
)
def precision(z, _):
    mass = sum(int(r["members"]) for r in z)
    deviations = [
        abs(
            1000 * int(r["hits"])
            - round(1000 * float(r["printed"])) * int(r["members"])
        )
        for r in z
    ]
    return len(z), sum(deviations) / mass


@case(
    "turnover",
    "percent",
    "Compare displayed pathway lists across two datasets separately by score sign "
    "(group 1 positive, 2 negative). Within each group and dataset, normalize the "
    "absolute scores to sum to one. Align the two resulting distributions on the "
    "union of term keys using zero mass for unlisted keys. Report n distinct keys "
    "in this union and 100 times the total variation distance (half the sum of "
    "absolute differences). Explain the meaning of the zero used in alignment.",
    lambda rows: [
        r for r in rows if r["study"] == "1" or abs(float(r["score"])) >= 0.5
    ],
)
def turnover(z, _):
    distributions = []
    for study in ("1", "2"):
        w = {r["term"]: abs(float(r["score"])) for r in z if r["study"] == study}
        distributions.append({k: v / sum(w.values()) for k, v in w.items()})
    a, b = distributions
    union = set(a) | set(b)
    return len(union), 50 * sum(abs(a.get(k, 0) - b.get(k, 0)) for k in union)


@case(
    "burden",
    "percentage points",
    "Assess sensitivity to pathway size weighting in a beetle feeding comparison, "
    "separately for each regulation direction (group). Keep each pathway in every "
    "direction where it appears. Compute pathway percentages as 100 times hits/size. "
    "Report n listed pathways and the absolute gap between their simple mean "
    "and the share obtained by pooling hits and sizes before division, also in percent. "
    "Explain the implied weights and whether the gap gives the direction of the shift.",
    lambda rows: [r for r in rows if int(r["size"]) < 1000],
)
def burden(z, _):
    parts = [(int(r["hits"]), int(r["size"])) for r in z]
    return len(parts), 100 * abs(
        mean(h / s for h, s in parts)
        - sum(h for h, s in parts) / sum(s for h, s in parts)
    )
