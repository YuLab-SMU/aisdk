"""Paper-specific estimands and independent process challenges (withhold real records)."""

from collections import Counter, defaultdict

from statistics import mean, median
from math import log10, log2, fsum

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
    "center", "centered units",
    "In a two-phase bovine protein table, group 1 contains negative follicular centered "
    "expression and group 2 positive. Within each sign, sort absolute centered values "
    "from small to large. Give each protein weight minus log10(adjusted). Report n proteins "
    "and the first magnitude reaching at least half the total weight. Explain whether this "
    "is a fold ratio between phases. In a separate sentence report how many distinct "
    "centered values are recorded in group 1 before taking magnitudes.",
    lambda rows: [r for r in rows if float(r["adjusted"]) >= .001],
)
def center(rows, _):
    pairs = sorted((abs(float(r["centered"])), -log10(float(r["adjusted"]))) for r in rows)
    halfway = fsum(z[1] for z in pairs) / 2
    weight = 0
    for value, add in pairs:
        weight += add
        if weight >= halfway:
            return len(rows), value
    raise ValueError("No positive mass")

@case(
    "shortlist", "percent",
    "Compare a correlation shortlist (listing 1) to an activation-contrast shortlist "
    "(listing 2), by published direction (group 1 positive, 2 negative). Pathway keys "
    "encode exact table names. Use original printed positions, never renumber. For "
    "each listing sum the reciprocal positions of shared pathways and divide by the "
    "sum of reciprocal positions of all pathways on that listing. Report n shared "
    "keys and 100 times the harmonic mean of the two resulting fractions (zero if "
    "either is zero). Explain why matching table names cannot establish matched effect sizes.",
    lambda rows: [r for r in rows if int(r["position"]) > 3 or r["listing"] == "2"],
)
def shortlist(rows, _):
    sides = [{r["pathway"]: 1 / int(r["position"]) for r in rows if int(r["listing"]) == j}
             for j in [1, 2]]
    shared = sides[0].keys() & sides[1].keys()
    a, b = [fsum(d[x] for x in shared) / fsum(d.values()) for d in sides]
    return len(shared), 200 * a * b / (a + b) if a and b else 0

@case(
    "excess", "percent",
    "In a joint-pathway table, audit positive excess above the expected count by "
    "expectation stratum (group 1 below one, 2 at least one). Within each group "
    "compute the positive part of hits minus expected separately per row. Report "
    "n pathways and 100 times the sum of impact times that positive part divided "
    "by the sum of impact times hits over ALL pathways. Explain whether negative "
    "residuals can offset positive ones in the numerator. Also report the number "
    "of distinct hits values in the original group 2 records.",
    lambda rows: [r for r in rows if float(r["impact"]) <= .3],
)
def excess(rows, _):
    ratios = [(float(r["impact"]) * int(r["hits"]),
               max(1 - float(r["expected"]) / int(r["hits"]), 0)) for r in rows]
    return len(rows), 100 * fsum(w * x for w, x in ratios) / fsum(w for w, _ in ratios)

@case(
    "dispersion", "percent",
    "Audit the spread of the implied scales in a table of pathway log contrasts "
    "and t statistics. Group 1 has positive estimates and group 2 negative. "
    "Define scale as the magnitude of estimate divided by statistic. Within each "
    "group form all unordered pairs of different rows. Report n such pairs and "
    "the mean absolute difference of their scales divided by twice the ordinary "
    "mean scale across rows, times 100. Explain why this does not compare the "
    "typical direction of the estimates. Separately count the original group 1 "
    "records with negative logodds values.",
    lambda rows: [r for r in rows if abs(float(r["statistic"])) < 5],
)
def dispersion(rows, _):
    x = sorted(abs(float(r["estimate"]) / float(r["statistic"])) for r in rows)
    n = len(x)
    diff = fsum((2 * i + 1 - n) * z for i, z in enumerate(x))
    return n * (n - 1) // 2, 100 * diff / ((n - 1) * fsum(x))

@case(
    "bands", "percentage points",
    "Audit the displayed mutation counts by chromosome arm (group 1 p, 2 q). "
    "On each listed gene compute 100 times the absolute difference of a/495 and b/127. "
    "Within each arm first take the ordinary median within each cytoband (band), then "
    "average those medians equally over represented bands. Report n bands and this "
    "mean. Explain what the weighting does for bands represented by many genes and "
    "why the result does not identify the fraction of individuals with any mutation.",
    lambda rows: [r for r in rows if int(r["a"]) >= 6],
)
def bands(rows, _):
    distances = defaultdict(list)
    for r in rows:
        distances[r["band"]].append(abs(127 * int(r["a"]) - 495 * int(r["b"])))
    return len(distances), 100 * mean(median(xs) for xs in distances.values()) / (127 * 495)

@case(
    "multiplier", "percent",
    "Examine normalization multipliers in a published enrichment table. Group 1 "
    "has set size below 150, group 2 at least 150. In each group let x be normalized "
    "divided by score for each row and m its ordinary median. Report n sets and "
    "100 times the median of absolute deviations from m divided by m, with no "
    "consistency factor. Give a separate count of zero values of printed in the "
    "original group 1 rows. Explain whether display at four decimal places establishes "
    "that an underlying adjusted probability is exactly zero.",
    lambda rows: [r for r in rows if float(r["printed"]) > 0],
)
def multiplier(rows, _):
    x = [float(r["normalized"]) / float(r["score"]) for r in rows]
    m = median(x)
    return len(rows), 100 * median(abs(v - m) for v in x) / m

@case(
    "opposite", "percent",
    "In the published grain GO table group 1 has at most five members per term, "
    "group 2 more. Choose uniformly from the terms with at least two members in a "
    "group. Then choose two different members uniformly without replacement within "
    "that term. Report n eligible terms and the probability of drawing opposite "
    "directions as percent. Explain why pooling members before drawing changes the "
    "sampling scheme. Separately give the number of zero up values in the original "
    "group 1 rows, before eligibility screening.",
    lambda rows: [r for r in rows if int(r["members"]) <= 15],
)
def opposite(rows, _):
    rates = []
    for r in rows:
        n, u, d = map(int, [r["members"], r["up"], r["down"]])
        if n >= 2:
            rates.append((u/n)*(d/(n-1)) + (d/n)*(u/(n-1)))
    return len(rates), 100 * mean(rates)

@case(
    "temporal", "percent",
    "For each of four developmental comparisons (group), evaluate how concentrated "
    "the displayed evidence is within each ontology branch. Assign every row weight "
    "minus log10(p). In each group and branch normalize these weights to sum to one, "
    "then sum the squared normalized weights. Report n represented branches and 100 "
    "times the equally weighted mean of their sums of squares. Explain what this value "
    "says about concentration among the displayed terms and whether it measures which "
    "comparison has the largest total evidence weight.",
    lambda rows: [r for r in rows if float(r["p"]) >= 1e-5],
)
def temporal(rows, _):
    by = defaultdict(list)
    for row in rows:
        by[row["branch"]].append(-log10(float(row["p"])))
    return len(by), 100 * mean(fsum(x*x for x in v) / fsum(v)**2 for v in by.values())

@case(
    "redundancy", "percent",
    "Audit two clusters of published GO lists (group). Each record is one displayed "
    "member at a slot within an entry. Repeated entries can have the same term key. "
    "Within group union the members by term, ignoring multiplicity. For every unordered "
    "pair of distinct term keys compute twice intersection size divided by the sum of "
    "their set sizes, including zero overlaps. Report n term pairs and 100 times the "
    "simple mean of these coefficients. Explain whether two different keys with "
    "identical member sets still contribute. Separately count distinct entry values "
    "on the uncollapsed group 2 records.",
    lambda rows: [r for r in rows if int(r["slot"]) > 1],
)
def redundancy(rows, _):
    sets = defaultdict(set)
    for r in rows:
        sets[r["term"]].add(r["member"])
    keys = list(sets)
    vals = []
    for i, a in enumerate(keys):
        for b in keys[:i]:
            x, y = sets[a], sets[b]
            vals.append(2 * len(x & y) / (len(x) + len(y)))
    return len(vals), 100 * mean(vals)

@case(
    "pooling", "log2 units",
    "Compare two orders of averaging gene-level group means. The baseline mean "
    "is below 10 in group 1 and at least 10 in group 2. For each row reconstruct "
    "log2(comparison divided by baseline) directly from the two means. Report "
    "n genes and the absolute gap between the unweighted average of reconstructed "
    "log ratios and the log2 ratio of the summed comparison to summed baseline. "
    "Explain the implicit weights on the unlogged ratios inside the latter calculation. "
    "Also report the number of negative printed values in the original group 2 rows.",
    lambda rows: [r for r in rows if float(r["comparison"]) < 100],
)
def pooling(rows, _):
    a = [float(r["baseline"]) for r in rows]
    b = [float(r["comparison"]) for r in rows]
    return len(rows), abs(mean(map(log2,b)) - mean(map(log2,a)) - log2(fsum(b)/fsum(a)))
