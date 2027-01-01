"""Paper-specific estimands and independent process challenges (withhold real records)."""

from collections import Counter, defaultdict
from itertools import combinations, product
from statistics import mean, median
from math import log2, log10, sqrt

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
    "validation",
    "percentage points",
    "Audit the published prediction accuracy gaps for selected pathway figures. The CV accuracy bands are group 1 (0.66), group 2 (0.67), group 3 (higher). Within each band take the absolute difference between prediction and cv for each pathway, average these absolute differences within each distinct top gene (top), then weight each gene equally. Multiply by 100. Report n distinct top genes in that band. Consider selection when interpreting the comparison.",
    lambda rows: [
        r
        for r in rows
        if r["top"] != Counter(x["top"] for x in rows).most_common(1)[0][0]
    ],
)
def validation(group, rows):
    genes = defaultdict(list)
    for r in group:
        genes[r["top"]].append(abs(float(r["cv"]) - float(r["prediction"])))
    return len(genes), 100 * mean(map(mean, genes.values()))


@case(
    "pairing",
    "NES units",
    "Measure paired changes in pathway enrichment between days 20 and 28. Group identifies a pathway and cell is a cell subset. Within each pathway match signed normalized enrichment scores (nes) by cell. Report only pathways with at least two cells observed on both days. Give n complete pairs and the root mean square of the within-cell differences (day 28 minus day 20). Leave unlisted measurements missing. Address incomplete reporting.",
    lambda rows: [r for r in rows if r["cell"] != "8"],
)
def pairing(group, rows):
    byday = {
        day: {r["cell"]: float(r["nes"]) for r in group if r["day"] == day}
        for day in ("20", "28")
    }
    a, b = byday.values()
    keys = a.keys() & b.keys()
    if len(keys) >= 2:
        return len(keys), sqrt(mean((b[k] - a[k]) ** 2 for k in keys))


@case(
    "stability",
    "rank positions",
    "Audit bootstrap rank displacement within tissue categories (group). Each series is a separate comparison reporting selected terms. Within a series take the weighted mean of the absolute difference between published boot and original ranks, using associated gene count (size) as weight. Keep fractional and tied ranks exactly as printed. Then average the series estimates equally within each category. Report n series. Address the selection of terms.",
    lambda rows: [r for r in rows if float(r["original"]) <= 5],
)
def stability(group, rows):
    totals = Counter()
    sizes = Counter()
    for r in group:
        s = r["series"]
        sizes[s] += int(r["size"])
        totals[s] += int(r["size"]) * abs(float(r["boot"]) - int(r["original"]))
    return len(sizes), mean(totals[s] / sizes[s] for s in sizes)


@case(
    "panels",
    "percent",
    "Audit drought annotation disagreement by ontology (1 BP, 2 MF, 3 CC). For each term compare reported marks in corresponding DR and HDR columns of three panels (1 SINE, 2 MITE, 3 combined). A 1 denotes a printed mark, a 0 denotes no mark. Within a term, divide the count of panels with a mark on exactly one side by the count with a mark on either or both sides. Drop terms with zero denominator. Report n eligible terms and 100 times the equal-term average of those fractions. Combined is a separately reported panel. Address what an absent mark means.",
    lambda rows: [r for r in rows if r["panel"] != "3"],
)
def panels(group, rows):
    union, exclusive = Counter(), Counter()
    for r in group:
        if "1" in (r["dr"], r["hdr"]):
            union[r["term"]] += 1
            exclusive[r["term"]] += int(r["dr"] != r["hdr"])
    if union:
        return len(union), 100 * mean(exclusive[k] / v for k, v in union.items())


@case(
    "concentration",
    "percent",
    "Measure gene concentration among reported trait annotations. For each trait (group) let each listed term distribute one unit equally across its distinct gene keys in members, separated by literal vertical bars. Sum each gene's credits across terms and divide by n, the number of terms. Report n and 100 times the sum of squared gene shares per trait. Retain all terms as published, even where q is below p. Discuss dependence on repeated genes.",
    lambda rows: [r for r in rows if float(r["p"]) <= float(r["q"])],
)
def concentration(group, rows):
    credit = Counter()
    for r in group:
        members = set(r["members"].split("|"))
        for g in members:
            credit[g] += 1 / len(members)
    return len(group), 100 * sum((c / len(group)) ** 2 for c in credit.values())


@case(
    "duration",
    "log10 units",
    "Compare time averaged enrichment scores by organ (group). Each term has positive published entries (printed) at irregular days. For each term with at least three observations sort by day and integrate minus log10(printed) over the observed days by the trapezoidal rule. Divide by that term's last day minus first day. Report n eligible terms and the median of the resulting averages per organ (average the central pair for even n). The numeric entries do not encode direction. Respect the selection of continuously reported terms.",
    lambda rows: [r for r in rows if int(r["day"]) != 367],
)
def duration(group, rows):
    visits = defaultdict(list)
    for r in group:
        visits[r["term"]].append((int(r["day"]), -log10(float(r["printed"]))))
    means = []
    for pairs in visits.values():
        if len(pairs) < 3:
            continue
        p = sorted(pairs)
        means.append(
            sum((b - a) * (x + y) / 2 for (a, x), (b, y) in zip(p, p[1:]))
            / (p[-1][0] - p[0][0])
        )
    if means:
        return len(means), median(means)


@case(
    "exclusive",
    "percent",
    "Audit coverage of exclusive systems for each subtype (group). Each reported system occurs at most once per subtype. A system is exclusive if it is listed in only one distinct subtype across the full supplied table. Recompute exclusivity before grouping. For each subtype report n exclusive systems and 100 times their pooled overlap count divided by their pooled system size. Counts are system memberships. Explain a limitation of relying on reported lists.",
    lambda rows: [r for r in rows if int(r["group"]) == 1 or int(r["overlap"]) >= 6],
)
def exclusive(group, rows):
    keys = {x["system"] for x in rows if x["group"] != group[0]["group"]}
    own = [x for x in group if x["system"] not in keys]
    if own:
        return len(own), 100 * sum(int(x["overlap"]) for x in own) / sum(
            int(x["size"]) for x in own
        )


@case(
    "jumps",
    "score units per 100 ranks",
    "Measure running score variation in the published ranked list within each core status (group). Sort by position separately inside each status. Use consecutive listed observations only. Give n intervals, and 100 times the sum of absolute changes in running divided by the total rank distance across those intervals. Do not cross a status boundary. The metric column is a different score. Address unlisted positions.",
    lambda rows: [r for r in rows if int(r["position"]) % 2 == 0],
)
def jumps(group, rows):
    p = sorted((int(x["position"]), float(x["running"])) for x in group)
    if len(p) > 1:
        return len(p) - 1, 100 * sum(abs(y - x) for (_, x), (_, y) in zip(p, p[1:])) / (
            p[-1][0] - p[0][0]
        )


@case(
    "rounding",
    "candidate denominators",
    "Audit the precision of published protein ratios by contrast (group). Under the hypothetical model RF = accessions / D with positive integer D at least accessions, RF was rounded to hundredths, half up. Column hundredths is the printed RF times 100. For each row count all possible D with (2*hundredths-1)*D <= 200*accessions < (2*hundredths+1)*D. Report n pathways and the arithmetic mean of these counts per contrast. Discuss what rounding prevents you from learning.",
    lambda rows: [r for r in rows if int(r["accessions"]) <= 6],
)
def rounding(group, rows):
    possible = []
    for r in group:
        c, t = int(r["accessions"]), int(r["hundredths"])
        possible.append(
            sum(
                (2 * t - 1) * d <= 200 * c < (2 * t + 1) * d
                for d in range(c, 200 * c // (2 * t - 1) + 1)
            )
        )
    return len(group), mean(possible)


@case(
    "cutoff",
    "percent",
    "Compare gene ratios among the most significant listed annotations per ontology (1 BP, 2 CC, 3 MF). Within each ontology take the lowest third by adjusted p-value (adjusted). Specifically, let k be the ceiling of the number of listed rows divided by three. Use the kth smallest adjusted value as a cutoff and include every tie at that cutoff. Report n selected rows after ties and the median of their row percentages (100 times hits divided by total). Average the middle pair for even n. Discuss selection within a published subset.",
    lambda rows: [r for r in rows if int(r["hits"]) < 50],
)
def cutoff(group, rows):
    limit = sorted(float(r["adjusted"]) for r in group)[(len(group) - 1) // 3]
    values = [
        100 * int(r["hits"]) / int(r["total"])
        for r in group
        if float(r["adjusted"]) <= limit
    ]
    return len(values), median(values)
