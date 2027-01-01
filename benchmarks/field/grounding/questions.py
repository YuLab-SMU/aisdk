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
    "discordance",
    "percent",
    "Measure pathway ordering discordance by dose (group) in a published shortlist. "
    "Within a dose compare each unordered pair of pathways. Omit pairs tied on printed "
    "(the published sum of NES across doses). A pair reversed by that dose's nes scores one, "
    "a tie on nes scores half, and agreement scores zero. Report n retained pairs and "
    "100 times their mean score. Do not reconstruct printed or filter by adjusted. "
    "Address whether printed provides an independent benchmark.",
    lambda rows: [r for r in rows if float(r["adjusted"]) < .05],
)
def discordance(group, rows):
    scores = []
    for a, b in combinations(group, 2):
        delta = float(a["printed"]) - float(b["printed"])
        if delta:
            direction = delta * (float(a["nes"]) - float(b["nes"]))
            scores.append(.5 if not direction else int(direction < 0))
    return len(scores), 100 * mean(scores)


@case(
    "balance",
    "percent",
    "Quantify the upward share of reported enrichment evidence in two stratifications "
    "(group). Each lists two sides. For each side weight listed terms by absolute nes "
    "times negative log base ten of fdr. Find the proportion of total weight assigned "
    "to positive nes within that side. Average these shares equally over represented "
    "sides in the stratification, then multiply by 100. Report n listed terms over all "
    "sides. Address the distinction between absence from a shortlist and measured zero.",
    lambda rows: [r for r in rows if float(r["fdr"]) != min(
        float(x["fdr"]) for x in rows if x["group"] == r["group"])],
)
def balance(group, rows):
    shares = defaultdict(list)
    for r in group:
        v = float(r["nes"])
        weight = abs(v)*-log10(float(r["fdr"]))
        shares[r["side"]].append((v > 0, weight))
    return len(group), 100 * mean(sum(w for up,w in side if up) / sum(w for _,w in side)
                                  for side in shares.values())


@case(
    "rankspread",
    "log2 units",
    "Compare method rank spread in the displayed disease ontology terms by depth band "
    "(group). De-duplicate repeated term keys within a band before analysis. For each "
    "distinct term take log base two of worst divided by best published rank across "
    "weighted, ora and dose, rank one being best. Report n distinct terms and the "
    "weighted mean of these log spreads using hits/size as weight. Keep the original "
    "ranks even if beyond the number displayed. Explain what spread says about accuracy.",
    lambda rows: [r for r in rows if int(r["weighted"]) <= 100],
)
def rankspread(group, rows):
    values = {}
    for r in group:
        ranks = [int(r[k]) for k in ("weighted", "ora", "dose")]
        w = int(r["hits"])/int(r["size"])
        values[r["term"]] = w, w*log2(max(ranks)/min(ranks))
    weights, logs = zip(*values.values())
    return len(values), sum(logs)/sum(weights)


@case(
    "residual",
    "log2 units",
    "Measure residual log change for the mitochondrial gene panel. Group is a band "
    "of absolute first change. baseline is the log2 ratio of intermediate to initial "
    "expression. follow is the log2 ratio of final to intermediate expression. "
    "For genes with both changes form the final versus initial log2 ratio. Take its "
    "absolute value per gene, then the median within band. Report n complete genes. "
    "A printed q_first of zero is a reported number, not a missing change. "
    "Discuss whether opposite signs suffice to establish return to baseline.",
    lambda rows: [r for r in rows if r["follow"] == "" or abs(float(r["follow"])) > .1],
)
def residual(group, rows):
    shifts = [abs(float(r["baseline"])+float(r["follow"])) for r in group if r["follow"]]
    return len(shifts), median(shifts)


@case(
    "consensus",
    "score units",
    "Compare the typical separation between adult and fetal H-MAGMA scores by "
    "consensus list (group). Use genes with both scores, weighted by the exact "
    "network support fraction hits/total, ignoring rounded. Find the lower weighted "
    "median of absolute paired differences (first value at or above half total weight "
    "in ascending cumulative weight). Report n paired genes. Explain why group and "
    "score age are different axes and whether the statistic reveals direction.",
    lambda rows: [r for r in rows if r["adult"] == "NA" or float(r["adult"]) > 1],
)
def consensus(group, rows):
    xs = sorted((abs(float(r["adult"]) - float(r["fetal"])), int(r["hits"])/int(r["total"]))
                for r in group if "NA" not in (r["adult"], r["fetal"]))
    cutoff = sum(w for _, w in xs) / 2
    for diff, w in xs:
        cutoff -= w
        if cutoff <= 1e-12:
            return len(xs), diff


@case(
    "winter",
    "percent",
    "In the published spiderling winter comparisons (group), first retain adjusted "
    "p (adj) below 0.05 in every comparison. Within each comparison estimate the share "
    "of total absolute log2 change carried by loci also retained in another comparison. "
    "Report n retained loci and 100 times the share. Match on locus, ignoring change "
    "direction for this calculation. Distinguish recurrence from directional agreement "
    "across contrasts with different reference temperatures.",
    lambda rows: [r for r in rows if abs(float(r["change"])) >= .7],
)
def winter(group, rows):
    active = [r for r in group if float(r["adj"]) < .05]
    elsewhere = {r["locus"] for r in rows if r["group"] != group[0]["group"] and float(r["adj"]) < .05}
    weights = {r["locus"]: abs(float(r["change"])) for r in active}
    return len(weights), 100 * sum(w for key, w in weights.items() if key in elsewhere)/sum(weights.values())


@case(
    "opposition",
    "odds",
    "For each published exposure list (group), find all pairs linking one entry "
    "to one entry in a different list on BOTH namespace and pathway. Count each "
    "partner separately and include a link in the tally of each endpoint's group. "
    "Report n links incident to that list. Measure directional agreement "
    "as odds: (same-direction links plus 0.5) divided by (opposite-direction "
    "links plus 0.5). Explain the effect of one pathway "
    "appearing in several lists on the independence of links.",
    lambda rows: [r for r in rows if int(r["namespace"]) == 1],
)
def opposition(group, rows):
    matches = [a["direction"] == b["direction"] for a, b in product(group, rows)
               if a["group"] != b["group"] and a["namespace"] == b["namespace"]
               and a["pathway"] == b["pathway"]]
    return len(matches), (sum(matches)+.5)/(matches.count(False)+.5)


@case(
    "movement",
    "places",
    "Audit ordering within each displayed ontology branch (group) of a trout meta-analysis. "
    "Rerank terms twice within group: more genes first and smaller adjusted p (adj) first. "
    "Assign every tie its average occupied rank in each ordering. For each group report "
    "n terms and the root mean square of the paired rank differences. Ignore printed position. "
    "Explain whether a large value demonstrates that the branch is more enriched.",
    lambda rows: [r for r in rows if int(r["genes"]) != max(
        int(q["genes"]) for q in rows if q["group"] == r["group"])],
)
def movement(group, rows):
    def position(r, key, sign):
        delta = [sign*(float(q[key])-float(r[key])) for q in group]
        return sum(x < 0 for x in delta) + (delta.count(0) + 1)/2
    return len(group), sqrt(mean((position(r, "genes", -1)-position(r, "adj", 1))**2 for r in group))


@case(
    "crosswalk",
    "percent",
    "In each differential expression direction (group), reconstruct the distinct genes "
    "of each term from the membership rows. For every source 1 term find its best Jaccard "
    "similarity to any source 2 term in the SAME group (intersection size divided by "
    "union size). Include zero maxima, allow reuse of a partner, and count ties once. "
    "Report n source 1 terms and 100 times the arithmetic mean of their maxima. Explain "
    "whether swapping the sources must produce the same summary.",
    lambda rows: [r for r in rows if r["source"] != "2" or int(r["term"]) > 13],
)
def crosswalk(group, rows):
    sets = defaultdict(set)
    for r in group:
        sets[(r["source"], r["term"])].add(r["gene"])
    scores = [max(len(x & y)/len(x | y) for (j, _), y in sets.items() if j == "2")
              for (i, _), x in sets.items() if i == "1"]
    return len(scores), 100 * mean(scores)


@case(
    "pressure",
    "percent",
    "Compare reported gene counts for up (+1) and down (-1) biological processes "
    "within each cartilage pressure condition (group). For each up entry compute the "
    "fraction of down entries with fewer genes, crediting half for a tie. Report n up "
    "entries and 100 times the median of their fractions. All entries are already "
    "shortlisted. Do not filter further. Explain why this comparison does not determine "
    "which direction has more distinct genes in total.",
    lambda rows: [r for r in rows if int(r["direction"]) == 1 or int(r["genes"]) > 10],
)
def pressure(group, rows):
    downs = sorted(int(r["genes"]) for r in group if int(r["direction"]) < 0)
    ups = [int(r["genes"]) for r in group if int(r["direction"]) > 0]
    return len(ups), 100 * median((sum(x < y for x in downs) + .5*downs.count(y))/len(downs) for y in ups)
