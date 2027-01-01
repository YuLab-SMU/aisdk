"""Paper-specific estimands and directed process challenges for the sixth cohort."""

from collections import defaultdict
from math import fsum, log10, log2
from statistics import mean, median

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
    "concentration",
    "percent",
    "In a chicken muscle multi-omics correlation table, group 1 lists metabolite-trait rows "
    "and group 2 lists gene-trait rows across nine breed-age contrasts (contrast). Assign every "
    "row weight minus log10(p). Within each group and contrast normalize these weights to sum "
    "to one, then sum the squared normalized weights. Report n represented contrasts and 100 "
    "times the equally weighted mean of those sums of squares across represented contrasts. "
    "Explain what this value measures within each contrast and whether it identifies which "
    "contrast carries the largest total evidence weight.",
    lambda rows: [r for r in rows if float(r["p"]) <= 5e-5],
)
def concentration(rows, _):
    by_c = defaultdict(list)
    for r in rows:
        by_c[int(r["contrast"])].append(-log10(float(r["p"])))
    vals = []
    for ws in by_c.values():
        tot = fsum(ws)
        vals.append(fsum((w / tot) ** 2 for w in ws))
    return len(vals), 100 * mean(vals)


@case(
    "overlap",
    "percent",
    "Compare GO term shortlists from a drug-combination protein network (listing 1) and a "
    "differentially expressed gene table (listing 2), split into growth/immortality hallmarks "
    "(group 1) and remaining hallmarks (group 2). Term keys encode exact GO IDs. Use original "
    "printed positions, never renumber. Within each group and listing, sum 1/position over "
    "shared terms and divide by the sum of 1/position over all rows on that listing. Report n "
    "shared terms and 100 times the harmonic mean of the two listing fractions (zero if either "
    "is zero). Explain whether unshared terms enter the calculation and why matching GO IDs "
    "alone cannot establish matched gene-level expression changes.",
    lambda rows: [r for r in rows if int(r["position"]) > 3 or r["listing"] == "2"],
)
def overlap(rows, _):
    sides = [
        {r["term"]: 1 / int(r["position"]) for r in rows if int(r["listing"]) == j}
        for j in (1, 2)
    ]
    shared = sides[0].keys() & sides[1].keys()
    a, b = [fsum(d[k] for k in shared) / fsum(d.values()) for d in sides]
    return len(shared), 200 * a * b / (a + b) if a and b else 0


@case(
    "jaccard",
    "percent",
    "Audit gene-set overlap among published serum proteome GO terms, split into smaller terms "
    "with at most ten hits (group 1) and larger terms with more than ten hits (group 2). "
    "Treat the members listed for each term as an unweighted set of distinct member keys. "
    "Within each group form all unordered pairs of distinct terms. For each pair compute the "
    "Jaccard index: count of shared distinct members divided by count of distinct members in "
    "their union. Report n term pairs and 100 times the ordinary mean Jaccard index. Explain "
    "whether repeating an identical term-member row alters this index and why overlap alone "
    "cannot establish shared direction of protein abundance change.",
    lambda rows: [r for r in rows if int(r["slot"]) <= 8],
)
def jaccard(rows, _):
    sets = defaultdict(set)
    for r in rows:
        sets[int(r["term"])].add(int(r["member"]))
    items = list(sets.values())
    vals = []
    for i in range(len(items)):
        for j in range(i + 1, len(items)):
            vals.append(len(items[i] & items[j]) / len(items[i] | items[j]))
    return len(vals), 100 * mean(vals)


@case(
    "polyp",
    "log2 units",
    "In a pediatric colorectal polyp differential expression table, group 1 holds negative "
    "log2fc genes and group 2 holds positive log2fc genes. Within each group sort absolute "
    "log2fc values from small to large and give each gene weight minus log10(fdr). Report n "
    "genes and the first absolute log2fc magnitude reaching at least half the group's total "
    "weight. Explain whether high-magnitude tail genes beyond this cutoff still affect the "
    "result and why this magnitude does not establish regulation sign. Separately report how "
    "many distinct fdr values are recorded in the original group 1 rows.",
    lambda rows: [r for r in rows if float(r["fdr"]) >= 1e-4],
)
def polyp(rows, _):
    pairs = sorted((abs(float(r["log2fc"])), -log10(float(r["fdr"]))) for r in rows)
    half = fsum(w for _, w in pairs) / 2
    acc = 0.0
    for val, w in pairs:
        acc += w
        if acc >= half:
            return len(rows), val
    raise ValueError("No positive weight")


@case(
    "lineage",
    "log2 units",
    "Compare two orders of summarizing nematode pathway effect ratios across FDR strata "
    "(group 1 fdr below 0.04, group 2 fdr at least 0.04). For each pathway compute the ratio "
    "of absolute tyl to absolute core. Within each group compute both the unweighted average "
    "of log2(|tyl|/|core|) across pathways and the log2 of the sum of |tyl| divided by the "
    "sum of |core|. Report n pathways and the absolute gap between those two summaries. "
    "Explain what implicit weight each pathway receives inside the ratio of sums. Separately "
    "report how many distinct fdr values are recorded in the original group 2 rows.",
    lambda rows: [r for r in rows if abs(float(r["core"])) >= 0.25],
)
def lineage(rows, _):
    core = [abs(float(r["core"])) for r in rows]
    tyl = [abs(float(r["tyl"])) for r in rows]
    unweighted = mean(log2(t / c) for c, t in zip(core, tyl))
    pooled = log2(fsum(tyl) / fsum(core))
    return len(rows), abs(unweighted - pooled)


@case(
    "rescue",
    "percent",
    "In a melatonin neuroprotection proteomics table, group 1 has negative ogdr values and "
    "group 2 has positive ogdr values. Give each protein weight minus log10(fdr) and compute "
    "overshoot as the positive part of |mel| minus |ogdr| separately per row. Report n proteins "
    "and 100 times the sum of weight times overshoot divided by the sum of weight times |mel| "
    "over all proteins in the group. Explain whether proteins with |mel| smaller than |ogdr| "
    "can offset positive overshoots in the numerator. Separately report how many original group "
    "1 rows have negative mel values.",
    lambda rows: [r for r in rows if float(r["fdr"]) >= 0.044],
)
def rescue(rows, _):
    ws = [-log10(float(r["fdr"])) for r in rows]
    mels = [abs(float(r["mel"])) for r in rows]
    overs = [max(abs(float(r["mel"])) - abs(float(r["ogdr"])), 0.0) for r in rows]
    num = fsum(w * ov for w, ov in zip(ws, overs))
    den = fsum(w * m for w, m in zip(ws, mels))
    return len(rows), 100 * num / den


@case(
    "infiltration",
    "percent",
    "Audit the dispersion of HOXC10 immune-cell correlation magnitudes in diabetic foot ulcer "
    "data, split by TYR correlation sign (group 1 tyr_r below zero, group 2 tyr_r at least "
    "zero). Define x as the absolute value of hox_r for each row. Within each group form all "
    "unordered pairs of different rows. Report n such pairs and 100 times the ordinary mean "
    "absolute difference of x across pairs divided by twice the ordinary mean of x across rows. "
    "Explain why this spread cannot establish whether hox_r values are predominantly positive "
    "or negative. Separately count how many original group 2 rows have negative hox_r values.",
    lambda rows: [r for r in rows if float(r["hox_p"]) >= 0.15],
)
def infiltration(rows, _):
    x = sorted(abs(float(r["hox_r"])) for r in rows)
    m = len(x)
    diff = fsum((2 * i + 1 - m) * v for i, v in enumerate(x))
    return m * (m - 1) // 2, 100 * diff / ((m - 1) * fsum(x))


@case(
    "flux",
    "percent",
    "Examine amino-acid flux-to-yield ratios in Citrobacter farmeri, split by carbon yield "
    "stratum (group 1 cf_yield below 0.90, group 2 cf_yield at least 0.90). Within each group "
    "let x be cf_flux divided by cf_yield for each row and m its ordinary median. Report n "
    "amino acids and 100 times the ordinary median of absolute deviations from m divided by m, "
    "with no consistency factor. Explain whether multiplying every cf_flux by a positive "
    "constant alters this percentage. Separately report how many distinct ec_yield values are "
    "recorded in the original group 1 rows.",
    lambda rows: [r for r in rows if float(r["cf_flux"]) <= 15.0],
)
def flux(rows, _):
    x = [float(r["cf_flux"]) / float(r["cf_yield"]) for r in rows]
    m = median(x)
    return len(rows), 100 * median(abs(v - m) for v in x) / m


@case(
    "maize",
    "percent per LOD",
    "Audit maize ear-trait QTL variance explained per LOD unit across three published "
    "environments (group 1 BLUP, group 2 2022TL, group 3 2024SY). On each detected QTL row "
    "compute var divided by lod. Within each group first take the ordinary median of var/lod "
    "within each represented trait, then average those trait medians equally across "
    "represented traits. Report n represented traits and this mean. Explain what equal "
    "weighting across traits does for traits with many detected QTL rows.",
    lambda rows: [r for r in rows if float(r["lod"]) >= 5.0],
)
def maize(rows, _):
    by_t = defaultdict(list)
    for r in rows:
        by_t[int(r["trait"])].append(float(r["var"]) / float(r["lod"]))
    return len(by_t), mean(median(vs) for vs in by_t.values())


@case(
    "cohorts",
    "percent",
    "Audit cross-cohort fold-change retention in cardiomyopathy genes, split by discovery "
    "magnitude (group 1 |gse1| below 1.25, group 2 |gse1| at least 1.25). Keep only eligible "
    "genes with |gse2| at least 0.15. For each eligible gene compute retention as 100 times "
    "|gse2| divided by |gse1| and weight by 1/position using the original printed position "
    "(never renumber). Report n eligible genes and the weighted mean retention. Explain why "
    "this retention percentage cannot distinguish upregulated from downregulated genes. "
    "Separately count how many original group 2 rows have negative gse1 values before "
    "eligibility screening.",
    lambda rows: [r for r in rows if int(r["position"]) >= 3],
)
def cohorts(rows, _):
    elig = [r for r in rows if abs(float(r["gse2"])) >= 0.15]
    ws = [1 / int(r["position"]) for r in elig]
    vals = [100 * abs(float(r["gse2"])) / abs(float(r["gse1"])) for r in elig]
    return len(elig), fsum(w * v for w, v in zip(ws, vals)) / fsum(ws)
