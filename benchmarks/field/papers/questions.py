"""Independent scoring of ten original audits of published tables."""

from collections import Counter
from math import log, log2, log10, exp, sqrt
from statistics import median
from itertools import combinations

scope = (
    "Audit a published enrichment table excerpt. Opaque keys preserve identity. Use only supplied rows. "
    "Treat the comparison as descriptive of this table, without extrapolating to all tested sets. "
)
TASKS = {
    "signed": (
        "NES units",
        scope
        + "For each GO ontology (1 BP, 2 CC, 3 MF) report n listed terms and the weighted population standard deviation of signed normalized enrichment scores (nes). Use weights -log10(adjusted) using the published adjusted p-values. Center at the weighted mean. Use the sum of weights as divisor and take the square root. Do not take absolute scores first.",
    ),
    "penalty": (
        "fold",
        scope
        + "Audit multiple-testing inflation for each source library (1 KEGG, 2 Reactome, 3 WikiPathways). Report n listed sets with positive nominal p-value and positive FDR. Compute the ratio fdr/nominal within each row, then the geometric mean of these ratios, weighted by gene-set size (size). Use the published values without re-adjusting this subset.",
    ),
    "symmetry": (
        "percent",
        scope
        + "Compare the two directions in published positive and negative GSEA tables. In each ontology (1 biological process, 2 molecular function) form all pairs of a strictly positive nes and a strictly negative nes within the ontology. Report n such pairs and the percentage in which the positive score exceeds the absolute negative score. Give half credit to equal magnitudes. Require both signs.",
    ),
    "ratios": (
        "percent",
        scope
        + "Compare the Count column (printed) with the numerator (hits) of GeneRatio for two cell populations. The denominator of each ratio is query_size. For each ontology (1 BP, 2 CC, 3 MF), report n term-by-cell rows, including exact matches. Measure the absolute difference between printed/query_size and hits/query_size for each row, relative to hits/query_size. Average over all rows in that ontology and multiply by 100. Do not infer which source is correct.",
    ),
    "reuse": (
        "percent",
        scope
        + "The reported number of genes classifies each term into bands 1 for two, 2 for three to five, and 3 for at least six. The genes field lists opaque gene keys separated by a literal vertical bar. For each band compute all unordered pairs of distinct terms within it. Report n pairs and 100 times the arithmetic mean of the pairwise Jaccard similarities of the gene sets (size of intersection divided by size of union). Include pairs with no overlap.",
    ),
    "periods": (
        "percent",
        scope
        + "Audit how ranks differ between reported nominal and FDR columns in each heat-stress time period (group). Use periods with at least 4 listed terms. If below is 1 the reported nominal p-value is strictly below nominal_bound, otherwise equal to it. Sort by ascending nominal_bound, putting below=1 before below=0 at an equal bound. Use average ranks within true ties for this nominal order and separately for ascending FDR. Report n listed terms per eligible period and 100 times the mean absolute difference between the two within-period ranks divided by (n minus one).",
    ),
    "turnover": (
        "percent",
        scope
        + "Audit pathway recurrence across the four reported time contrasts (group). A pathway recurs if its term key occurs in two or more distinct groups anywhere in the supplied rows, including groups too small to report. For each group with at least four distinct terms, report n distinct terms and the percentage of that group's total gene-hit count (hits) contributed by recurrent pathways. These are term-level hits, not distinct genes.",
    ),
    "leading": (
        "percent",
        scope
        + "Four GSEA result tables are indexed by group. Each row lists a gene set's size and its core members in genes, separated by literal vertical bars. Within a row count distinct members, but allow repeated members across different rows. For each table report n listed gene sets and 100 times the sum of those within-row core counts divided by the sum of reported set sizes. Preserve all listed rows regardless of NES sign. This is a pooled fraction.",
    ),
    "celltype": (
        "NES units",
        scope
        + "Correct for repeated listing of pathways across cortical cell types (group). Compute for each term the number of distinct cell types listing it anywhere in the input, including types with just one record. Give each row weight one divided by this frequency. For each cell type with at least two listed pathways report n listed pathways and the weighted arithmetic mean of its normalized enrichment scores (nes). Do not weight by FDR.",
    ),
    "background": (
        "log2 odds units",
        scope
        + "For each GO ontology (1 BP, 2 CC, 3 MF) report n terms and the median term-level log2 odds ratio for query membership versus membership in the rest of the background. The query is part of the background. Let a=hits, b=query_size-a, c=bg_hits-a, d=bg_size-query_size-c. Add 0.5 to all four cells before computing log2((a*d)/(b*c)). Use the mean of the middle two for an even length.",
    ),
}


def ranks(values):
    ranked = sorted(values)
    return [1 + ranked.index(v) + (ranked.count(v) - 1) / 2 for v in values]


def oracle(case, rows):
    result = []
    frequency = Counter(key for key, _ in {(r["term"], int(r["group"])) for r in rows})
    for group in sorted(set(int(r["group"]) for r in rows)):
        data = [r for r in rows if int(r["group"]) == group]
        n = len(data)
        col = lambda k: [float(r[k]) for r in data]
        if case == "signed":
            x = col("nes")
            w = [-log10(s) for s in col("adjusted")]
            mu = sum(a * b for a, b in zip(x, w)) / sum(w)
            value = sqrt(sum((a - mu) ** 2 * b for a, b in zip(x, w)) / sum(w))
        elif case == "penalty":
            parts = [
                (int(r["size"]), log(float(r["fdr"]) / float(r["nominal"])))
                for r in data
                if min(float(r["fdr"]), float(r["nominal"])) > 0
            ]
            n = len(parts)
            value = exp(sum(x * y for x, y in parts) / sum(x for x, _ in parts))
        elif case == "symmetry":
            z = col("nes")
            pairs = [(a, -b) for a in z for b in z if b < 0 < a]
            if not pairs:
                continue
            n = len(pairs)
            value = 100 * sum((a > b) + 0.5 * (a == b) for a, b in pairs) / n
        elif case == "ratios":
            value = (
                100
                * sum(abs(int(r["printed"]) - int(r["hits"])) / int(r["hits"]) for r in data)
                / n
            )
        elif case == "reuse":
            sets = [set(r["genes"].split("|")) for r in data]
            js = [len(x & y) / len(x | y) for x, y in combinations(sets, 2)]
            n = len(js)
            value = 100 * sum(js) / n
        elif case == "periods":
            if n < 4:
                continue
            a = ranks(list(zip(col("nominal_bound"), [-k for k in col("below")])))
            b = ranks(col("fdr"))
            value = 100 * sum(abs(x - y) for x, y in zip(a, b)) / n / (n - 1)
        elif case == "turnover":
            n = len({r["term"] for r in data})
            if n < 4:
                continue
            value = (
                100
                * sum(int(r["hits"]) for r in data if frequency[r["term"]] > 1)
                / sum(col("hits"))
            )
        elif case == "leading":
            value = 100 * sum(len(set(r["genes"].split("|"))) for r in data) / sum(col("size"))
        elif case == "celltype":
            if n < 2:
                continue
            w = [1 / frequency[r["term"]] for r in data]
            value = sum(x * y for x, y in zip(col("nes"), w)) / sum(w)
        elif case == "background":
            effects = []
            for r in data:
                a, q, bg, total = (int(r[k]) for k in ("hits", "query_size", "bg_hits", "bg_size"))
                b = q - a
                c = bg - a
                d = total - q - c
                effects.append(log2((a + 0.5) * (d + 0.5) / (b + 0.5) / (c + 0.5)))
            value = median(effects)
        result.append([group, n, value])
    return result
