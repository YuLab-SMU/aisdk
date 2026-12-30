"""Independent host-only numeric oracle for the Intro-to-DGE data audit."""

from collections import defaultdict, Counter
import numpy as np

names = ["KO1", "KO2", "KO3", "KO4", "WT1", "WT2", "WT3", "WT4"]
design = (
    "Audit the supplied mouse count matrix. Keep fractional counts. The column feature is an opaque row key. "
    "Report numeric group 1 to 8 for samples KO1, KO2, KO3, KO4, WT1, WT2, WT3, WT4 respectively. "
)
cpm = "Use CPM = one million times the count divided by that sample's total over the entire input, before filtering. "
mapping = "This is a human annotation audit. The numeric group keys are biotypes. Gene, transcript and name keys are identifiers. "
TASKS = {
    "concentration": (
        "percent",
        design
        + "Which sample concentrates the most mass in its top features? For each sample, keep features with positive counts in it. Report n positive features and the percentage of total sample counts in its largest ceiling(0.01 times n) features. Select exactly that many even at ties.",
    ),
    "filtering": (
        "percent",
        design
        + cpm
        + "Audit the support for a detection filter. Retain features having CPM at least 1 in at least four of the eight samples. For each sample report n retained features and the percentage of them that would fall below the four-sample requirement if that sample were omitted. Keep the original threshold of four in every omission.",
    ),
    "scaling": (
        "percent",
        design
        + "Compare two library size corrections. Use only features strictly positive in all eight samples to compute each feature's geometric mean across samples. For each sample compute the median of its count divided by that feature's geometric mean over those features. Rescale the eight medians by their geometric mean. Separately compute eight sample totals on ALL features and rescale by their own geometric mean. Report n common positive features and the absolute relative discrepancy 100 times abs(rescaled median ratio / rescaled total minus 1) per sample.",
    ),
    "agreement": (
        "log2 units",
        design
        + cpm
        + "Audit within-condition replicate agreement. Work with KO and WT separately. In each condition keep features with CPM at least 1 in at least three of its four samples. For each sample take log2(1+CPM) on each retained feature and find the absolute deviation from the median log2(1+CPM) of its other three same-condition samples for that feature. Report n retained features for that condition and the 90th percentile of these deviations using linear interpolation at zero-based position 0.9 times (n minus 1).",
    ),
    "leverage": (
        "percent",
        design
        + cpm
        + "Measure the contribution to the first principal component. Keep features with CPM at least 1 in four or more samples. Take log2(1+CPM), center each retained feature across samples, and use the SVD with samples as rows and features as columns. Do not standardize variances. Report n retained features and each sample's percent contribution to PC1, defined as 100 times that sample's squared first PC score divided by the sum of all eight squared first PC scores.",
    ),
    "influence": (
        "log2 units",
        design
        + cpm
        + "How sensitive is the group contrast to dropping a single sample? Fix the feature set to rows with CPM at least 1 in at least three KO and at least three WT samples. For each retained row compute mean log2(1+CPM) in KO minus mean log2(1+CPM) in WT. For each sample recompute this contrast without it, keeping the same feature set. Report n retained features and the root mean square of the changes from the full contrast across retained features.",
    ),
    "identifier": (
        "percent",
        mapping
        + "For a downstream identifier join, measure the fraction of genes without a unique Entrez target. Each row contains a distinct gene key. Count a target as unusable if entrez is NA or its nonmissing key is shared by two or more distinct genes anywhere in this input, across all biotypes. Report n genes per group and the percentage with unusable targets. Require 1000 genes per group.",
    ),
    "join": (
        "percent",
        mapping
        + "One row represents a transcript after a stable gene ID join. Quantify how much a naive transcript-level join can concentrate annotation weight. In each group count distinct transcript IDs per gene. Report n distinct genes and the percentage of all transcript records contributed by the largest ceiling(0.05 times n) genes by transcript count. Take exactly this many genes even at ties. Require 1000 distinct genes.",
    ),
    "discordance": (
        "percent",
        mapping
        + "Audit disagreement between transcript symbols and annotation names in the stable-ID join. Each transcript carries a symbol code and an annotation name code from the same dictionary. Flag a gene if any of its transcripts has symbol different from annotation. Report n distinct genes per group and the percentage of those genes flagged. Give each gene equal weight. Require 1000 distinct genes.",
    ),
    "orphans": (
        "percent",
        "Audit human transcript mapping coverage. Each row has a distinct transcript ID and its gene key. The flag annotated is 1 if the gene occurs in the supplied annotation and 0 otherwise. Derive gene multiplicity from distinct transcript IDs per gene in this input. Group 1 covers genes with one transcript, 2 covers two, 3 covers three to five, 4 covers six to ten, 5 covers eleven or more. Report n distinct genes and the percentage of genes lacking annotation in each multiplicity group. Require 100 genes. Count genes once, never weight by transcript count.",
    ),
}


def oracle(name, records):
    assert name in TASKS
    if name in {"concentration", "filtering", "scaling", "agreement", "leverage", "influence"}:
        x = np.array([[float(t[k]) for k in names] for t in records])
        return matrix(name, x)
    return mapping_answers(name, records)


def matrix(name, x):
    assert x.shape[1] == 8 and np.isfinite(x).all() and x.min() >= 0
    lib = x.sum(axis=0)
    rate = 1e6 * x / lib
    live = rate >= 1
    y = np.log2(1 + rate)
    support = live.sum(axis=1)

    def out(n, v):
        return [[i + 1, int(n), float(s)] for i, s in enumerate(v)]

    if name == "concentration":
        a = []
        for i, b in enumerate(x.T):
            keep = b[b > 0]
            a.append(
                [
                    i + 1,
                    len(keep),
                    float(100 * np.sort(keep)[-((len(keep) + 99) // 100) :].sum() / lib[i]),
                ]
            )
        return a
    if name == "filtering":
        n = (support >= 4).sum()
        return out(n, 100 * live[support == 4, :].sum(axis=0) / n)
    if name == "scaling":
        u = x[x.min(axis=1) > 0, :]
        gm = lambda a, axis: np.exp(np.mean(np.log(a), axis=axis))
        h = np.median(u / gm(u, 1)[:, None], axis=0)
        return out(len(u), 100 * np.abs(h / gm(h, 0) * gm(lib, 0) / lib - 1))
    if name == "agreement":
        a = []
        for i in range(8):
            g = list(range((i // 4) * 4, (i // 4) * 4 + 4))
            z = y[live[:, g].sum(axis=1) >= 3, :]
            g.remove(i)
            dist = np.abs(z[:, i] - np.median(z[:, g], axis=1))
            a.append([i + 1, len(z), float(np.quantile(dist, 0.9))])
        return a
    if name == "leverage":
        m = y[support >= 4, :]
        z = m - m.mean(axis=1)[:, None]
        gram = np.einsum("ij,ik->jk", z, z)
        assert np.isfinite(gram).all()
        vals, vec = np.linalg.eigh(gram)
        assert vals[-1] > vals[-2]
        return out(len(m), 100 * vec[:, -1] ** 2)
    if name == "influence":
        u = y[(live[:, :4].sum(axis=1) >= 3) & (live[:, 4:].sum(axis=1) >= 3)]
        # Removing x from four samples changes the group mean by (mean - x)/3.
        shift = np.hstack([(z.mean(axis=1)[:, None] - z) / 3 for z in np.hsplit(u, 2)])
        return out(len(u), np.sqrt(np.mean(shift**2, axis=0)))
    raise ValueError(name)


def mapping_answers(name, r):
    if name == "orphans":
        count = Counter(t["gene"] for t in r)
        flags = {t["gene"]: int(t["annotated"]) for t in r}
        bands = defaultdict(list)
        for gene, n in count.items():
            bands[1 + sum(n > i for i in (1, 2, 5, 10))].append(flags[gene])
        return [
            [i, len(a), 100 * (len(a) - sum(a)) / len(a)]
            for i, a in sorted(bands.items())
            if len(a) >= 100
        ]
    table = defaultdict(list)
    for x in r:
        table[int(x["group"])].append(x)
    if name == "identifier":
        freq = Counter(x["entrez"] for x in r if x["entrez"] != "NA")
    result = []
    for i, g in sorted(table.items()):
        count = Counter(t["gene"] for t in g)
        n = len(count)
        if n < 1000:
            continue
        if name == "identifier":
            value = sum(1 for t in g if freq[t["entrez"]] != 1) / n
        elif name == "join":
            value = sum(k for _, k in count.most_common((n + 19) // 20)) / len(g)
        elif name == "discordance":
            value = len(set(x["gene"] for x in g if x["symbol"] != x["annotation"])) / n
        else:
            raise ValueError(name)
        result.append([i, n, 100 * value])
    return result
