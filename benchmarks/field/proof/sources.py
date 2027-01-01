"""Fourth literature cohort. Reconstruct each input from pinned original table headers."""

import re
from replication.sources import materialize as project

CASES = {}


def article(name, pmc, **headers):
    def register(read):
        CASES[name] = (pmc, headers, read)
        return read

    return register


def materialize(folder, out):
    project(folder, out, cases=CASES)


@article(
    "overlap",
    11845281,
    **{
        "vbaf023-T2": "getENRICH|ShinyGO\n#|Pathway|Fold Enrichment|P-value|Adjusted P-value|#|FDR|Fold enrichment"
    }
)
def overlap(rows):
    for k, i, (a, _, x, _, _, b, _, y) in rows:
        assert (a == "*") == (x == "")
        yield k, i, dict(
            group=1 if int(b) <= 10 else 2,
            a_rank="" if a == "*" else a,
            b_rank=b,
            fold_a=x,
            fold_b=y,
        )


@article("influence", 11579924, T1="Group|Analysis|Pathway|Count|Strength|fdr")
def influence(rows):
    source = {"KEGG": 1, "DISEASES": 2, "Monarch": 3, "Annotated Keywords (Uniprot)": 4}
    for k, i, x in rows:
        if len(x) == 6:
            if i != 1:
                assert i == 18 and x[0].startswith("Largest cluster")
                break
            x = x[1:]
        if len(x) == 5:
            label = source[x[0]]
        hits, size = map(int, x[-3].split(" of "))
        yield k, i, dict(group=label, hits=hits, annotated=size, strength=x[-2])


@article(
    "directions",
    11257295,
    **{
        "pone.0307169.t002": "|Comparison|Total # enriched GO terms|Category|GO term ID|Description|Gene Ratio|p-adjusted|# Upregulated Genes|# Downregulated Genes",
        "pone.0307169.t003": "|Comparison|Total # enriched KEGG pathways|KEGG pathway ID|Description|Gene Ratio|p-adjusted|# Upregulated Genes|# Downregulated Genes",
    }
)
def directions(rows):
    comparisons = {}
    for k, i, x in rows:
        db = 1 if k.endswith("002") else 2
        prefix = x[: -(8 - db)]
        if len(prefix) == 3:
            group = {"Rearing condition": 1, "Temperature treatment": 2}[prefix[0]]
        if prefix:
            label = prefix[-2]
            pair = comparisons.setdefault(label, len(comparisons) + 1)
        if x[-1] == "-":
            assert prefix[-1] == "0"
            continue
        up, down = map(int, x[-2:])
        assert up + down == int(x[-4].split("/")[0])
        yield k, i, dict(group=group, contrast=pair, db=db, up=up, down=down)
    assert len(comparisons) == 8


@article(
    "universe",
    10012699,
    Tab1="ID|Description|Set size|Enrichment core|NES|Rank",
    Tab3="ID|Description|GeneRatio|BgRatio|p.adjust|Gene ID",
)
def universe(rows):
    # Preserve BOTH source locations, including the missing counterpart.
    lookup = {r[0]: i for k, i, r in rows if k == "Tab1"}
    assert len(lookup) == 29
    for k, i, r in rows:
        if r[0] not in lookup:
            continue
        if k == "Tab1":
            yield k, i, dict(
                group=1 if int(r[2]) < 125 else 2,
                term=lookup[r[0]],
                side=1,
                size=int(r[2]),
            )
        else:
            a = next(t for h, j, t in rows if h == "Tab1" and j == lookup[r[0]])
            yield k, i, dict(
                group=1 if int(a[2]) < 125 else 2,
                term=lookup[r[0]],
                side=2,
                size=int(r[3].split("/")[0]),
            )


@article(
    "scales",
    10838447,
    Tab1="Genes|(1) pctControl*|(2) pctCL-LPM*|Protein name|Function",
)
def scales(rows):
    group = 0
    for k, i, r in rows:
        if len(r) == 1:
            group += 1
            continue
        assert (r[1] == "ns") == (r[2] == "ns")
        yield k, i, dict(
            group=group,
            first="" if r[1] == "ns" else r[1],
            second="" if r[2] == "ns" else r[2],
        )
    assert group == 5


@article(
    "frontier",
    12158998,
    T2="Order|Number|Biological function|P value|Number of genes",
    T3="Order|Number|Biological function|P value|Number of genes",
)
def frontier(rows):
    for k, i, (order, _, _, p, count) in rows:
        assert int(order) == i
        yield k, i, dict(group=int(k[-1]) - 1, position=order, p=p, hits=count)


@article(
    "recapture",
    11145833,
    Tab1="Periods|GO Terms|Count|Gene",
    Tab3="Periods|GO Terms|Count|Gene",
)
def recapture(rows):
    labels = {}
    for k, i, (period, term, count, genes) in rows:
        if period:
            group = int(period[1:])
            start = i
        else:
            assert k == prev and not count
        prev = k
        for name in (g.strip() for g in genes.split(",")):
            if name:
                gene = labels.setdefault(name, len(labels) + 1)
                yield k, i, dict(group=group, layer=int(k[-1]), term=start, gene=gene)


@article(
    "precision",
    9875389,
    Tab3="ID|Description|Gene Ratio|Bg Ratio|p.adjust|FDR|Rich Factor a",
)
def precision(rows):
    for k, i, (_, _, a, b, p, _, ratio) in rows:
        assert (
            a.endswith("/155")
            and b.endswith("/8108")
            and re.fullmatch(r"0\.\d{3}", ratio)
        )
        yield k, i, dict(
            group=1 if p.startswith("<") else 2,
            hits=a.split("/")[0],
            members=b.split("/")[0],
            printed=ratio,
        )


@article(
    "turnover",
    10809458,
    Tab5="GEO accession|ID|Description|enrichmentScore|pvalue|qvalues",
)
def turnover(rows):
    terms = {}
    for k, i, r in rows:
        if len(r) == 6:
            study = {"GSE55235": 1, "GSE55457": 2}[r[0]]
        _, name, score, _, _ = r[-5:]
        assert float(score) != 0
        key = terms.setdefault(r[-5], len(terms) + 1)
        yield k, i, dict(
            group=1 if float(score) > 0 else 2, study=study, term=key, score=score
        )


@article(
    "burden",
    11203449,
    **{"insects-15-00407-t004": "Regulation|ID|Descrption|Q Value|Ratio"}
)
def burden(rows):
    for k, i, (direction, pathway, _, _, ratio) in rows:
        a, b = map(int, ratio.split("/"))
        assert 0 < a < b
        yield k, i, dict(
            group={"up": 1, "down": 2}[direction], term=int(pathway[2:]), hits=a, size=b
        )
