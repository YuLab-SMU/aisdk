"""Fifth literature cohort. Reconstruct each input from pinned original table headers."""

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


@article("center", 10209254, Tab1="Protein name|Protein description|F vs L adj. P-value*|F-centPE**|Putative function")
def center(rows):
    for t, i, (_, _, p, pe, _) in rows:
        assert 0 < float(p) <= .05 and float(pe)
        yield t, i, dict(group=1 if float(pe) < 0 else 2, centered=pe, adjusted=p)

corr = "Molecular pathway|TERT correlation coefficient|p_value|p_adj"
means = "Molecular pathway|Mean PAL (TERT-)|Mean PAL (TERT+)|p_value|p_adj"


@article("shortlist", 11163056, T4=corr, T5=corr, T6=means, T7=means)
def shortlist(rows):
    keys = {}
    for t, i, (path, *_) in rows:
        key = keys.setdefault(path, len(keys) + 1)
        yield t, i, dict(group=1 if t in ("T4", "T6") else 2,
                         listing=1 if t in ("T4", "T5") else 2, pathway=key, position=i)

@article("excess", 10341629, **{"ijms-24-10459-t007": "Pathway Name|Expected|Hits|p-Value|Impact"})
def excess(rows):
    for t, i, (_, e, h, _, w) in rows:
        assert float(e) > 0 and int(h) > 0
        yield t, i, dict(group=1 if float(e) < 1 else 2, expected=e, hits=h, impact=w)

@article("dispersion", 12419262, T4="ID|logFC|AveExpr|t|P-value|adj.P.val|B")
def dispersion(rows):
    for t, i, (_, f, _, stat, _, _, odds) in rows:
        f, stat, odds = [s.replace("−", "-") for s in (f, stat, odds)]
        assert float(f) * float(stat) > 0
        yield t, i, dict(group=1 if float(f) > 0 else 2, estimate=f, statistic=stat, logodds=odds)

@article("bands", 12292145, **{
    "biomedicines-13-01651-t002": "Gene|Chromosome Position|Adjusted p-Value|Log2FC|Correlation|Mutations in Alive (n = 495)|Mutations in Deceased (n = 127) [RF]"
})
def bands(rows):
    codes = {}
    for t, i, (_, loc, _, _, _, a, b) in rows:
        arm = re.fullmatch(r"(?:\d+|X)([pq])[\d.]+", loc)[1]
        count = re.fullmatch(r"(\d+)(?: \[\d+\])?", b)[1]
        yield t, i, dict(group=1 if arm == "p" else 2,
                         band=codes.setdefault(loc, len(codes) + 1), a=int(a), b=int(count))

@article("multiplier", 9935668, Tab4="Description|Set size|Enrichment score|NES|Adj. P")
def multiplier(rows):
    for t, i, (_, size, raw, norm, p) in rows:
        assert float(raw) > 0 and float(norm) > 0
        yield t, i, dict(group=1 if int(size) < 150 else 2, size=size, score=raw, normalized=norm, printed=p)

@article("opposite", 11084601, **{"ijms-25-04766-t002": "GO Term|Description of GO Term|Genes|Up|Down"})
def opposite(rows):
    for t, i, (_, _, total, up, down) in rows:
        assert int(total) == int(up) + int(down)
        yield t, i, dict(group=1 if int(total) <= 5 else 2, members=total, up=up, down=down)

@article("temporal", 11200590, **{"animals-14-01770-t002": "Sample Pair|Class|Annotation|GO ID|p-Values"})
def temporal(rows):
    stages, ids = {}, {}
    for t, i, line in rows:
        if len(line) == 5:
            group = stages.setdefault(line[0], len(stages) + 1)
        if len(line) >= 4:
            cl = {"BP": 1, "CC": 2, "MF": 3}[line[-4]]
        p = float(line[-1].replace(" × 10−", "e-"))
        assert 0 < p < 1
        yield t, i, dict(group=group, branch=cl, term=ids.setdefault(line[-2], len(ids)+1), p=p)

go = "ID|GO Term|Genes|Adj. p-Value"


@article("redundancy", 11721392, **{"ijms-26-00338-t002": go, "ijms-26-00338-t003": go})
def redundancy(rows):
    terms, genes = {}, {}
    for table, i, (term, _, symbols, _) in rows:
        names = [s.strip() for s in symbols.split(",")]
        assert all(names) and len(set(names)) == len(names)
        for j, symbol in enumerate(names, 1):
            yield table, i, dict(group=int(table[-1])-1, entry=i, slot=j,
                                 term=terms.setdefault(term, len(terms)+1),
                                 member=genes.setdefault(symbol, len(genes)+1))

@article("pooling", 10618427, tbl1="Gene|Control Mean|Treatment Mean|logFC|p Value")
def pooling(rows):
    for t, i, (_, a, b, logfc, _) in rows:
        assert min(float(a), float(b)) > 0
        yield t, i, dict(group=1 if float(a) < 10 else 2, baseline=a,
                         comparison=b, printed=logfc.replace("−", "-"))
