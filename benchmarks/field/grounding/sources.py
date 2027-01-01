"""Third literature cohort. Reconstruct each input from pinned original table headers."""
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
    "discordance", 11412897,
    Tab1="|0.1 µM Baicalin|1 µM Baicalin|5 µM Baicalin|\n"
         "Description|NES|p-value|p.adjust|NES|p-value|p.adjust|NES|p-value|p.adjust|sum NES",
)
def discordance(rows):
    for table, i, r in rows:
        assert len(r) == 11 and r[0]
        for dose, j in enumerate((1, 4, 7), 1):
            yield table, i, dict(group=dose, pathway=i, nes=r[j], adjusted=r[j+2], printed=r[10])


@article(
    "balance", 10337180,
    Tab3="Direction|APOE4 carriers|APOE4 non-carriers\n"
         "GO identifier (Ontology)|Description|pFDR-value|Normalised enrichment score|"
         "GO identifier (Ontology)|Description|pFDR-value|Normalised enrichment score",
)
def balance(rows):
    for t, i, r in rows:
        if i == 11:
            assert len(r) == 3 and all("Amyloid" in c for c in r[1:])
            continue
        if len(r) == 9:
            direction = {"Up": 1, "Down": -1}[r[0]]
        assert len(r) in (8, 9)
        for side, start in enumerate((-8, -4), 1):
            if r[start] == "-":
                assert all(r[j] == "-" for j in range(start, start+4))
                continue
            fdr = r[start+2].replace(" × 10−", "e-")
            nes = r[start+3].replace("− ", "-")
            assert float(nes) * direction > 0 and 0 < float(fdr) < 1
            yield t, i, dict(group=1 if i < 11 else 2, side=side, fdr=fdr, nes=nes)


@article("rankspread", 11945307,
         tbl4="||||EnrichDO|ORA*|DOSE\nDOID|DOTerm|Level|geneRatio|P|Rank|P|Rank|P|Rank")
def rankspread(rows):
    for t, i, r in rows:
        assert len(r) == 10 and r[0].startswith("DOID:")
        hits, size = map(int, r[3].replace(",", "").split("/"))
        level = int(r[2])
        yield t, i, dict(group=1 if level < 5 else 2 if level == 5 else 3,
                         term=int(r[0][5:]), level=level, hits=hits, size=size,
                         weighted=r[5], ora=r[7], dose=r[9])


@article("residual", 10452113, **{
    "biomolecules-13-01163-t002": "Gene|Fold ChangeCTRL vs. MPP+|q-ValueCTRL vs. MPP+|"
                                    "Fold ChangeMPP+vs. CBN 10 μM + MPP+|q-ValueMPP+ vs. CBN 10 μM + MPP+"
})
def residual(rows):
    for t, i, (gene, before, q1, after, q2) in rows:
        assert (before == "-") == (q1 == "-") and (after == "-") == (q2 == "-")
        if before == "-":
            continue  # no initial magnitude with which to assign a band
        first = float(before.replace("−", "-"))
        yield t, i, dict(group=1 if abs(first) < 1 else 2, gene=i, baseline=first,
                         follow="" if after == "-" else after.replace("−", "-"),
                         q_first=q1.replace(" × 10−", "e-"))


@article("consensus", 10104472,
         T1="|Ensembl ID|Symbol|Chr|SCZ|pLI|MAGMA|H-MAGMA adult|H-MAGMA fetal|DEGs|DMGs|Hits/total (ratio)|P value")
def consensus(rows):
    for t, i, r in rows:
        if len(r) == 13:
            period = {"Perinatal consensus": 1, "Postnatal consensus": 2}[r.pop(0)]
        assert len(r) == 12 and r[0].startswith("ENSG")
        hits, total = map(int, r[-2].split()[0].split("/"))
        assert hits <= total
        yield t, i, dict(group=period, gene=i, hits=hits, total=total,
                         rounded=r[-2].split()[1].strip("()"),
                         adult=r[6].replace("−", "-"), fetal=r[7].replace("−", "-"))


@article("winter", 12658614, **{
    "ece372507-tbl-0001": "Function a|Gene name|LOC ID|Symbol|Log2fold‐change|Adjusted p|Comparison"
})
def winter(rows):
    for t, i, r in rows:
        locus = next(j for j, c in enumerate(r) if c.startswith("LOC"))
        if r[-1] in ("Cold vs. Moderate", "Warm vs. Moderate", "Warm vs. Cold"):
            group = ("Cold vs. Moderate", "Warm vs. Moderate", "Warm vs. Cold").index(r[-1]) + 1
        else:
            assert not any(r[locus+4:])
        yield t, i, dict(group=group, locus=int(r[locus][3:]),
                         change=r[locus+2].replace("−", "-"), adj=r[locus+3].replace("‐", "-"))


@article("opposition", 10075301, **{
    f"cnr21777-tbl-{j:04d}": "Pathway ID|Number of genes|Direction|Adj. p value|Category name"
    for j in (4, 6, 8, 10, 12)
})
def opposition(rows):
    for t, i, (path, genes, direction, p, cat) in rows:
        assert re.fullmatch("GO:[0-9]+|hsa[0-9]+", path)
        yield t, i, dict(group=int(t[-2:])//2-1, namespace=1 if path.startswith("GO") else 2,
                         pathway=int(path[3:]), genes=genes, direction={"Up": 1, "Down": -1}[direction])


@article("movement", 12590911,
         Tab4="SN|GO ID|GO Term Description|GO Source|Genes of GO Term Present in Data|Adjust p-value")
def movement(rows):
    for t, i, (sn, id_, label, domain, genes, adj) in rows:
        assert int(sn.rstrip(".")) == i and id_.startswith("GO:")
        yield t, i, dict(group={"BP": 1, "MF": 2, "CC": 3}[domain], position=i, genes=genes, adj=adj)


@article("crosswalk", 11266335,
         Tab2="Ontology|Description|Pvalue|Count|GeneID",
         Tab3="Ontology|Description|Pvalue|Count|Gene ID")
def crosswalk(rows):
    genes = {}
    for t, i, r in rows:
        if len(r) == 5:
            source = {"GO-BP": 1, "KEGG": 2}[r[0]]
        symbols = r[-1].split("/")
        assert len(symbols) == int(r[-2]) == len(set(symbols))
        for symbol in symbols:
            assert symbol.strip() == symbol and symbol
            yield t, i, dict(group=int(t[-1])-1, source=source, term=i,
                             gene=genes.setdefault(symbol, len(genes)+1))


@article("pressure", 10740163,
         T3="5 MPa vs Control\n|ID|Description|No. genes|Adjusted p value")
def pressure(rows):
    load = 1
    for t, i, r in rows:
        if i == 21:
            assert r == ["50 MPa vs Control"]
            load = 2
            continue
        if i == 22:
            assert r == ["", "ID", "Description", "No. genes", "Adjusted p value"]
            continue
        if len(r) == 5:
            direction = {"Top 10 upregulated GOBP": 1, "Top 10 downregulated GOBP": -1}[r[0]]
        assert r[-4].startswith("GO:") and float(r[-1]) > 0
        yield t, i, dict(group=load, direction=direction, process=int(r[-4][3:]),
                         genes=int(r[-2]), adjusted=r[-1])
