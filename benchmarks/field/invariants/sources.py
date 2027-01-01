"""Sixth literature cohort (10 brand-new CC BY 4.0 articles). Reconstruct each input from pinned JATS headers."""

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


def _num(s):
    s = s.replace("−", "-").replace("–", "-").strip()
    s = re.sub(r"\s*\*+$", "", s)
    s = re.sub(r"\s*[×x]\s*10\s*", "e", s)
    return float(s)


@article(
    "concentration",
    13606430,
    **{
        "genes-17-01036-t002": "Group|Metabolite|Phenotype|Correlation|p_Value",
        "genes-17-01036-t003": "Group|Gene|Phenotype|Correlation|p_Value",
    },
)
def concentration(rows):
    contrasts, traits = {}, {}
    for t, i, (grp, _, pheno, corr, pval) in rows:
        p = _num(pval)
        r = _num(corr)
        assert 0 < p < 1 and -1 <= r <= 1 and r != 0
        yield t, i, dict(
            group=1 if t.endswith("t002") else 2,
            contrast=contrasts.setdefault(grp, len(contrasts) + 1),
            trait=traits.setdefault(pheno, len(traits) + 1),
            corr=r,
            p=p,
        )


@article(
    "overlap",
    13604568,
    **{
        "biomedicines-14-01898-t003": "Hallmark of Cancer|Gene of Protein|GO Identifier|GO ID|Description",
        "biomedicines-14-01898-t007": "Hallmark of Cancer|DEGs|GO Identifier|GO ID|Description",
    },
)
def overlap(rows):
    core = {
        "SUSTAINING PROLIFERATIVE SIGNALING",
        "EVADING GROWTH SUPPRESSOR",
        "ENABLING REPLICATIVE IMMORTALITY",
    }
    terms = {}
    cur = None
    for t, i, line in rows:
        if len(line) == 5:
            cur = line[0].upper()
        assert cur is not None
        go_id = line[-2]
        assert go_id.startswith("GO:")
        yield t, i, dict(
            group=1 if cur in core else 2,
            listing=1 if t.endswith("t003") else 2,
            term=terms.setdefault(go_id, len(terms) + 1),
            position=i,
        )


@article("jaccard", 13859968, **{"ijms-27-10518-t002": "GO ID|Term Name|GeneRatio|FDR"})
def jaccard(rows):
    terms, genes = {}, {}
    assert len(rows) % 2 == 0
    for idx in range(0, len(rows), 2):
        t, i, header_row = rows[idx]
        _, _, gene_row = rows[idx + 1]
        assert len(header_row) == 4 and len(gene_row) == 1
        go_id, _, ratio, _ = header_row
        hits = int(ratio.split("/")[0])
        symbols = [s.strip() for s in gene_row[0].split("/") if s.strip()]
        assert len(symbols) == hits and len(set(symbols)) == hits
        tkey = terms.setdefault(go_id, len(terms) + 1)
        grp = 1 if hits <= 10 else 2
        for slot, sym in enumerate(symbols, 1):
            yield t, i, dict(
                group=grp,
                term=tkey,
                slot=slot,
                member=genes.setdefault(sym, len(genes) + 1),
            )


@article("polyp", 13566703, **{"ijms-27-07946-t001": "Gene|log2FC|FDR|Biological Implication"})
def polyp(rows):
    for t, i, line in rows:
        if len(line) != 4:
            continue
        fc = _num(line[1])
        fdr = _num(line[2])
        assert fc != 0 and 0 < fdr < 1
        yield t, i, dict(group=1 if fc < 0 else 2, log2fc=fc, fdr=fdr)


@article("lineage", 13802342, **{"genes-17-01476-t003": "Pathway|Pathway Name|β (Pooled)|FDR|β (Core)|β (Tyl)"})
def lineage(rows):
    for t, i, (_, _, pooled, fdr, core, tyl) in rows:
        p, f, c, ty = _num(pooled), _num(fdr), _num(core), _num(tyl)
        assert 0 < f < 1 and c != 0 and ty != 0
        yield t, i, dict(group=1 if f < 0.04 else 2, fdr=f, pooled=p, core=c, tyl=ty)


@article(
    "rescue",
    13800846,
    **{
        "biomedicines-14-02686-t002": "Gene Symbol|Protein Name|log2 FC(OGDR vs. Control)|log2 FC(OGDR + Mel vs. OGDR)|Adj. p-Value|Known (Predicted Function)"
    },
)
def rescue(rows):
    for t, i, (_, _, ogdr, mel, fdr, _) in rows:
        o, m, p = _num(ogdr), _num(mel), _num(fdr)
        assert o != 0 and m != 0 and 0 < p < 1
        yield t, i, dict(group=1 if o < 0 else 2, ogdr=o, mel=m, fdr=p)


@article(
    "infiltration",
    13799868,
    **{"biomedicines-14-02586-t002": "Immune Cell|TYR (R)|TYR (p)|HOXC10 (R)|HOXC10 (p)"},
)
def infiltration(rows):
    for t, i, (_, tr, tp, hr, hp) in rows:
        tyr_r, tyr_p, hox_r, hox_p = _num(tr), _num(tp), _num(hr), _num(hp)
        assert hox_r != 0 and 0 < tyr_p <= 1 and 0 < hox_p <= 1
        yield t, i, dict(
            group=1 if tyr_r < 0 else 2,
            tyr_r=tyr_r,
            tyr_p=tyr_p,
            hox_r=hox_r,
            hox_p=hox_p,
        )


@article(
    "flux",
    13804501,
    **{
        "genes-17-01393-t004": "Amino Acid|C. farmeri Flux|E. cloacae Flux|C. farmeri C-Yield|E. cloacae C-Yield"
    },
)
def flux(rows):
    for t, i, (_, cf, ef, cy, ey) in rows:
        c_f, e_f, c_y, e_y = _num(cf), _num(ef), _num(cy), _num(ey)
        assert c_f > 0 and e_f > 0 and c_y > 0 and e_y > 0
        yield t, i, dict(
            group=1 if c_y < 0.90 else 2,
            cf_flux=c_f,
            ec_flux=e_f,
            cf_yield=c_y,
            ec_yield=e_y,
        )


@article(
    "maize",
    13678870,
    Tab2="Trait name|QTL|Environment|Chra|LODb|Var(%)c|Addd|Peak (Mb)e|Support interval (Mb)e|Peak_Pos (cM)f",
)
def maize(rows):
    env_map = {"BLUP": 1, "2022TL": 2, "2024SY": 3}
    traits = {}
    cur = None
    for t, i, line in rows:
        if len(line) == 10:
            cur = line[0]
            rest = line[1:]
        else:
            assert len(line) == 9 and cur is not None
            rest = line
        env, ch, lod, var, add = rest[1], int(rest[2]), _num(rest[3]), _num(rest[4]), _num(rest[5])
        assert lod > 0 and var > 0
        yield t, i, dict(
            group=env_map[env],
            trait=traits.setdefault(cur, len(traits) + 1),
            chr=ch,
            lod=lod,
            var=var,
            add=add,
        )


@article(
    "cohorts",
    13404720,
    **{
        "biomedicines-14-01501-t002": "Gene Symbol|Gene Title|GSE5406 log2FC|GSE263297 log2FC|adj. p|Direction"
    },
)
def cohorts(rows):
    for t, i, (_, _, g1, g2, _, _) in rows:
        a, b = _num(g1), _num(g2)
        assert a != 0 and b != 0
        yield t, i, dict(
            group=1 if abs(a) < 1.25 else 2,
            position=i,
            gse1=a,
            gse2=b,
        )
