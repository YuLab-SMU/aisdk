"""Rebuild numeric study inputs from original JATS tables. No generated observations."""

import hashlib, csv, json
from lxml import etree as et

ids = dict(
    signed=(11292577, ["jcmm18574-tbl-0003"]),
    penalty=(10445950, ["T4"]),
    symmetry=(11088341, ["tbl1", "tbl2"]),
    ratios=(10412519, ["Tab3"]),
    reuse=(10913724, ["t0002"]),
    periods=(10734178, ["Tab4"]),
    turnover=(9935726, ["Tab2"]),
    leading=(12416748, ["pone.0331582.t00" + str(i) for i in range(1, 5)]),
    celltype=(10449487, ["T3"]),
    background=(10782912, ["TB3"]),
)


def text(n):
    return " ".join("".join(n.itertext()).split()) if n is not None else ""


# The selected XML versions are positional. The two header rows in the
# signed table, empty stub headings and footnote markers are significant.
HEADERS = {
    "ratios": ["Cluster|ONTOLOGY|ID|Description|GeneRatio|BgRatio|p. adjust|Count"],
    "penalty": ["ID|setSize|NES|pvalue|FDR"],
    "symmetry": ["|ID|Description|NES|p.adjust"],
    "turnover": ["|Pathway ID|Pathway description|Adjusted p|Gene count"],
    "leading": ["Pathway|Set Size|NES|P-value|P-adjust|Q-value|Core Gene Names"],
    "periods": ["Time-perioda|Term|Number of unique genesb|Total number of genesc|P-value|FDR"],
    "celltype": ["GSEA pathway|FDR|NES|Cell type"],
    "background": ["ONTOLOGY|Description|GeneRatio|BgRatio|p.adjust"],
    "reuse": ["ID|Description|P value|FDR|Gene ID|Gene count"],
    "signed": ["GO:", "ONTOLOGY|ID|Description|NES|p‐value|p adjust"],
}


def require_table(doc, case, key):
    pmc, tables = ids[case]
    article = doc.findall('.//article-meta/article-id[@pub-id-type="pmcid"]')
    if len(article) != 1 or text(article[0]) != f"PMC{pmc}" or key not in tables:
        raise ValueError(f"Wrong paper or table for {case}/{key}")
    matches = doc.findall('.//table-wrap[@id="' + key + '"]')
    if len(matches) != 1:
        raise ValueError(f"Expected a single table for {case}/{key}")
    table = matches[0]
    headings = [[text(c) for c in r] for r in table.findall(".//thead/tr")]
    if headings != [row.split("|") for row in HEADERS[case]]:
        raise ValueError(f"Unexpected columns for {case}/{key}: {headings}")
    return table


def materialize(folder, out):
    manifest = {}
    for case, (pmc, table_ids) in ids.items():
        raw = (folder / f"PMC{pmc}.xml").read_bytes()
        doc = et.fromstring(
            raw, et.XMLParser(load_dtd=False, no_network=True, resolve_entities=False)
        )
        get = lambda key: text(doc.find(".//" + key))
        pmid = get('article-id[@pub-id-type="pmid"]')
        doi = get('article-id[@pub-id-type="doi"]')
        assert pmid and doi and "creativecommons.org/licenses/by/4.0" in raw.decode()[:28000]
        assert "clusterprofiler" in raw.decode().lower()
        meta = dict(
            pmc=pmc,
            pmid=pmid,
            doi=doi,
            title=get("article-title"),
            author=get("contrib/name/surname"),
            journal=get("journal-title"),
            xml_sha256=hashlib.sha256(raw).hexdigest(),
            license="https://creativecommons.org/licenses/by/4.0/",
            tables=[],
            row_keys=[],
        )
        manifest[case] = meta
        values = []
        symbols = {}
        terms = {}

        def code(seq, k):
            return seq.index(k) + 1

        def term(v):
            return terms.setdefault(v, len(terms) + 1)

        def genes(s):
            keys = [v.strip() for v in s.split("/")]
            assert all(keys)
            return "|".join(str(symbols.setdefault(k, len(symbols) + 1)) for k in keys)

        for num, key in enumerate(table_ids, 1):
            tab = require_table(doc, case, key)
            rows = tab.findall(".//tbody/tr")
            meta["tables"].append(dict(id=key, label=text(tab.find("label")), total=len(rows)))
            grp = None
            for row, tr in enumerate(rows, 1):
                cells = [text(c).translate(str.maketrans("−‐–", "---")) for c in tr.findall("td")]
                ont = ["BP", "CC", "MF"]
                if case == "signed":
                    a, b, _, score, p, q = cells
                    val = dict(
                        group=code(ont, a), term=term(b), nes=float(score), adjusted=float(q)
                    )
                elif case == "penalty":
                    b, size, nes, p, q = cells
                    val = dict(
                        group=code(["KEGG", "REACTOME", "WP"], b.split("_")[0]),
                        term=term(b),
                        size=int(size),
                        nominal=float(p),
                        fdr=float(q),
                    )
                elif case == "symmetry":
                    if len(cells) == 5:
                        grp = code(["Biological processes", "Molecular functions"], cells[0])
                    b, _, nes, q = cells[-4:]
                    val = dict(group=grp, term=term(b), nes=float(nes), adjusted=float(q))
                elif case == "ratios":
                    cell, a, b, _, query, bg, adj, count = cells
                    h, n = map(int, query.split("/"))
                    val = dict(
                        group=code(ont, a),
                        cell=code(["Macrophage", "Monocyte"], cell),
                        term=term(b),
                        hits=h,
                        query_size=n,
                        printed=int(count),
                    )
                elif case == "reuse":
                    b, _, p, q, g, numg = cells
                    count = int(numg)
                    assert len(set(g.split("/"))) == count
                    val = dict(
                        group=1 + (count >= 3) + (count >= 6),
                        term=term(b),
                        genes=genes(g),
                        reported=count,
                    )
                elif case == "periods":
                    if len(cells) == 6 and cells[0].startswith("HS time-period"):
                        grp = int(cells[0][-1])
                    b, _, _, p, q = cells[-5:]
                    if not b:
                        assert row == 2 and not p and not q
                        continue
                    val = dict(
                        group=grp,
                        term=term(b.split(":")[0]),
                        nominal_bound=float(p.lstrip("< ")),
                        below=int(p.startswith("<")),
                        fdr=float(q),
                    )
                elif case == "turnover":
                    if len(cells) == 5:
                        grp = code(
                            ["T0 vs T60", "T0 vs T90", "T0 vs T240", "T0vsReStressed"], cells[0]
                        )
                    b, _, p, count = cells[-4:]
                    val = dict(group=grp, term=term(b), adjusted=float(p), hits=int(count))
                elif case == "leading":
                    b, size, nes, p, q, f, g = cells
                    val = dict(
                        group=num, term=term(b), size=int(size), nes=float(nes), genes=genes(g)
                    )
                elif case == "celltype":
                    b, q, nes, cell = cells
                    val = dict(
                        group=code("Astro Endo ExN InN mOL Micro OPC Peri SMC1 SMC2".split(), cell),
                        term=term(b),
                        nes=float(nes),
                        fdr=float(q),
                    )
                elif case == "background":
                    a, b, query, bg, adj = cells
                    k, n = map(int, query.split("/"))
                    m, N = map(int, bg.split("/"))
                    val = dict(
                        group=code(ont, a), term=term(b), hits=k, query_size=n, bg_hits=m, bg_size=N
                    )
                assert val["group"] and all(v is not None for v in val.values())
                values.append(val)
                meta["row_keys"].append([key, row])
        path = out / (case + ".csv")
        with path.open("w", newline="") as f:
            w = csv.DictWriter(f, fieldnames=list(values[0]))
            w.writeheader()
            w.writerows(values)
        meta["input_sha256"] = hashlib.sha256(path.read_bytes()).hexdigest()
        meta["rows"] = len(values)
    (out / "provenance.json").write_text(json.dumps(manifest, indent=2, ensure_ascii=False))
