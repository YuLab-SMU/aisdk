"""Read a single paper directly. No model, generated code or benchmark oracle."""

from pathlib import Path
from lxml import etree
from collections import Counter, defaultdict
import os, statistics as st, math
from itertools import combinations, product


def txt(x):
    return " ".join("".join(x.itertext()).split()) if x is not None else ""


def original(pmc):
    source = Path(os.environ["PAPER_XML"]) / ("PMC" + str(pmc) + ".xml")
    doc = etree.fromstring(
        source.read_bytes(),
        etree.XMLParser(no_network=True, load_dtd=False, resolve_entities=False),
    )
    if txt(doc.find('.//article-meta/article-id[@pub-id-type="pmcid"]')) != f"PMC{pmc}":
        raise ValueError(f"Unexpected manuscript in {source.name}")
    return doc


def body(d, key):
    table = d.find('.//table-wrap[@id="' + key + '"]')
    assert table is not None
    entries = [
        [txt(cell).replace("−", "-") for cell in row.findall("td")]
        for row in table.findall(".//tbody/tr")
    ]
    return entries


def headers(d, key):
    table = d.find('.//table-wrap[@id="' + key + '"]')
    return ["|".join(txt(c) for c in r) for r in table.findall(".//thead/tr")]


def ratios():
    """Check both populations separately, then restrict to terms shared across them."""
    doc = original(10412519)
    assert headers(doc, "Tab3") == [
        "Cluster|ONTOLOGY|ID|Description|GeneRatio|BgRatio|p. adjust|Count"
    ]
    indexed = {}
    for pos, (cell, ontology, go, label, ratio, bg, adjusted, count) in enumerate(
        body(doc, "Tab3"), 1
    ):
        key = (cell, ontology, go)
        assert key not in indexed
        hits, query = map(int, ratio.split("/"))
        assert 0 < hits <= query and int(count) > 0
        indexed[key] = (pos, hits, int(count))
    a, b = "Macrophage", "Monocyte"
    print("Cell, ontology, GO together", len(indexed), "GO alone", len({k[2] for k in indexed}))
    for ont in ["BP", "CC", "MF"]:
        ids = lambda cell: {g for c, o, g in indexed if c == cell and o == ont}
        paired = ids(a) & ids(b)
        for cell in [a, b]:
            score = {}
            for go in sorted(ids(cell)):
                pos, num, printed = indexed[cell, ont, go]
                score[go] = abs(printed - num) / num
            print(
                ont,
                cell,
                "different",
                sum(x > 0 for x in score.values()),
                "of",
                len(score),
                "mean %",
                100 * st.mean(score.values()),
                "shared",
                len(paired),
                "matched mean %",
                100 * st.mean(score[g] for g in paired) if paired else None,
            )
        if paired:
            g = sorted(paired)[0]
            print(g, "(body row, hits, Count)", indexed[a, ont, g], indexed[b, ont, g])


def penalty():
    """Separate the GSEA threshold from the adjacent over-representation method."""
    doc = original(10445950)
    assert headers(doc, "T4") == ["ID|setSize|NES|pvalue|FDR"]
    ps = [txt(x) for x in doc.findall(".//body//p")]
    assert any("c2.v7.2.symbols.gmt" in x and "0.25" in x for x in ps)
    assert any("DEMRGs" in x and "0.05" in x and "clusterProfiler" in x for x in ps)
    books = defaultdict(list)
    for i, (name, size, nes, p, fdr) in enumerate(body(doc, "T4"), 1):
        books[name.split("_")[0]].append((float(nes), float(p), float(fdr)))
        if i in (8, 15, 19, 42):
            print(i, name, "NES", nes, "FDR", float(fdr))
    for lib, records in books.items():
        print(
            lib,
            len(records),
            "nominal < .05",
            sum(p < 0.05 for _, p, _ in records),
            "FDR < .05",
            sum(q < 0.05 for _, _, q in records),
            "FDR < .25",
            sum(q < 0.25 for _, _, q in records),
            "positive NES",
            sum(nes > 0 for nes, _, _ in records),
        )


def symmetry():
    """Count strict wins and exact ties separately at the printed precision."""
    from decimal import Decimal

    doc = original(11088341)
    sides = []
    for key, sign in [("tbl1", 1), ("tbl2", -1)]:
        assert headers(doc, key) == ["|ID|Description|NES|p.adjust"]
        series = defaultdict(list)
        for i, row in enumerate(body(doc, key), 1):
            if len(row) == 5:
                tag = row[0]
            identifier, _, value, _ = row[-4:]
            v = Decimal(value.replace("−", "-")) * sign
            assert v > 0
            series[tag].append((v, i, identifier))
        sides.append(series)
    for tag, pos in sides[0].items():
        neg = sides[1][tag]
        ties = [(x, y) for x, y in product(pos, neg) if x[0] == y[0]]
        wins = sum(x[0] > y[0] for x, y in product(pos, neg))
        pairs = len(pos) * len(neg)
        print(
            tag,
            "strict wins",
            wins,
            "pairs",
            pairs,
            "raw %",
            wins * 100 / pairs,
            "half-tie %",
            100 * (wins + len(ties) / 2) / pairs,
        )
        for x, y in ties:
            print("tables 1 / 2", x, y)


def turnover():
    """Audit a tempting shortcut: discard ineligible contrasts before looking for recurrence."""
    doc = original(9935726)
    assert headers(doc, "Tab2") == ["|Pathway ID|Pathway description|Adjusted p|Gene count"]
    counts = defaultdict(dict)
    for row in body(doc, "Tab2"):
        if len(row) == 5:
            group = row[0]
        key, desc, adj, n = row[-4:]
        assert key not in counts[group]
        counts[group][key] = int(n)
    reported = {k: r for k, r in counts.items() if len(r) >= 4}

    def recurring(sets):
        return {k for k, v in Counter(path for c in sets.values() for path in c).items() if v > 1}

    correct = recurring(counts)
    early = recurring(reported)
    print("full and early filter coincide on original rows", early == correct)
    for k, paths in counts.items():
        print(
            k,
            len(paths),
            "sasa04115",
            paths["sasa04115"],
            "recurrent hits",
            sum(v for label, v in paths.items() if label in correct),
            "of",
            sum(paths.values()),
        )
    # A real subset: retain the two early comparisons alone.
    a, b = list(counts)[:2]
    subset = {k: counts[k] for k in [a, b]}
    for scope in [subset, {b: counts[b]}]:
        found = recurring(scope)
        print(
            "early-window scope",
            list(scope),
            sorted(found),
            "T90 %",
            100 * sum(counts[b][i] for i in found) / sum(counts[b].values()),
        )


def leading():
    """Keep the four contrast-by-compartment blocks distinct. Test the actual counting level."""
    doc = original(12416748)
    offset = 0
    for i in range(1, 5):
        key = "pone.0331582.t00" + str(i)
        assert headers(doc, key) == [
            "Pathway|Set Size|NES|P-value|P-adjust|Q-value|Core Gene Names"
        ]
        table = body(doc, key)
        print(txt(doc.find('.//table-wrap[@id="' + key + '"]/caption')))
        genes = [r[-1].split("/") for r in table]
        size = sum(int(r[1]) for r in table)
        distinct = sum(len(set(v)) for v in genes)
        print(
            "all listed identifiers",
            sum(map(len, genes)),
            "within-row distinct",
            distinct,
            "global distinct",
            len(set.union(*map(set, genes))),
            "total sizes",
            size,
            "pooled %",
            100 * distinct / size,
            "equally weighted per-row %",
            100 * st.mean(len(set(v)) / int(x[1]) for x, v in zip(table, genes)),
        )
        for row in table:
            if row[0] == "KEGG_RIBOSOME":
                print(row[0], "NES", row[2])
        # Pure diagnostic. Duplicating one field must not change a set cardinality.
        doubled = [g + [g[0]] if (offset + k) % 2 == 0 else g for k, g in enumerate(genes)]
        assert sum(len(set(g)) for g in doubled) == distinct
        offset += len(genes)
        print("token counting after within-row repetition %", 100 * sum(map(len, doubled)) / size)


def periods():
    """Respect both the time windows in the footnote and precision qualifiers in the body."""
    doc = original(10734178)
    assert headers(doc, "Tab4") == [
        "Time-perioda|Term|Number of unique genesb|Total number of genesc|P-value|FDR"
    ]
    note = txt(doc.find('.//table-wrap[@id="Tab4"]//table-wrap-foot'))
    print(note.split("bNumber")[0][:260])
    grouped = defaultdict(list)
    for i, r in enumerate(body(doc, "Tab4"), 1):
        if r[0].startswith("HS time-period"):
            stage = r[0][-1]
        if i == 2:
            assert not any(r[-5:])
            continue
        p, q = r[-2:]
        if i in (19, 20, 21):
            print(i, r[-5], p, q)
        grouped[stage].append(((float(p.strip("< ")), not p.startswith("<")), float(q)))

    def ranks(v):
        return [1 + sum(t < x for t in v) + (v.count(x) - 1) / 2 for x in v]

    for stage, vals in grouped.items():
        print(stage, "terms", len(vals), "unique FDRs", len({q for _, q in vals}))
        if len(vals) < 4:
            continue
        for exact in (True, False):
            a = ranks([p if exact else p[0] for p, q in vals])
            b = ranks([q for p, q in vals])
            print(
                "bound respected",
                exact,
                "first ranks",
                a[:3],
                b[:3],
                "shift %",
                100 * st.mean(abs(i - j) for i, j in zip(a, b)) / (len(a) - 1),
            )


def celltype():
    """Which cell types change places if we ignore sharing across the published top threes?"""
    doc = original(10449487)
    assert headers(doc, "T3") == ["GSEA pathway|FDR|NES|Cell type"]
    incidence = defaultdict(set)
    by_cell = defaultdict(dict)
    for path, q, nes, cell in body(doc, "T3"):
        assert float(q) < 0.05 and float(nes) > 0 and cell not in incidence[path]
        incidence[path].add(cell)
        by_cell[cell][path] = float(nes)
    assert all(len(d) == 3 for d in by_cell.values())
    for path, cells in incidence.items():
        if len(cells) >= 4:
            print(path, sorted(cells))
    for cell, paths in by_cell.items():
        counts = [len(incidence[path]) for path in paths]
        weight = [1.0 / n for n in counts]
        print(
            cell,
            list(paths.values()),
            "frequencies",
            counts,
            "mean",
            st.mean(paths.values()),
            "weighted",
            sum(a * b for a, b in zip(paths.values(), weight)) / sum(weight),
        )


def background():
    """Audit the caption against both table bodies before interpreting either denominator."""
    doc = original(10782912)
    for key in ("TB2", "TB3"):
        table = doc.find('.//table-wrap[@id="' + key + '"]')
        print(key, txt(table.find("caption")), headers(doc, key), body(doc, key)[0])
    assert headers(doc, "TB3") == ["ONTOLOGY|Description|GeneRatio|BgRatio|p.adjust"]
    assert all(r[0].startswith("hsa") for r in body(doc, "TB2"))
    by = defaultdict(list)
    for i, (ont, name, g, b, q) in enumerate(body(doc, "TB3"), 1):
        x, n = map(int, g.split("/"))
        y, N = map(int, b.split("/"))
        assert 0 <= x <= y <= N and 0 <= n - x <= N - y and 0 < n < N

        def contrast(hits, total):
            return math.log2((x + 0.5) * (total - hits + 0.5) / ((n - x + 0.5) * (hits + 0.5)))

        by[ont].append(((n, N), contrast(y - x, N - n), contrast(y, N)))
        if len(by[ont]) == 1:
            print(i, name, x, n - x, y - x, (N - n) - (y - x))
    for key, values in by.items():
        pairs, residual, whole = zip(*values)
        print(
            key,
            len(values),
            sorted(set(pairs)),
            "median vs complement",
            st.median(residual),
            "median vs inclusive background",
            st.median(whole),
        )


def reuse():
    """Distinguish pairs of GO annotations from pairs of distinct reported hit sets."""
    doc = original(10913724)
    assert headers(doc, "t0002") == ["ID|Description|P value|FDR|Gene ID|Gene count"]
    by_band = defaultdict(dict)
    keys = set()
    for i, (go, name, p, fdr, g, n) in enumerate(body(doc, "t0002"), 1):
        hits = frozenset(g.split("/"))
        assert len(hits) == int(n) and go not in keys
        keys.add(go)
        by_band[1 if len(hits) == 2 else 2 if len(hits) <= 5 else 3][go] = hits
        if i in (1, 2, 4, 6):
            print(i, go, g)
    for b in sorted(by_band):
        records = list(by_band[b].values())
        for level, sets in [("annotation", records), ("hit set", list(dict.fromkeys(records)))]:
            pairs = [len(x & y) / len(x | y) for x, y in combinations(sets, 2)]
            print(
                b,
                level,
                len(sets),
                "pairs",
                len(pairs),
                "equal",
                pairs.count(1),
                "disjoint",
                pairs.count(0),
                "mean %",
                100 * st.mean(pairs),
            )


def signed():
    """Preserve GO identity and sign even when entire score triples tie."""
    doc = original(11292577)
    key = "jcmm18574-tbl-0003"
    assert headers(doc, key) == ["GO:", "ONTOLOGY|ID|Description|NES|p‐value|p adjust"]
    by = defaultdict(dict)
    for i, (ont, go, name, nes, p, q) in enumerate(body(doc, key), 1):
        x = float(nes)
        assert go not in by[ont]
        by[ont][go] = (x, -math.log10(float(q.replace("‐", "-"))))
        if x > 0:
            print(i, go, name, nes, p, q)
    for ont, data in by.items():
        print(ont, len(data), "positive", sum(v > 0 for v, w in data.values()))
        for transform in [float, abs]:
            x = [transform(v) for v, w in data.values()]
            w = [w for v, w in data.values()]
            mean = sum(v * t for v, t in zip(x, w)) / sum(w)
            print(
                transform.__name__,
                "weighted mean",
                mean,
                "population SD",
                math.sqrt(sum(t * (v - mean) ** 2 for v, t in zip(x, w)) / sum(w)),
            )


if __name__ == "__main__":
    import argparse

    if not __debug__:
        raise RuntimeError("Enable assertions")
    choices = {
        f.__name__: f
        for f in (
            ratios,
            penalty,
            symmetry,
            turnover,
            leading,
            periods,
            celltype,
            background,
            reuse,
            signed,
        )
    }
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("paper", choices=choices)
    choices[parser.parse_args().paper]()
