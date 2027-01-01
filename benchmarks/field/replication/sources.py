"""Project JATS tables without inventing observations. Indices are one-based body rows."""

import csv
import hashlib
import json
import re
from lxml import etree as et
from papers.sources import text

CASES = {}


def article(name, pmc, **headers):
    def register(read):
        CASES[name] = (pmc, headers, read)
        return read

    return register


def materialize(folder, out, cases=CASES):
    manifest = {}
    for name, (pmc, headers, read) in cases.items():
        raw = (folder / f"PMC{pmc}.xml").read_bytes()
        doc = et.fromstring(
            raw, et.XMLParser(load_dtd=False, no_network=True, resolve_entities=False)
        )
        get = lambda key: text(doc.find(".//" + key))
        assert get('article-id[@pub-id-type="pmcid"]') == f"PMC{pmc}"
        assert "creativecommons.org/licenses/by/4.0" in raw.decode()[:28000]
        contributors = doc.findall(".//article-meta/contrib-group/contrib/name")
        meta = dict(
            pmc=pmc,
            doi=get('article-id[@pub-id-type="doi"]'),
            pmid=get('article-id[@pub-id-type="pmid"]'),
            title=get("article-title"),
            journal=get("journal-title"),
            author=text(contributors[0].find("surname")),
            xml_sha256=hashlib.sha256(raw).hexdigest(),
            tables=[],
            row_keys=[],
            license="https://creativecommons.org/licenses/by/4.0/",
        )
        rows = []
        for k, header in headers.items():
            (table,) = doc.findall('.//table-wrap[@id="' + k + '"]')
            headings = ["|".join(map(text, r)) for r in table.findall(".//thead/tr")]
            assert headings == header.split("\n"), (name, headings)
            meta["tables"].append(
                dict(
                    id=k,
                    label=text(table.find("label")),
                    caption=text(table.find("caption")),
                    headers=headings,
                )
            )
            rows.extend(
                (k, i, list(map(text, r)))
                for i, r in enumerate(table.findall(".//tbody/tr"), 1)
            )
        values = []
        for k, i, record in read(rows):
            meta["row_keys"].append([k, i])
            values.append(record)
        path = out / (name + ".csv")
        with path.open("w", newline="") as f:
            w = csv.DictWriter(f, fieldnames=list(values[0]))
            w.writeheader()
            w.writerows(values)
        meta.update(
            input_sha256=hashlib.sha256(path.read_bytes()).hexdigest(), rows=len(values)
        )
        manifest[name] = meta
    (out / "provenance.json").write_text(
        json.dumps(manifest, indent=2, ensure_ascii=False)
    )


@article(
    "validation",
    10676589,
    Tab3="Rank|Pathway|Ref|Top Gene|Importance Score|CV Accuracy|Prediction Accuracy|Specificity|Sensitivity|F1",
)
def validation(rows):
    genes = {}
    for k, i, r in rows:
        if not r[1].startswith("PMC"):
            continue
        cv = float(r[5])
        band = 1 if cv == 0.66 else 2 if cv == 0.67 else 3
        assert cv >= 0.66
        yield k, i, dict(
            group=band,
            top=genes.setdefault(r[3], len(genes) + 1),
            cv=cv,
            prediction=float(r[6]),
        )


@article(
    "pairing", 10583838, tbl1="|D20|D28\nPathway|NES|Pval|Padj|Pathway|NES|Pval|Padj"
)
def pairing(rows):
    pathways = {}
    cell = 0
    for k, i, r in rows:
        if len(r) == 9:
            cell += 1
        for day, part in [(20, r[-8:-4]), (28, r[-4:])]:
            if part[0]:
                key = pathways.setdefault(part[0], len(pathways) + 1)
                yield k, [i, day], dict(
                    group=key, cell=cell, day=day, nes=float(part[1].replace("−", "-"))
                )


@article(
    "stability",
    11555813,
    Tab4="Data set / tissue|GO ID|Description|# Associated genes|pFDR (non boot)|Boot rank (Original rank)",
)
def stability(rows):
    series = 0
    for k, i, r in rows:
        if len(r) == 6:
            series += 1
        boot, orig = re.fullmatch(r"([0-9.]+) \((\d+)\)", r[-1]).groups()
        yield k, i, dict(
            group=[1, 1, 2, 2, 3, 4, 4, 5][series - 1],
            series=series,
            size=int(r[-3]),
            boot=float(boot),
            original=int(orig),
        )


@article(
    "panels",
    11427840,
    T1="GO ID|GO description|Ontology|DR-TEs|HDR-TEs(5% hypermethylation)|DroughtCHH-DMRs\nSINEs|MITE/DTH|both|HDRSINEs|HDRMITE/DTH|Both",
)
def panels(rows):
    for k, i, r in rows:
        assert all(x in ("×", "") for x in r[3:9]) and r[9] == "×"
        for panel in range(3):
            yield k, [i, panel + 1], dict(
                group=["BP", "MF", "CC"].index(r[2]) + 1,
                term=i,
                panel=panel + 1,
                dr=int(bool(r[3 + panel])),
                hdr=int(bool(r[6 + panel])),
            )


@article(
    "concentration", 11188527, Tab4="Trait|Ontology|ID|Description|p-value|q-value|Gene"
)
def concentration(rows):
    members = {}
    for k, i, r in rows:
        if len(r) == 7:
            trait = ["AFC", "SC", "YW"].index(r[0]) + 1
        genes = [str(members.setdefault(x, len(members) + 1)) for x in r[-1].split("/")]
        yield k, i, dict(
            group=trait, term=i, p=float(r[-3]), q=float(r[-2]), members="|".join(genes)
        )


@article(
    "duration",
    12373213,
    **{"pone.0330344.t001": "GO.ID|Term|Ontology|45D|185D|367D|549D|626D|Count|organ"},
)
def duration(rows):
    for k, i, r in rows:
        for day, p in zip([45, 185, 367, 549, 626], r[3:8]):
            yield k, [i, day], dict(
                group=["Kidney", "duodenum", "ileum"].index(r[-1]) + 1,
                term=i,
                day=day,
                printed=float(p),
            )


NETWORK = "Terms|p-value|Overlap|Term size|Top genes count|Adj. p-value"


@article("exclusive", 12332169, Tab1=NETWORK, Tab2=NETWORK)
def exclusive(rows):
    systems = {}
    for k, i, r in rows:
        yield k, i, dict(
            group=int(k[-1]),
            system=systems.setdefault(r[0], len(systems) + 1),
            overlap=int(r[2]),
            size=int(r[3]),
        )


@article(
    "jumps",
    10840508,
    tbl2="Name|Symbol|Rank in Gene List|Rank Metric Score|Running es|Core Enrichment",
)
def jumps(rows):
    for k, i, r in rows:
        yield k, i, dict(
            group=["No", "Yes"].index(r[5]) + 1,
            position=int(r[2]),
            running=float(r[4].replace("−", "-")),
            metric=float(r[3].replace("−", "-")),
        )


@article(
    "rounding",
    10889733,
    **{
        "ijms-25-02141-t001": "Map ID|Pathway Name|Proteins Accession ID|Count|RF|p-Value\nControl vs. Model"
    },
)
def rounding(rows):
    g = 1
    for k, i, r in rows:
        if len(r) == 1:
            g = ("AEE vs. Model", "ASA vs. Model", "Eug vs. Model").index(r[0]) + 2
            continue
        assert len(r[2].split()) == int(r[3])
        yield k, i, dict(
            group=g, accessions=int(r[3]), hundredths=int(round(100 * float(r[4])))
        )


@article(
    "cutoff",
    11208511,
    Tab1="(a)\nGene|log2FoldChange|padj|Gene|log2FoldChange|padj\n(b)|\nCategory|GOID|Description|GeneRatio|padj|",
)
def cutoff(rows):
    for k, i, r in rows:
        if i < 36:
            continue
        assert r[1].startswith("GO:")
        hits, total = map(int, r[3].split("/"))
        yield k, i, dict(
            group=["BP", "CC", "MF"].index(r[0]) + 1,
            hits=hits,
            total=total,
            adjusted=float(r[4].replace("−", "-")),
        )
