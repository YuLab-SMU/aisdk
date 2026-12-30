"""Lossless numeric count matrix and key-preserving annotation projections.
Reads only the three named workshop data tables, never lessons or answers.
"""

import csv
import hashlib
import json
import shutil


def materialize(src, out):
    paths = [
        src / k
        for k in ("raw_counts_mouseKO.csv", "annotations_ahb.csv", "tx2gene_grch38_ens94.txt")
    ]
    digests = {p.name: hashlib.sha256(p.read_bytes()).hexdigest() for p in paths}
    classes = [
        "protein_coding",
        "lncRNA",
        "processed_pseudogene",
        "unprocessed_pseudogene",
        "miRNA",
        "snRNA",
        "misc_RNA",
        "TEC",
        "transcribed_unprocessed_pseudogene",
        "snoRNA",
    ]
    with paths[0].open(newline="") as f:
        data = list(csv.reader(f))
    assert [k.strip() for k in data[0]] == [
        prefix + str(i) for prefix in ("KO", "WT") for i in range(1, 5)
    ]
    assert len(data) == 47730 and all(len(r) == 9 and r[0].startswith("ENSMUSG") for r in data[1:])
    assert len(set(x[0] for x in data[1:])) == len(data) - 1
    with (out / "concentration.csv").open("w", newline="") as f:
        w = csv.writer(f)
        w.writerow(["feature"] + [k.strip() for k in data[0]])
        for i, r in enumerate(data[1:], 1):
            w.writerow([i] + r[1:])
    for key in ("filtering", "scaling", "agreement", "leverage", "influence"):
        shutil.copyfile(out / "concentration.csv", out / (key + ".csv"))
    # Encode strings with integers using the same dictionary on BOTH sides of the join.
    with paths[1].open(newline="") as f:
        ann = list(csv.DictReader(f))
    with paths[2].open(newline="") as f:
        tx = list(csv.DictReader(f, delimiter="\t"))
    assert len(ann) == len(set(r["gene_id"] for r in ann)) == 56403 and len(tx) == 227492
    assert all(r["gene_id"].startswith("ENSG") for r in ann)
    assert len(set(r["tx_id"] for r in tx)) == len(tx)
    idx = {r["gene_id"]: i + 1 for i, r in enumerate(ann)}
    idx.update(
        {g: i + 1 + len(ann) for i, g in enumerate(sorted({t["ensgene"] for t in tx} - idx.keys()))}
    )
    pool = sorted(set(x["gene_name"] for x in ann) | set(t["symbol"] for t in tx))
    code = {k: i + 1 for i, k in enumerate(pool)}
    assert not (set(pool) & {"", "NA"})
    with (out / "identifier.csv").open("w", newline="") as f:
        w = csv.writer(f)
        w.writerow(["group", "gene", "entrez"])
        for x in ann:
            if x["gene_biotype"] in classes:
                w.writerow([classes.index(x["gene_biotype"]) + 1, idx[x["gene_id"]], x["entrezid"]])
    with (out / "join.csv").open("w", newline="") as f:
        w = csv.writer(f)
        w.writerow(["group", "gene", "transcript", "symbol", "annotation"])
        for i, t in enumerate(tx, 1):
            gene = idx[t["ensgene"]]
            if gene > len(ann):
                continue
            x = ann[gene - 1]
            if x["gene_biotype"] in classes:
                w.writerow(
                    [
                        classes.index(x["gene_biotype"]) + 1,
                        gene,
                        i,
                        code[t["symbol"]],
                        code[x["gene_name"]],
                    ]
                )
    shutil.copyfile(out / "join.csv", out / "discordance.csv")
    with (out / "orphans.csv").open("w", newline="") as f:
        w = csv.writer(f)
        w.writerow(["gene", "transcript", "annotated"])
        for i, t in enumerate(tx, 1):
            gene = idx[t["ensgene"]]
            w.writerow([gene, i, int(gene <= len(ann))])
    meta = dict(
        workshop="Intro-to-DGE-master/data",
        source_sha256=digests,
        classes=classes,
        inputs={p.name: hashlib.sha256(p.read_bytes()).hexdigest() for p in out.glob("*.csv")},
    )
    (out / "provenance.json").write_text(json.dumps(meta, indent=2))
