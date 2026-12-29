"""Targeted follow-ups on saved failures. Never merge these into initial scores."""
import argparse
import concurrent.futures
import hashlib
import json
import shutil
from pathlib import Path

from paired import HERE, MODELS, FILES, RULES, QUESTIONS, box, docker, put, replay, run_driver


# Observed problem only. No target keys, figures, or expected conclusions.
CASES = {
    ("flights", "qwen", "revision"): "The last deliverables still used the earlier scope.",
    ("flights", "ds", "flights"): "The script stopped on a different time slice of the same schema.",
    ("batting", "qwen", "batting"): "A clean replay stopped while building the plot.",
    ("batting", "ds", "batting"): "The narrative included an incorrect player name. Use only supported identifiers.",
    ("null3", "qwen", "null"): "Independent validation rejected the grouping keys.",
}

PLOTS = {
    ("flights", "qwen", "revision"): "Axis labels and notes are clipped at the canvas edges and labels overlap.",
    ("null3", "qwen", "null"): "Panel titles are cut off. Some labels overlap.",
}


def repair(case, note, source_arm, inputs, previous, out, image):
    dataset, model, phase = case
    previous_dir = previous / f"{dataset}-{model}-{source_arm}" / phase
    target = out / f"{dataset}-{model}-reserved" / phase
    target.mkdir(parents=True)
    file = FILES["flights" if phase == "revision" else phase]
    data = (inputs/dataset/file).read_bytes()
    digest = hashlib.sha256(data).hexdigest()
    if digest != (previous_dir/"input.sha256").read_text().strip():
        raise ValueError("The input snapshot has changed")
    prompt = QUESTIONS[phase]
    if phase == "revision":
        prompt = QUESTIONS["flights"] + " The stakeholder then asked for this change. " + prompt
    question = " ".join((prompt, note, "Repair the project, rerun it and provide the corrected answer."))
    (target/"input.sha256").write_text(digest)
    (target/"rules.txt").write_text(RULES.replace("18 model turns", "14 model turns") + "\n")
    (target/"question.txt").write_text(question + "\n")
    with box(image, file, data) as cid:
        for name in ("analysis.R", "result.csv", "plot.png"):
            src = previous_dir / name
            if src.is_file() and not src.is_symlink() and src.stat().st_size <= 2097152:
                put(cid, name, src.read_bytes())
        ok = run_driver(out/"trial.R", cid, "reserved", MODELS[model], target, 14, 8192)
    if not ok:
        raise RuntimeError(f"Failed driver for {case}, see driver.log")
    if (target/"analysis.R").is_file():
        code = (target/"analysis.R").read_bytes()
        replay(image, file, data, code, target/"clean")
        if dataset in ("batting", "flights"):
            replay(image, file, (inputs/"hold"/file).read_bytes(), code, target/"hold")


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    for key in ("inputs", "previous", "out"):
        parser.add_argument(key, type=Path)
    parser.add_argument("--image", required=True)
    parser.add_argument("--workers", type=int, default=2)
    parser.add_argument("--plots", action="store_true",
                        help="Follow up on the two clipped charts from the repairs directory.")
    args = parser.parse_args()
    cases, source = (PLOTS, "reserved") if args.plots else (CASES, "isolated")
    image = docker("image", "inspect", args.image, "--format", "{{.Id}}").decode().strip()
    args.out.mkdir(parents=True)
    shutil.copyfile(HERE/"trial.R", args.out/"trial.R")
    manifest = dict(image=image, turns=14, max_tokens=8192, models=MODELS, source=source,
                    jobs=[(d, m, "reserved", phase) for d, m, phase in cases])
    (args.out/"manifest.json").write_text(json.dumps(manifest, indent=2))
    with concurrent.futures.ThreadPoolExecutor(args.workers) as pool:
        jobs = [pool.submit(repair, case, note, source, args.inputs, args.previous, args.out, image)
                for case, note in cases.items()]
        for future in concurrent.futures.as_completed(jobs):
            future.result()
