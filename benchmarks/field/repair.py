"""Targeted follow-ups on saved failures. Never merge these into initial scores."""
import argparse
import concurrent.futures
import hashlib
import shutil
import subprocess
from pathlib import Path

from paired import HERE, MODELS, FILES, RULES, QUESTIONS, box, collect, docker, put, replay


# Observed problem only. No target keys, figures, or expected conclusions.
CASES = {
    ("flights", "qwen", "revision"): "The last deliverables still used the earlier scope.",
    ("flights", "ds", "flights"): "The script stopped on a different time slice of the same schema.",
    ("batting", "qwen", "batting"): "A clean replay stopped while building the plot.",
    ("batting", "ds", "batting"): "The narrative included an incorrect player name. Use only supported identifiers.",
    ("null3", "qwen", "null"): "Independent validation rejected the grouping keys.",
}


def repair(case, inputs, previous, out, image):
    dataset, model, phase = case
    previous_dir = previous / f"{dataset}-{model}-isolated" / phase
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
    question = " ".join((prompt, CASES[case], "Repair the project, rerun it and provide the corrected answer."))
    (target/"input.sha256").write_text(digest)
    (target/"rules.txt").write_text(RULES.replace("18 model turns", "14 model turns") + "\n")
    (target/"question.txt").write_text(question + "\n")
    with box(image, file, data) as cid:
        for name in ("analysis.R", "result.csv", "plot.png"):
            src = previous_dir / name
            if src.is_file() and not src.is_symlink() and src.stat().st_size <= 2097152:
                put(cid, name, src.read_bytes())
        proc = subprocess.run(["Rscript", "--vanilla", str(out/"trial.R"), cid,
                               "reserved", MODELS[model], str(target), "14", "8192"],
                              capture_output=True, timeout=360)
        (target/"driver.log").write_bytes(proc.stdout + proc.stderr)
        (target/"driver.exit").write_text(str(proc.returncode))
        proc.check_returncode()
        print(case, proc.stdout.decode().strip(), flush=True)
        collect(cid, target)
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
    args = parser.parse_args()
    image = docker("image", "inspect", args.image, "--format", "{{.Id}}").decode().strip()
    args.out.mkdir(parents=True)
    shutil.copyfile(HERE/"trial.R", args.out/"trial.R")
    (args.out/"image.txt").write_text(image + "\n")
    with concurrent.futures.ThreadPoolExecutor(args.workers) as pool:
        jobs = [pool.submit(repair, c, args.inputs, args.previous, args.out, image) for c in CASES]
        for future in concurrent.futures.as_completed(jobs):
            future.result()
