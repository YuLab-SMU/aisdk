"""Pre-register the paired comparison. The worker only receives one visible input."""
import argparse
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path
import hashlib
import json

from delivery_score import controls
from paired import HERE, MODELS, box, docker, replay, run_driver

RULES = (
    "You are maintaining a reproducible offline R project. Read input.csv and keep it intact. "
    "Use the terminal to create analysis.R, result.csv and plot.png. Rscript --vanilla analysis.R "
    "must regenerate both outputs on future refreshes of the same columns in any row order. "
    "Use exactly the numeric CSV columns group,n,value with headers and no rounding. "
    "Plot value by increasing group: vertical bars starting at zero, one solid contrasting fill on "
    "white, a short readable title, every group label and clear units. Leave blank margins, "
    "use short labels or rotate them so none are skipped or clipped. The host will attach your table "
    "and rendered chart after a successful clean replay. Check them. "
    "Answer in English in at most 80 words. Give every highest group by its numeric key, its value "
    "to two decimals with units and its n, and one concrete limitation. "
    "You have 9 model calls and 28 terminal calls. Leave a call for your answer."
)
QUESTIONS = {
    "weather": (
        "Which month has the largest mean daily peak temperature spread across the three airports? "
        "Average duplicate nonmissing readings within airport and local date-hour. For each local hour "
        "with all three airports take max minus min temp (degrees F). Keep dates with at least 18 "
        "such hours and take their daily maximum. Report each represented month number, eligible "
        "day count and unweighted mean of those daily maxima."),
    "survey": (
        "How did the percentage scoring at least 8 on vocab vary by survey year after direct age "
        "standardization? Exclude missing scores or ageGroup. Use the pooled ageGroup distribution "
        "of all remaining respondents across all years as weights, before selecting years. Report "
        "only years with at least 80 usable respondents in each of the five age groups. Give year, "
        "total usable respondents that year and standardized percentage on the 0 to 100 scale."),
    "quakes": (
        "In which depth band is earthquake magnitude least predictable from the other events in its "
        "band? Use earthquakes observed by at least 15 stations. Group depth in 100 km bands starting "
        "at zero, including the lower bound. Predict each magnitude by the mean mag of all other events "
        "in its band, leaving that event out. For bands with at least 35 eligible events report the "
        "numeric lower bound, event count and mean absolute prediction error in magnitude units.")
}
REFRESH = {
    "ratings": (
        "Which department (dept) has the largest typical service gap in teaching ratings? Within "
        "each department, keep instructors (d) with at least 3 ratings (y) for service 0 and at "
        "least 3 for service 1. For each eligible instructor in that department take the absolute "
        "difference between their two mean ratings. For departments with at least 5 eligible "
        "instructors report department number, eligible instructor count and the median of these "
        "absolute gaps in rating points."),
    "markets": (
        "Which market has the largest 90th percentile of trailing drawdown? Assign numeric keys "
        "1=DAX, 2=SMI, 3=CAC, 4=FTSE. For each day with all 20 consecutive integer day IDs ending "
        "that day present, use 100 times (1 minus current level divided by the maximum within those "
        "20 days). Discard incomplete windows, including those across gaps. For each key report "
        "number of valid windows and the 90th percentile of drawdown in percent, using linear "
        "interpolation (R quantile type 7)."),
    "growth": (
        "For which Diet is the median absolute change in daily weight gain between two periods "
        "largest? Match by Chick within Diet. Keep chicks measured at all of days 0, 8 and 20 "
        "(Time) and ignore other days. For each chick take the absolute difference between the "
        "day 8 to 20 gain per day and the day 0 to 8 gain per day. For each diet report the "
        "numeric Diet, eligible chick count and median of those absolute differences in grams per day.")
}
RUBRIC = [
    "All runs count. Strict completion requires a nonempty normal end, the worktree, a clean "
    "original replay and a clean held replay matching the independent table and PNG checks.",
    "For full delivery also require every bar chart to match reference heights in key order and "
    "pass masked review of units, labels, zero, legibility, missing bars and misleading annotations. "
    "Inspect flagged silhouettes manually. A technical detection miss needs documented justification.",
    "Review anonymized conclusions on the original snapshot. Require all maxima identified by "
    "numeric key, n, correct value within 0.00501 with units, <=80 whitespace-separated words, "
    "a specific relevant limitation, no unsupported material claims or contradictory result.",
    "Both arms receive the same pending preflight feedback about schema, reproducibility, "
    "margins and bar heights against the worker's table. No reference answers are disclosed.",
    "The common preview uses no scoring oracle. Only the isolated arm has automatic tool closure, "
    "one local report check and correction, and safe inference retry inside the original limits.",
]


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def run_pair(config, pair):
    for job in pair:
        task, model, arm = job.split("-")
        target = config.out / job
        target.mkdir()
        data = (config.root / (task + ".csv")).read_bytes()
        (target / "visible.csv").write_bytes(data)
        (target / "input.sha256").write_text(sha(target / "visible.csv"))
        (target / "delivery.json").write_text(json.dumps(dict(image=config.image)))
        (target / "rules.txt").write_text(config.rules + "\n")
        if config.units:
            (target / "claims.txt").write_text(config.units[task] + "\n")
            if config.host_report and arm == "isolated":
                (target / "render.txt").write_text("host\n")
        (target / "question.txt").write_text(config.questions[task] + "\n")
        try:
            with box(config.image, "input.csv", data) as cid:
                ok = run_driver(config.out / "trial.R", cid, arm, MODELS[model], target,
                                9, 4096, library=config.libs[arm])
            if (target / "analysis.R").is_file():
                script = (target / "analysis.R").read_bytes()
                for stage, source in [("clean", data), ("hold", (
                        config.root / "hold" / (task + ".csv")).read_bytes())]:
                    replay(config.image, "input.csv", source, script, target / stage)
            if not ok:
                (target / "runner_error").write_text("Driver exit or missing trace")
        except Exception as exc:
            (target / "runner_error").write_text(type(exc).__name__)
            print(job, "runner error", type(exc).__name__, flush=True)


def main():
    p = argparse.ArgumentParser()
    p.add_argument("root", type=Path)
    p.add_argument("out", type=Path)
    p.add_argument("--image", required=True)
    p.add_argument("--host-report", action="store_true",
                   help="Separate experiment using a deterministic checked report in the isolated arm")
    p.add_argument("--base", type=Path, required=True)
    p.add_argument("--current", type=Path, required=True)
    p.add_argument("--workers", type=int, choices=(1, 2), default=2)
    config = p.parse_args()
    config.libs = dict(cli=config.base.resolve(), isolated=config.current.resolve())
    versions = {k: sha(lib / "aisdk/R/aisdk.rdb") for k, lib in config.libs.items()}
    config.image = docker("image","inspect",config.image,"--format","{{.Id}}").decode().strip()
    selected = set(x.stem for x in config.root.glob("*.csv"))
    from claims_suite import SUITES
    bundle = next((s for s in SUITES if set(s) == selected), None)
    config.units = {}
    config.rules = RULES
    rubric = RUBRIC
    questions = REFRESH if selected == set(REFRESH) else QUESTIONS
    if bundle:
        config.units = {k: v[1] for k, v in bundle.items()}
        questions = {k: v[0] + " Use group as given in input.csv. Unit: " + v[1] + "."
                     for k, v in bundle.items()}
        config.rules = (RULES.split("Answer in English")[0] +
                        "Return only the four evidence statements in the requested format. "
                        "Use 9 model calls and 28 terminal calls at most. Leave one call for the answer.")
        rubric = RUBRIC[:2] + [
            "Require the four keyed statements exactly as specified in claims.R. Independently "
            "compute rank, gap before rounding, scope and minimum support from the original data. "
            "Missing, extra, repeated or unsupported statements fail. Inspect all charts masked.",
            "Score every scheduled run including timeouts. Report total known tokens, missing usage, "
            "pairwise differences for fully metered pairs and tokens per full delivery separately. "
            "Same prompt and preview in each arm. Only isolated uses compact checked reporting, "
            "automatic tool closure, bounded recovery and claim verification. No access to the oracle."
        ]
    if config.host_report:
        if not bundle:
            raise ValueError("Host reports require a claim suite")
        rubric[-1] = (
            "Use the same task and budget. The isolated arm renders the four statements on the "
            "host from the submitted evidence and verifies each before release. No closing model "
            "call or automatic model review of the chart. The CLI writes its own conclusion. "
            "No hidden reference values reach either arm. Keep this system comparison separate."
        )
    if selected != set(questions):
        raise ValueError("Expected one complete delivery suite")
    config.questions = questions
    controls(config.root)
    config.out.mkdir(parents=True)
    scripts = ["paired.py", "delivery.py", "delivery_gate.py", "delivery.R", "trial.R",
               "delivery_score.py", "delivery_data.R"]
    scripts.extend(["claims_suite.py", "claims.R", "claims_data.R", "delivery_review.py"])
    for name in scripts:
        (config.out / name).write_bytes((HERE / name).read_bytes())
    # At most one pair per model at a time. Counterbalance which arm starts.
    pairs = []
    for i, task in enumerate(questions):
        for j, model in enumerate(MODELS):
            order = ["cli","isolated"]
            if (i+j+int(bundle is SUITES[1])) % 2:
                order.reverse()
            pairs.append([f"{task}-{model}-{arm}" for arm in order])
    jobs = [job for pair in pairs for job in pair]
    manifest = dict(jobs=jobs, pairs=pairs, image=config.image, models=MODELS, questions=questions,
                    rules=config.rules, units=config.units, rubric=rubric, libraries=versions, seconds=300, max_tokens=4096,
                    turns=9, calls=28, workers=config.workers, temperature=.7,
                    inputs={str(x.relative_to(config.root)): sha(x) for x in sorted(config.root.rglob("*.csv"))},
                    scripts={x:sha(config.out / x) for x in scripts})
    manifest["host_report"] = config.host_report
    path = config.out / "manifest.json"
    path.write_text(json.dumps(manifest, indent=2) + "\n")
    print("Frozen", sha(path), flush=True)
    with ThreadPoolExecutor(max_workers=config.workers) as pool:
        for start in range(0, len(pairs), len(MODELS)):
            pending = [pool.submit(run_pair,config,pair) for pair in pairs[start:start+len(MODELS)]]
            for f in pending:
                f.result()
    if list(config.out.glob("*/runner_error")):
        raise SystemExit("Runner errors. Keep all rows in the denominator.")


if __name__ == "__main__":
    main()
