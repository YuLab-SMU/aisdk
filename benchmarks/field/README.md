# Field evaluation of agent runs

These are opt-in model trials. Unit tests and the HTTP control are separate.
Use a fresh output directory for each experiment. Keep failed runs. The
questions, common instructions and model names are in `paired.py`.

## What is being compared

The CLI arm is a small native tool loop over the same provider as the isolated
agent. It decodes the raw tool arguments directly and returns the original
assistant and tool messages. Both arms can use Bash, Git, R, Python and a
plot viewer. Actual image interpretation depends on the backend. The default
limits are 18 model calls, 28 terminal invocations, 4096 output tokens per
call and a 300 second cooperative deadline per phase. The outer process
has a separate 360 second limit. Count a runner failure even if it left files.

| Workload | Evidence |
| --- | --- |
| Flight delays | Full RDS, a second request changing the denominator, then an unseen quarter |
| Batting records | All seasons, players split across teams, then a changed set of eligible players |
| Pricing | Real diamonds with randomized channels within cut, color and clarity, three seeds |
| Cold code audit | An unannotated archive of a historical orchestration commit with its original defects |

Only the second flight request reuses a workspace. It has a new conversation.
The price questions share the same real observations. The random assignments
are negative controls. The cases and repetitions are correlated.

## Running locally

Use development builds of the three aisdk packages. Install R packages
`nycflights13`, `Lahman`, `ggplot2`, `stringi`, `jsonlite`, `processx` and
`R6`. The host needs Python 3 with NumPy, pandas, Matplotlib, Pillow and SciPy, plus
Git and Docker. Keep a sibling checkout of `aisdk.orchestration` with
commit `a9228a75462a0c3321f413d5833372d35d9f3df6`.

Use a trusted local Linux image with Bash, Git, GNU coreutils, tar, R with
PNG support, ggplot2, data.table, dplyr, readr, tidyr, R6, jsonlite and
Python with pandas, SciPy, matplotlib and Pillow. Set `IMAGE` to its tag.
The runner resolves the local image ID and disables pulling. The containers
use a read-only root, two temporary filesystems, no host mounts, no network
and an unprivileged UID. Run on a disposable host suitable for generated
code. Treat every returned file, including CSV and console output, as
untrusted. Never source the generated scripts on the host.

The host submits prompts, bounded terminal output and requested plots to
WestlakeHPC through Magpie on loopback port 3425. Use only public data and
the specified public source tree. Keep the generated logs local. Run from
this directory with `R_LIBS` set to the installed builds.

```sh
work=$(mktemp -d)
Rscript --vanilla data.R "$work/inputs"
python3 -B verify_grader.py "$work/inputs" --image "$IMAGE"
python3 -B paired.py "$work/inputs" "$work/runs" --image "$IMAGE" --workers 2
python3 -B score.py "$work/inputs" "$work/runs" "$work/scores.csv"
Rscript --vanilla transport.R "$work/runs" "$work/wire.csv"
Rscript --vanilla handoff.R "$work/runs" "$work/scores.csv" "$work/review"
Rscript --vanilla team.R --run
```

The grader checks include two verbose scripts with different exit codes.
The replay log keeps up to 12,000 bytes. For longer output the container
retains the first 8,000 and last 4,000 bytes, draining the stream so the
script can finish writing results and late errors remain visible.

The full grid has 42 phase results. For a focused experiment use, for
example, `--cases batting null3 --models qwen --arms isolated reserved`.
The reserved arm shows the remaining budget and withholds tools on the
last turn or when no tool starts remain. Record
changes in `--turns` or `--max-tokens` separately. Run `transport.R` in
fresh R sessions against both installed versions to check the same original
JSON payloads without running any commands.

To study cold starts, use `--cases legacy --arms cli reserved --max-tokens 8192`
and repeat in a new directory with `--early-check`. The latter adds a common
instruction to run a minimal check by turn five. Review the command trace
for compliance. Keep the two sets of results separate.

The separate repair experiment starts from five observed failure cases in
the original grid. It gives each worker the previous script, CSV and image
when available, plus a short description of the check that failed. The
correct values and unseen inputs stay outside the sandbox. These runs use
14 turns, 8192 output tokens per call and a reserved final turn. On another
grid, review the selected cases and the failure descriptions first.

```sh
python3 -B repair.py "$work/inputs" "$work/runs" "$work/repairs" --image "$IMAGE"
python3 -B score.py "$work/inputs" "$work/repairs" "$work/repairs.csv"
python3 -B repair.py "$work/inputs" "$work/repairs" "$work/plots" --image "$IMAGE" --plots
python3 -B score.py "$work/inputs" "$work/plots" "$work/plots.csv"
```

The optional last pair targets two charts that were visibly clipped after
the first repairs. Verify that the feedback in `PLOTS` matches your images
before using it. Review earlier and later images side by side.

## Interpreting the evidence

- `status` describes how the interaction ended. Review status, latency,
  known token usage, unavailable usage records and failed commands together.
- `original_ok` checks required numeric vectors, keys and a readable,
  nontrivial PNG. `clean_ok` additionally requires a successful script
  replay from only the raw input and the generated script. `reproducible`
  requires both. An extra marked pooled row must also be correct.
- `original_edge_review` and the corresponding replay columns identify
  edges with at least three pixels differing by more than 45 levels from
  the median border color in one or more channels. This flags possible
  clipping. Frames and intentional full-bleed plots can trigger it, and
  overlap or clipping inside a panel can go undetected. Review the visible
  image separately. Edge flags do not change the reproducibility score.
- `hold_ok` measures transfer to another snapshot. A hard-coded input size
  guard can fail this without invalidating the original calculation.
- For prices, review the full family of Welch tests and the scope of any
  adjusted values. `bh_scope` audits recognizable BH columns. An unlabeled
  column requires review. Examine the conclusion separately.
- Inspect rendered plots, rankings, units, statements of uncertainty and
  any unsupported claims. A table match does not establish those facts.
  `handoff.R` checks a narrow set of names and team sequences against
  independent records. It also changes a completed mission's denominator
  and verifies that a stale handoff is blocked without replay.
- For the cold audit, inspect the actual program, trace and explanation.
  A zero exit code alone cannot establish that a defect was reproduced.
  Independently install the historical and current orchestration builds
  in separate libraries and run `Rscript --vanilla legacy.R result.csv`
  against each. This probe uses no model calls.
- `python3 -B deadline.py` runs a local slow HTTP endpoint to check that
  retry attempts share a single time allowance.

These runs do not measure human trust, long-term use or general superiority
over another agent product. Report exploratory follow-ups separately.

## Running a transfer comparison

Use two separate R library directories containing installed copies of
`aisdk`. Set `BASE` to the baseline directory and `CURRENT` to the candidate.
Install `dplyr` and `ggplot2` on the host. From this directory run

```sh
Rscript --vanilla transfer_data.R inputs
python3 transfer.py inputs runs --image "$IMAGE" --base "$BASE" --current "$CURRENT"
python3 runs/transfer_score.py inputs runs
```

The three arms share a task, terminal, network boundary and budgets. The
CLI uses the baseline provider and a hand-written native tool loop. Both
agent arms call `run_isolated()` with their own installed library. The
driver enables Bash pipefail and rejects incomplete batches even in the
CLI. This changes the behavior of older field trials. There is no answer
key, validator or repair hint in the model task. The manifest records
inputs, scripts, installed code hashes, local image ID and every scheduled
job before dispatch. Preserve it along with the trials and input versions.

Five independent questions use real housing, storm, employment, county
and mileage observations. Each script runs again in two new containers,
first on the original input, then on a shuffled subset withheld from the
worker. The second replay tests transfer of the saved program without
further model calls. Column names and row order can vary. Each expected
metric must match an entire distinct numeric column after matching keys.
Rates accept proportions or percentages. Review labels and units separately.

Report the original, clean and held results independently. The stricter
`complete` column requires all three plus a completed response. Count
transport failures and missing work, and report them separately as well.
PNG checks cover decoding, size and visual contrast. Inspect the rendered
plots and final claims before drawing conclusions about their content.
A single run per model and task measures those runs only.

## Checking delivery, figures and written conclusions

Run this comparison with Docker, the offline R image, a local Magpie gateway,
a baseline R library and a candidate library supporting isolated checkpoints.
The host needs nycflights13 and carData in R, plus pandas, NumPy and Pillow
in Python. The model receives a single visible CSV. The held observations,
scoring code and review files never enter a worker container.

```sh
Rscript --vanilla delivery_data.R delivery-inputs
python3 -B delivery.py delivery-inputs delivery-runs --image "$IMAGE" --base "$BASE" --current "$CURRENT" --workers 2
python3 -B delivery-runs/delivery_score.py delivery-inputs delivery-runs
python3 -B delivery_review.py mask delivery-inputs delivery-runs review
```

Read the rubric in the frozen manifest before grading. Give the reviewer
only the packet in the review directory. It contains randomized job IDs,
reports, figures, and independent reference numbers for both snapshots.
Identical images within a submission reuse a single file. Check the bars,
axes, units, readability, and factual claims against the references.
Fill in decisions.csv with 0 or 1 for all charts together and for the
written conclusion, plus a brief reason. Keep missing and incomplete work.
Then join the decisions to the original scores.

```sh
python3 -B delivery_review.py join delivery-inputs delivery-runs review
```

The CLI runs a native tool loop using the baseline provider. Both arms get
the same clean replay preview of their own work, including the rendered
plot. It checks that the submitted script regenerates the table and pixels
from the visible data. Both receive actionable feedback for the requested
CSV schema, replay failures, ink near the canvas edges or bars inconsistent
with the submitted numbers. These visual heuristics can flag tight but
readable margins and miss overlapping labels. The isolated worker uses
`list(feedback = ...)` while corrections are possible, closes tool access on a
stable checkpoint, checks the report against its own table, and may correct
it or recover a lost inference within the original limits. A coherent but
incorrect calculation can pass this local check. Only the external scorer
has independent expected values. Never run submitted code on the host.

For a separate set of tasks on paired ratings, rolling windows with gaps
and longitudinal measurements, install lme4 and run
`Rscript --vanilla delivery_data.R refresh-inputs refresh`. Use that input
directory and new, empty output and review paths for the same workflow.
Archive the frozen scripts and inputs along with the scores for each run.

Report script transfer, completed deliveries and fully reviewed results
separately. The automatic bar detector compares the silhouette against
reference values. Inspect flagged figures before deciding whether the
chart is misleading. Number matching alone cannot establish that a value
was attached to the right group or that a claim was justified.

### Two rounds of claim verification

The additional suites use six other data sources. Round A covers changes
between warning conditions, achievement gaps within schools and spatial
prediction errors. Round B covers matched voltage measurements, trimmed
group medians and paired changes across consecutive days. Use boot, nlme,
ggplot2 and carData for data extraction. Record their versions. Run the
two rounds sequentially with a maximum of two workers in total.

```sh
Rscript --vanilla claims_data.R inputs
for round in a b; do
  run="run-$round"
  python3 -B delivery.py "inputs/$round" "$run" --image "$IMAGE" --base "$BASE" --current "$CURRENT" --workers 2
  python3 -B "$run/delivery_score.py" "inputs/$round" "$run"
  python3 -B "$run/delivery_review.py" mask "inputs/$round" "$run" "review-$round"
done
```

Both arms receive the same four required statements from `claims.R`.
Each must name the leader, the runner-up and unrounded gap formatted to
two decimals, the coverage of observed groups and the group with the
smallest sample. A missing numeric key does not establish an exclusion.
The isolated arm's local rules derive statements solely from the submitted
table, the unit in the task and the observed input keys. Its report calls
omit the tool transcript and include the latest stable table and plot.
The model never receives the independent scores or replacement data.

Use the randomized packets to inspect the figures and statements as above.
Compute reference values from the two input snapshots independently. Grade
the report on the original data. Record semantic and visual defects before
joining. An extra sentence or a missing, repeated or inaccurate statement
fails the separate exact-text criterion even if the numbers occur elsewhere.

```sh
for round in a b; do
  python3 -B "run-$round/delivery_review.py" join "inputs/$round" "run-$round" "review-$round"
done
```

Report the per-claim columns, all four together (`grounded`) and full
delivery (`full`). Keep failed runs in every denominator. Separate unknown
usage from zero tokens. Compare paired totals on fully metered pairs and
divide all known usage by full deliveries for the cost of producing one
usable result. This experiment tests a controlled report format. It cannot
establish support for unrestricted prose or isolate the effect of a single
runtime change.

### Separate trial with a host-rendered conclusion

When every sentence follows from a stable table, the host can render the
report without a closing model call. The additional `c` suite uses monthly
sunspot activity, paired experimental runs and geyser observations. Compare
the systems separately from the two rounds of model-written answers.

```sh
python3 -B delivery.py inputs/c run-c --image "$IMAGE" --base "$BASE" --current "$CURRENT" --workers 2 --host-report
python3 -B run-c/delivery_score.py inputs/c run-c
python3 -B run-c/delivery_review.py mask inputs/c run-c review-c
# Complete the same blinded chart and statement review before joining.
python3 -B run-c/delivery_review.py join inputs/c run-c review-c
```

The host renderer parses the visible checkpoint. A separate verifier uses
the submitted table and original group keys. It cannot establish correctness
of the submitted calculation. The independent scorer recomputes the target
from raw observations after the run. The isolated worker receives no automatic
model inspection of the final plot in this mode. Keep the same visual review
and count all failures. Do not attribute host-rendered text to the model.

### Interrupted metering

The driver replaces `usage.json` before and after each model request. If the
outer watchdog kills it, the scorer keeps known usage and marks an unfinished
request as unknown. The ledger contains only metering and model metadata.
A complete `trace.json` takes precedence. A missing trace always fails
delivery and excludes the run from fully metered pairs, including historical
runs with neither file. Use `usage_complete` for pairing. A zero known sum
cannot establish that a terminated run used zero tokens.

Run `python3 -B verify_meter.py` for a local fault test. It stops a disposable
R process during its second simulated request and checks the surviving ledger.

### Checkpoint round trip and fresh series

Run `Rscript --vanilla verify_claim_reports.R` in this directory to check
the real checkpoint producer and reader together, including tied values,
changed counts and invalid line boundaries. A separate `inputs/d` trial uses
quarterly gas consumption with three models. Repeat the commands for suite
`c` with `d` in all directory names. Keep live scores separate from any
offline recovery of earlier checkpoints.

### Independent recomputation and free prose

The analysis suite uses `ggplot2`, `MASS` and R datasets. Each of three
batches contains two previously unseen analyses. Three workers each run
the same task twice, once in each arm. Run from this directory with the
current development versions of aisdk and aisdk.evidence, Magpie and a
local R image. Run only two jobs at a time across the entire experiment.

```sh
python3 -B analysis_suite.py /tmp/independent --image "$LOCAL_IMAGE"
python3 -B analysis_suite.py /tmp/independent --batch 1
python3 -B analysis_score.py /tmp/independent 1 mask
# Review review-1/packet without opening key.json. Fill ratings.csv.
python3 -B analysis_score.py /tmp/independent 1 grade
```

Repeat the three batch commands for 2 and 3. The first command creates a
new directory and freezes cases, replacement rows, Python reference values,
model IDs, order, limits and file hashes in the plan. Record the package
commits used for each batch separately. The R driver receives one original
CSV and a question. It cannot pass the held-out CSV or Python results to
either model. The scoring script operates outside the model containers.

The CLI arm is the direct provider loop in `trial.R`. It uses the same
transport, terminal, optional plot viewer, worker settings and deadlines
as the isolated arm. It receives no automatic preflight, review or forced
last turn. Earlier delivery experiments gave both arms a public preflight.
Keep those results separate. The new SDK arm counts clean-replay feedback,
an independent R calculation, image and caption reviews, a text assessment
and any repairs. Shared limits are 12 model requests, 3200 output tokens
per request, 28 terminal invocations and 300 seconds. The two arms have
the same worker in each pair. Qwen handles independent code, vision and
prose in fresh contexts. GLM separately examines the transcribed caption.
An independent context may share the worker's model and its mistakes.

For each masked ID enter 0 or 1 for both images and the entire report.
Check every label, unit, annotation, title and conclusion against the
question and the separate reference rows. Check the actual ranking,
support, gap, limitations and any additional statements. Distinguish
percentage points from a relative percentage. Record missing work as 0.
No fluency credit. The scorer also checks numerical values, clean replay,
bar geometry and a shuffled subset. Compare totals on complete pairs and
also report all attempts and missing usage. Review tokens are included
in total tokens. Avoid counting them twice.

### Protected review budget

Run each of batches 12 through 15 in a new directory. Each batch contains
two fresh problems, two worker models and both arms of each pair. Inputs
come from R datasets, MASS, boot and ggplot2. The protocol, worker limits
and scorer above are unchanged. Prepare all batches before the first live
run. Freeze the installed packages and retain their source revisions.

```sh
python3 -B finish_suite.py "$OUT" 12 prepare --image "$IMAGE"
python3 -B finish_suite.py "$OUT" 12 run
python3 -B finish_suite.py "$OUT" 12 mask
# Fill review-12/ratings.csv using only the packet, before opening key.json.
python3 -B finish_suite.py "$OUT" 12 grade
```

With a planned review the last four calls are protected for writing,
verification, correction and a second verification. A passing draft
finishes early. Record both the first prose check and the total number of
calls. Count budget stops and absent reports as failed deliveries. A fresh
run of a previously failed case is diagnostic and never enters the blind
cohort.

### Recovery and WorkBuddy comparison

Run from this directory using the same local Docker image, Magpie gateway
and installed pair of packages throughout the study. The host also needs
carData, nlme, lattice, MASS and boot. The model IDs are explicit in
`recovery_suite.py`. Check availability before launch. This study sends
requests to WorkBuddy and consumes account quota.

```sh
python3 -B recovery_suite.py "$OUT" prepare --image "$IMAGE"
python3 -B verify_recovery.py "$OUT"
python3 -B recovery_suite.py "$OUT" verify
python3 -B recovery_suite.py "$OUT" run >"$OUT/driver.log" 2>&1
# Review only wave*/review-*/packet. Complete and seal all ratings first.
for batch in $(seq 37 54); do
  python3 -B recovery_suite.py "$OUT" grade --batch "$batch"
done
```

Preparation registers all 18 batches, the schedule, driver, scoring rules
and inputs together. Record the installed package and source hashes before
starting. Keep the launch log and model identities hidden from the reader
until all judgments have been sealed. There are 27 tasks and 18 worker
routes. Each task is assigned two routes. Each pairing runs twice, in
opposite arm order, with disjoint omissions for the two transfer tests.
Worker and bare CLI share a model within each pair. Kimi K3.2 Flash reads
the chart, recomputes and checks prose in separate contexts. GLM 5.3 Flash
checks the caption. These are additional calls within the same allowance.

The scheduler runs at most nine pairs concurrently and serializes the
two arms within each pair. A sealed trial is never rerun. Count interrupted
or partial starts as failures and preserve their usage ledgers. Recompute
the score from the unchanged packet and ratings. Report latency and
missing usage alongside delivery, and avoid cross-model rankings from
different task sets. The two rounds share tasks and are not independent.

### Audit a sealed field study offline

Run this checkout's verifier from the field directory. Give it the extracted
study directory and the SHA-256 of `freeze.json` recorded before the run.
Use Python 3.10 or later with NumPy and Pillow. The optional workshop audit
also needs R, jsonlite and the local data directory from Intro-to-DGE-master.

```sh
python3 -B -m unittest test_study
python3 -B verify_study.py "$STUDY" --digest "$FROZEN"
python3 -B verify_study.py "$DGE_STUDY" --digest "$DGE_FROZEN" --workshop "$DATA"
```

The verifier checks the scheduled arms, disjoint record omissions, request
accounting, masked answers and chart copies. It rebuilds per-trial scores
in a temporary directory using the existing ratings. Keep the original
ratings and the registration digest separately. Internal consistency alone
cannot establish when a rating was made or whether the semantic judgment
was correct. No worker program or archived Python module needs to run.

The ten workshop questions in `workshop/questions.py` are an original
evaluation using three local data files. Six questions share the fractional
mouse count matrix. Four assess identifier loss and annotation joins on
human tables. The two sources remain separate. The workshop option checks
source digests, rebuilds numeric key projections, and verifies every original
and held-out target using both Python and R. The course answer keys, source
tables, model responses and credentials are outside this repository.

### Inspect agent trajectories offline

After sealing the ratings, generate a local, standalone comparison page
from one or more extracted studies with distinct trial IDs. Each study
must include the results directory with trials and stop diagnoses.

```sh
python3 -B -m unittest test_replay
python3 -B replay.py --study "$STUDY" "$FROZEN" --output comparison.html
```

The exporter checks each study before writing a new file. The viewer
pairs the worker and CLI by batch, task and model. Search for a trial ID
or filter by failure type. Select a request for duration, model and usage.
Missing bills stay unknown. Tool exit codes are in a separate sequence
because the archive does not associate every command with a request.

Only final answers, ratings, stop diagnoses, plots, reference values,
billing and audit metadata are included. Claim IDs refer to the last
reviewed candidate and citations index the original reference rows.
A rejected candidate may have no final answer. The viewer never replays
commands or requests. Keep the exported file private if the tasks,
answers or artifacts contain private data.

### Compare three agents on published tables

The CLI used in paired studies is the minimal R loop in `trial.R`.
A separate option launches the installed Claude Code executable. It
keeps the Claude Code system prompt and streaming Messages protocol.
It uses a temporary home, print mode, `--bare`, no built-in tools or saved
session and only the bench MCP terminal. Terminal commands and plot reads
run in the same disposable offline container used for the other two arms.
A loopback proxy allows the registered WorkBuddy model, meters retries
and counts cache reads and writes. No provider key is passed to the CLI.

This measures the three harnesses with a common worker model. Protocol
conversion, image representation, caching and startup overhead can differ.
The result does not measure the Claude model family or an unrestricted
Claude Code session. Include reviewer usage in the SDK totals and keep
missing usage separate. Compare all starts as well as matched complete
ledgers and jointly successful runs.

**Verify an existing study offline.** Use Python 3.10+, Pillow, NumPy,
lxml, R and jsonlite. The `--papers` option additionally rebuilds the
projections from local CC BY 4.0 JATS files named `PMC<number>.xml`.
For a three-way archive without local original articles, use
`--triplets` in place of `--papers "$XML"`.

```sh
python3 -B -m unittest test_study test_replay test_papers
python3 -B verify_study.py "$STUDY" --digest "$FROZEN" --papers "$XML"
python3 -B replay.py --triplets --study "$STUDY" "$FROZEN" --output triplets.html
```

Ten papers provide 14 tables. See `papers/sources.py` for the PMCID and
table anchors. Each numeric record maps back to its original body row.
Keys preserve identity within an excerpt. These tasks check computations
on published summaries and cannot re-estimate underlying experimental
effects. Python and R compute reference values independently. Neither
solution nor the held-out data enters the worker container.

**Register a new comparison.** Use a fresh output directory, the same
local image and gateway as above, and an installed Claude Code CLI
(tested with 2.1.346). Preparation checks all 40 target tables. Keep
the registration, CLI version and hash, package and driver hashes, and
rubric before running. Check all 18 routes first.

```sh
python3 -B recovery_suite.py "$OUT" prepare --image "$IMAGE" --papers "$XML"
python3 -B recovery_suite.py "$OUT" verify
```

The separate `run` command above consumes provider quota. It schedules
40 triplets in waves 77 through 86, at most nine at once. Each job runs
serially and reverses order on the second pass. The worker may use
12 model calls including review, 28 tools and 300 seconds. Do not expose
the key or inspect individual runs before reading the anonymous packets.
Seal every rating before using `grade --batch` for the ten waves.

### Auditing the process behind a correct table

Check one publication at a time. For example, inspect the comparison
labels, leading-edge membership and repeated-member control from the
four tables of PMC12416748 with the command below. The other nine names
are listed by the command's `--help` option.

```sh
PAPER_XML="$XML" python3 -B -m papers.article leading
```

Read the methods, table body and notes together. The original XML can
contain inconsistent captions (see PMC10782912, TB2 and TB3). The
projection checks the publication, table ID and exact header order
before interpreting positional fields. The study verifier also checks
the XML digest. The driver requires a group column by default. A task
that constructs its own groups must register `derived_groups: true`
in its settings. Missing input never selects that mode.

**Optional post-study checks.** Verify the study first. The next
command runs untrusted submissions in fresh offline Docker containers.
Supply a trusted local image ID and a new output path outside the
extracted study. It uses no model. Keep the original scores sealed.

```sh
python3 -B -m papers.probe "$STUDY" "$PROBES" --digest "$FROZEN" --image "$IMAGE"
```

Inspect `probes.csv` and the saved outputs. Reversing rows and columns
while renaming identifiers tests input dependence. The second check
targets a different computation in each paper. R and Python independently
compute the expected values. The third removes a required grouping
field where the groups cannot be recovered directly. Distinguish
explicit errors, silent numerical mismatches and unavailable scripts.
A missing result alone cannot prove a useful refusal. Plot geometry
is a separate diagnostic. These altered inputs are controls, never
additional observations, blind trials or evidence of a biological effect.

### Incomplete artifact checks

Run `python3 -B verify_partial.py IMAGE` with the local trial image to exercise
the R preflight inside disposable offline containers. No model is called.
A nonempty script plus only one output now produces feedback naming the
missing or empty file. No table or chart is approved at that point. An
absent script, a changed input digest, and unsafe paths cannot trigger this
feedback. For planned reviews this lets the host offer a bounded correction
if the remaining budget still covers rechecking and a verified answer.
The archived study keeps its original driver and scores.
