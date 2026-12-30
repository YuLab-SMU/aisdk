"""Run fixed paired jobs. Only the independent scorer has access to held-out answers."""
import argparse
from concurrent.futures import ThreadPoolExecutor
import csv
import hashlib
import io
import json
from pathlib import Path
import random
import shutil
import subprocess
import time

from audit_cases import CASES, REPORT, score
from paired import HERE, MODELS, box, docker, put, replay, run_driver

RULES = ("Work in this offline R project. Read input.csv. Write and run analysis.R to create result.csv "
         "and plot.png. The script must work on new observations and in any row order. Use exactly numeric "
         "group,n,value CSV columns with headers, full precision. Draw separate solid vertical bars of one "
         "contrasting color on white, ascending numeric key, starting at zero. Use a short descriptive title, "
         "legible units, all group labels and generous margins. Verify the rendered plot and numbers. "
         "Use the terminal efficiently. You have at most 12 model calls including any reviews, 28 tool calls "
         "and 300 seconds. Leave time for a conclusion. No network, no changes to input.csv.")
LIMITS = dict(calls=12, output=3200, seconds=300, tools=28)
RUBRIC = ("Count every launched trial. Strict = normal completed answer with correct free prose, "
          "unrounded correct table, clean reproducible table and chart, plus valid new-data table and "
          "chart. Compare all counts, keys, measurements at 1e-7, heights, headings, axes, units, "
          "clipping and direction. Read masked reports for leader, support, value, second, gap, units, "
          "limitation and every other factual assertion. No partial credit. Count all model tokens, "
          "including review, image, retries and blocked output. Identify missing usage separately.")


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def setup(base, image):
    base.mkdir(parents=True)
    (base/'runs').mkdir()
    for file in ('trial.R','paired.py','delivery.R','delivery_gate.py'):
        shutil.copyfile(HERE/file, base/'runs'/file)
    return dict(image=docker("image","inspect",image,"--format","{{.Id}}").decode().strip(),
                reviewer=MODELS['qwen'], caption=MODELS['glm'])


def trial(base, settings, name, unit, request, key, arm, original, held=None, prior=None, models=MODELS):
    work = base/'runs'/f'{name}-{key}-{arm}'
    work.mkdir()
    (work/'question.txt').write_text(request.strip()+'\n')
    (work/'rules.txt').write_text(RULES+'\n')
    (work/'visible.csv').write_bytes(original)
    (work/'input.sha256').write_text(sha(work/'visible.csv')+'\n')
    (work/'delivery.json').write_text(json.dumps(dict(image=settings['image'])))
    (work/'analysis.json').write_text(json.dumps(dict(**settings,unit=unit)))
    with box(settings['image'], 'input.csv',original) as cid:
        if prior: put(cid,'analysis.R',prior)
        if arm=='claude':
            from claude_trial import run
            run(cid,models[key],work,LIMITS)
            (work/'driver.exit').write_text(str(json.loads((work/'trace.json').read_text())['claude']['exit']))
        else:
            run_driver(work.parent/'trial.R',cid,arm,models[key],work,LIMITS['calls'],LIMITS['output'])
    if (work/'analysis.R').exists():
        for mode,data in [('clean',original),('hold',held)]:
            if data:
                replay(settings['image'],'input.csv',data,(work/'analysis.R').read_bytes(),work/mode)


def prepare(base, image):
    settings = setup(base,image)
    src = base/'cases'
    subprocess.run(['Rscript','--vanilla',HERE/'audit_data.R',src],check=True)
    schedule = []
    for i, (name,(unit,question)) in enumerate(CASES.items()):
        original = (src/f'{name}.csv').read_text()
        reader = csv.DictReader(io.StringIO(original))
        rows = list(reader)
        rng = random.Random(27150+i)
        rng.shuffle(rows)
        held = rows[len(rows)//8:]
        with (src/f'{name}-held.csv').open('w',newline='') as out:
            writer = csv.DictWriter(out, fieldnames=reader.fieldnames)
            writer.writeheader()
            writer.writerows(held)
        for tag,records in [('clean',rows),('hold',held)]:
            table = score(name,records)
            assert len(table)>=2 and all(x[2]>0 for x in table)
            (src/f'{name}-{tag}.json').write_text(json.dumps(table))
        (src/f'{name}.txt').write_text(f'{question} Unit: {unit}. {REPORT}\n')
        for j,key in enumerate(MODELS):
            arms = ['cli','isolated']
            if (i+j)%2: arms.reverse()
            schedule.append(dict(batch=i//2+1,name=name,unit=unit,key=key,arms=arms))
    fixed = {str(f.relative_to(base)):sha(f) for root in (src,base/'runs') for f in root.glob('*')}
    plan = dict(settings=settings,schedule=schedule,sha256=fixed,models=MODELS,limits=LIMITS,
                rules=RULES,rubric=RUBRIC,registered=time.time(),
                scripts={x:sha(HERE/x) for x in ['analysis_suite.py','audit_cases.py','audit_data.R']})
    (base/'plan.json').write_text(json.dumps(plan,indent=2))


def execute(base, batch, models=MODELS, workers=2):
    plan = json.loads((base/'plan.json').read_text())
    assert plan['models']==models and plan['limits']==LIMITS and plan['rules']==RULES
    assert 1 <= workers <= 12
    assert all(sha(base/f)==h for f,h in plan['sha256'].items())
    assert all(sha(HERE/f)==h for f,h in plan['scripts'].items())

    def pair(job):
        name = job['name']
        src = base/'cases'
        for arm in job['arms']:
            trial(base,plan['settings'],name,job['unit'],(src/f'{name}.txt').read_text(),job['key'],arm,
                  (src/f'{name}.csv').read_bytes(),(src/f'{name}-held.csv').read_bytes(),models=models)
    with ThreadPoolExecutor(max_workers=workers) as pool:
        list(pool.map(pair,[job for job in plan['schedule'] if job['batch']==batch]))


if __name__=='__main__':
    p = argparse.ArgumentParser()
    p.add_argument('base',type=Path)
    p.add_argument('--image')
    p.add_argument('--batch',type=int,choices=[1,2,3])
    a = p.parse_args()
    if a.image: prepare(a.base.resolve(),a.image)
    if a.batch: execute(a.base.resolve(),a.batch)
