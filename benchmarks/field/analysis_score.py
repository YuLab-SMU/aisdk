"""Mask outputs before reading them, then join fixed judgments and score every start."""
import argparse
import csv
import json
import math
from pathlib import Path
from random import SystemRandom
import shutil

from analysis_suite import sha
from delivery_gate import bar_check, digest_plot, numeric_rows


def read(path, default=None):
    return json.loads(path.read_text()) if path.exists() else default


def write_rows(path, rows):
    with path.open('w', newline='') as stream:
        writer = csv.DictWriter(stream, fieldnames=list(rows[0]))
        writer.writeheader()
        writer.writerows(rows)


def inspect(root, ref):
    # Numeric and pixel checks are independent. A correct chart is possible
    # even when headers or sample sizes in the CSV are broken.
    try:
        tab = numeric_rows(root/'result.csv')
        data = len(tab)==len(ref) and all(
            row[:2]==expected[:2] and abs(row[2]-expected[2])<=1e-7*max(1,abs(expected[2]))
            for row,expected in zip(tab,ref))
    except (OSError, ValueError, TypeError, OverflowError, csv.Error):
        data = False
    try:
        pic = digest_plot(root/'plot.png')
        geometry = bar_check(root/'plot.png',ref)=='match'
    except (OSError,ValueError,OverflowError):
        pic, geometry = None, False
    return dict(table=data, pixels=pic, geometry=geometry)


def mask(base, plan, batch, prefix):
    cases = base/'cases'
    names = [(job,arm) for job in plan['schedule'] if job['batch']==batch for arm in job['arms']]
    SystemRandom().shuffle(names)
    keys, ratings, reports = {}, [], []
    packet = prefix/'packet'
    packet.mkdir(parents=True)
    for i,(job,arm) in enumerate(names):
        name = job['name']
        root = base/'runs'/f"{name}-{job['key']}-{arm}"
        assert (root/'driver.exit').exists()
        label = f'B{batch}-{i+1:02}'
        trace = read(root/'trace.json', {})
        keys[label] = dict(job=job,arm=arm,files={str(p.relative_to(root)):sha(p)
                            for p in root.rglob('*') if p.is_file()})
        reports.append(dict(id=label, case=name, answer=trace.get('text','')))
        for mode, folder in [('original',root),('held',root/'hold')]:
            if (folder/'plot.png').is_file():
                try:
                    digest_plot(folder/'plot.png')
                except (OSError,ValueError):
                    continue
                shutil.copyfile(folder/'plot.png',packet/f'{label}-{mode}.png')
        ratings.append(dict(id=label,original='',held='',prose='',notes=''))
        for tag in ['clean','hold']:
            shutil.copyfile(cases/f'{name}-{tag}.json',packet/f'{name}-{tag}.json')
        shutil.copyfile(cases/f'{name}.txt',packet/f'{name}.txt')
    (prefix/'key.json').write_text(json.dumps(keys))
    (packet/'reports.json').write_text(json.dumps(reports,ensure_ascii=False,indent=2))
    write_rows(prefix/'ratings.csv',ratings)


def grade(base, plan, batch, prefix):
    rows = []
    provider = plan['settings'].get('provider', 'westlakehpc')
    assert provider in ('westlakehpc', 'workbuddy')
    keys = read(prefix/'key.json')
    with (prefix/'ratings.csv').open() as stream:
        ratings = list(csv.DictReader(stream))
    assert len(keys)==len(ratings) and set(keys)=={r['id'] for r in ratings}
    for rating in ratings:
        label = rating['id']
        record = keys[label]
        job,arm = record['job'], record['arm']
        name = job['name']
        root = base/'runs'/f"{name}-{job['key']}-{arm}"
        assert all(sha(root/k)==v for k,v in record['files'].items())
        assert all(rating[k] in ('0','1') for k in ('original','held','prose'))
        trace = read(root/'trace.json',{})
        usage = read(root/'usage.json',[])
        if trace:
            assert len(usage)==len(trace['requests'])
        complete = trace.get('status')=='completed' and bool(trace.get('text','').strip())
        known = [r for r in usage if r.get('tokens') is not None]
        expected = {'worker': [plan['models'][job['key']]],
                    'review': [plan['settings'][k] for k in ('caption','reviewer')]}
        for r in usage:
            if r.get('returned_model') is not None:
                assert r['returned_model'] in [provider+'/'+m for m in expected[r['role']]]
        for r in known:
            assert r['tokens']==r['prompt']+r['output'] and r.get('returned_model')
        assert len(usage)<=plan['limits']['calls'] and (arm=='isolated' or all(r['role']=='worker' for r in usage))
        ref = read(base/'cases'/f'{name}-clean.json')
        raw = inspect(root,ref)
        clean = inspect(root/'clean',ref)
        hold = inspect(root/'hold',read(base/'cases'/f'{name}-hold.json'))
        def ran(folder):
            path = root/folder/'exit.txt'
            return path.is_file() and path.read_text()=='0'
        replay = (ran('clean') and clean['table'] and raw['table'] and
                  bool(raw['pixels']) and raw['pixels']==clean['pixels'] and
                  numeric_rows(root/'result.csv')==numeric_rows(root/'clean/result.csv'))
        refreshed = ran('hold') and hold['table']
        visual = raw['geometry'] and rating['original']=='1'
        next_visual = hold['geometry'] and rating['held']=='1'
        prose = rating['prose']=='1'
        assert not prose or bool(trace.get('text','').strip())
        strict = complete and replay and refreshed and visual and next_visual and prose
        details = trace.get('delivery') or {}
        rows.append(dict(id=label,batch=batch,case=name,model=job['key'],arm=arm,
            status=trace.get('status','no_trace'),reason=(trace.get('decision') or {}).get('reason',''),
            completed=int(complete),table=int(raw['table']),replay=int(replay),refresh=int(refreshed),
            chart=int(visual),held_chart=int(next_visual),prose=int(prose),strict=int(strict),
            calls=len(usage),missing=len(usage)-len(known),tokens=sum(r['tokens'] for r in known),
            review_tokens=sum(r['tokens'] for r in known if r['role']=='review'),
            fixes=len(trace.get('corrections') or []),corrected=int(bool(details.get('corrected'))),
            seconds=trace.get('seconds'),notes=rating['notes']))
        if 'process' in plan:
            check = root/'process'
            digest = check/'input.sha256'
            reference = read(base/'cases'/f'{name}-process.json')
            intact = (digest.is_file() and digest.read_bytes()==sha(base/'cases'/f'{name}-process.csv').encode()
                      and (check/'analysis.R').is_file() and sha(check/'analysis.R')==sha(root/'analysis.R'))
            process = ran('process') and intact and inspect(check,reference)['table']
            rows[-1].update(prior_strict=int(strict),process=int(process),strict=int(strict and process))
    write_rows(prefix/'scores.csv',rows)


if __name__=='__main__':
    parser = argparse.ArgumentParser()
    parser.add_argument('base',type=Path)
    parser.add_argument('batch',type=int,choices=[1,2,3])
    parser.add_argument('mode',choices=['mask','grade'])
    a = parser.parse_args()
    config = read(a.base/'plan.json')
    assert all(sha(a.base/k)==v for k,v in config['sha256'].items())
    (mask if a.mode=='mask' else grade)(a.base,config,a.batch,a.base/f'review-{a.batch}')
