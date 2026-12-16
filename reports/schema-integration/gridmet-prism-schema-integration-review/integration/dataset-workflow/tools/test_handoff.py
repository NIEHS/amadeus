"""Maintainer rejection tests on COPIES/new requests; accepted parent publications stay read-only."""
from pathlib import Path
import argparse
import copy
import csv
import json
import shutil
import subprocess

p=argparse.ArgumentParser()
p.add_argument('--ordinary',type=Path,required=True)
p.add_argument('--references',type=Path,required=True)
p.add_argument('--output',type=Path,required=True)
a=p.parse_args()
if a.output.exists():raise SystemExit('Fresh test output required')
a.output.mkdir(parents=True);out=a.output.resolve();root=Path(__file__).resolve().parents[2]
base=json.loads((root/'examples/gridmet-custom-2001-2020.json').read_text())
base['sites_csv']=str((root/'examples/sites.csv').resolve())
config={'ordinary_publication':str(a.ordinary.resolve()),'reference_publication':str(a.references.resolve())}
cases=[('wrong_target_date','PARENT_TARGET_MEMBERSHIP'),('wrong_site','PARENT_TARGET_MEMBERSHIP'),
       ('wrong_coordinate','PARENT_TARGET_MEANING'),('wrong_dataset_parent','PARENT_TARGET_MEMBERSHIP'),
       ('changed_parent_bytes','PARENT_PUBLICATION_REJECTED'),('missing_reference_year','PARENT_REFERENCE_COVERAGE'),
       ('wrong_reference_publication_type','PARENT_PUBLICATION_REJECTED')]
report=[]
for name,expected in cases:
    dest=out/name;dest.mkdir();request=copy.deepcopy(base);cfg=copy.deepcopy(config)
    if name=='wrong_target_date':request['target_date']='2025-02-06'
    if name in ['wrong_site','wrong_coordinate']:
        rows=list(csv.DictReader(Path(base['sites_csv']).open()))
        if name=='wrong_site':rows[0]['site_id']='unrequested'
        else:rows[0]['lon']='-90'
        with(dest/'sites.csv').open('w')as f:
            w=csv.DictWriter(f,fieldnames=rows[0].keys());w.writeheader();w.writerows(rows)
        request['sites_csv']=str(dest/'sites.csv')
    if name=='wrong_dataset_parent':request['profile']='prism-tmax-reference-review-v1'
    if name=='changed_parent_bytes':
        parent=dest/'parent-copy';shutil.copytree(a.ordinary,parent)
        with(parent/'ordinary-values.csv').open('a')as f:f.write('\nchanged test bytes\n')
        cfg['ordinary_publication']=str(parent)
    if name=='missing_reference_year':request['reference_year']=2022
    if name=='wrong_reference_publication_type':cfg['reference_publication']=str(a.ordinary.resolve())
    (dest/'request.json').write_text(json.dumps(request));(dest/'config.json').write_text(json.dumps(cfg))
    with(dest/'console.log').open('w')as log:
        r=subprocess.run(['Rscript',str(root/'R/run_request.R'),'--request',str(dest/'request.json'),
            '--config',str(dest/'config.json'),'--output-root',str(dest/'runs')],stdout=log,stderr=subprocess.STDOUT)
    text=(dest/'console.log').read_text();accepted=list((dest/'runs').glob('*/acceptance.json'))
    passed=r.returncode!=0 and expected in text and not accepted
    report.append(dict(case=name,expected=expected,exit_code=r.returncode,accepted_outputs=len(accepted),passed=passed))
with(out/'handoff-rejections.csv').open('w')as f:
    w=csv.DictWriter(f,fieldnames=report[0].keys());w.writeheader();w.writerows(report)
for r in report:print(r['case'],r['passed'])
if not all(r['passed'] for r in report):raise SystemExit('HANDOFF_REJECTION_FAILURE')
