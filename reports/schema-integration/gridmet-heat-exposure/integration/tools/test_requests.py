"""Developer CLI rejection tests. R dependencies/config are supplied by the caller."""
from pathlib import Path
import argparse,json,subprocess,csv,copy,shutil
p=argparse.ArgumentParser();p.add_argument('--config',required=True,type=Path);p.add_argument('--output',required=True,type=Path);a=p.parse_args()
r=Path(__file__).resolve().parents[1];out=a.output.resolve();out.mkdir(parents=True,exist_ok=False)
request=json.loads((r/'examples/all-metrics.json').read_text());request['sites_csv']=str(r/'examples/sites.csv');config=a.config.resolve();results=[]
cases=[]
def case(name,change,error):
 q=copy.deepcopy(request);change(q);cases.append((name,q,error))
case('unknown_metric',lambda q:q.update(metrics=['unknown']),'REQUEST_INVALID')
case('duplicate_metric',lambda q:q.update(metrics=['percentile','percentile'],reference_year=None),'METRIC_SELECTION_INVALID')
case('missing_reference_year',lambda q:q.pop('reference_year'),'REFERENCE_YEAR_REQUIRED_OR_INVALID')
case('unused_reference_year',lambda q:q.update(metrics=['percentile']),'REFERENCE_YEAR_NOT_USED')
case('leap_day',lambda q:q.update(target_date='2024-02-29'),'UNSUPPORTED_LEAP_DAY')
case('unavailable_year',lambda q:q.update(target_date='2026-02-05'),'CACHE_COVERAGE_MISSING')
dups=out/'duplicate-sites.csv';dups.write_text('site_id,lon,lat\nraleigh,-78.6382,35.7796\nraleigh,-104.9903,39.7392\n')
case('duplicate_sites',lambda q:q.update(sites_csv=str(dups)),'SITES_INVALID')
raw_config=json.loads(config.read_text());index_path=Path(raw_config['cache_index'])
if not index_path.is_absolute():index_path=config.parent/index_path
with index_path.open()as f:
 reader=csv.DictReader(f);fields=reader.fieldnames;bad_rows=list(reader)
for row in bad_rows:
 row['path']=str((index_path.parent/row['path']).resolve()) if not Path(row['path']).is_absolute() else row['path']
 row['sha256']='0'*64
bad_index=out/'bad-index.csv'
with bad_index.open('w')as f:
 writer=csv.DictWriter(f,fieldnames=fields);writer.writeheader();writer.writerows(bad_rows)
bad_config=out/'bad-config.json';bad_config.write_text(json.dumps({'cache_index':str(bad_index)}))
cases.append(('changed_source_identity',copy.deepcopy(request),'SOURCE_HASH_MISMATCH'))
drift=out/'changed-runtime';shutil.copytree(r,drift,ignore=shutil.ignore_patterns('reports','__pycache__'))
with(drift/'R/common.R').open('a')as f:f.write('\n# altered runtime\n')
cases.append(('changed_runtime',copy.deepcopy(request),'RUNTIME_CONTRACT_DRIFT'))
for name,q,expected in cases:
 f=out/f'{name}.json';f.write_text(json.dumps(q));output=out/name
 runtime=drift if name=='changed_runtime' else r
 cfg=bad_config if name=='changed_source_identity' else config
 cmd=['Rscript',str(runtime/'R/run_request.R'),'--request',str(f),'--config',str(cfg),'--output-root',str(output)]
 proc=subprocess.run(cmd,text=True,stdout=subprocess.PIPE,stderr=subprocess.STDOUT);(out/f'{name}.log').write_text(proc.stdout)
 results.append(dict(test=name,expected=expected,exit_code=proc.returncode,passed=proc.returncode!=0 and expected in proc.stdout and not list(output.glob('*/acceptance.json'))))
with(out/'request-tests.csv').open('w')as f:
 w=csv.DictWriter(f,fieldnames=results[0]);w.writeheader();w.writerows(results)
assert all(x['passed']for x in results),results
print('REQUEST REJECTIONS PASS:',len(results))
