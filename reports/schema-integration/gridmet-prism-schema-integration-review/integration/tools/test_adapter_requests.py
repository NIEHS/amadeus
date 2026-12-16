"""PRISM CLI failures; mutate only metadata copies and temporary index files."""
from pathlib import Path
import argparse,json,csv,copy,subprocess,hashlib
p=argparse.ArgumentParser();p.add_argument('--config',required=True,type=Path);p.add_argument('--output',required=True,type=Path);a=p.parse_args();r=Path(__file__).resolve().parents[1];out=a.output.resolve();out.mkdir(parents=True,exist_ok=False)
q=json.loads((r/'examples/prism-bounded.json').read_text());q['sites_csv']=str(r/'examples/sites.csv');cfg=a.config.resolve();raw=json.loads(cfg.read_text());index=Path(raw['cache_index']);index=index if index.is_absolute()else cfg.parent/index
cases=[]
def case(name,change,error):
 request=copy.deepcopy(q);change(request);cases.append((name,request,cfg,error))
case('unknown_metric',lambda q:q.update(metrics=['not_a_metric']),'REQUEST_INVALID')
case('leap_day_target',lambda q:q.update(target_date='2024-02-29'),'UNSUPPORTED_LEAP_DAY')
case('percentile_cross_year_window',lambda q:q.update(target_date='2025-01-05',metrics=['percentile'],reference_year=None,historical_baseline_start_year=None,historical_baseline_end_year=None),'UNSUPPORTED_YEAR_BOUNDARY_WINDOW')
case('percentile_leap_window',lambda q:q.update(target_date='2025-02-20',metrics=['percentile'],reference_year=None,historical_baseline_start_year=None,historical_baseline_end_year=None),'UNSUPPORTED_LEAP_WINDOW')
case('baseline_includes_target',lambda q:q.update(historical_baseline_end_year=2025),'HISTORICAL_BASELINE_NOT_PRIOR_TO_TARGET')
case('one_year_baseline',lambda q:q.update(historical_baseline_start_year=2020,historical_baseline_end_year=2020),'HISTORICAL_BASELINE_TOO_SHORT')
case('unknown_profile',lambda q:q.update(profile='not-a-profile'),'UNSUPPORTED_PROFILE')
case('before_prism_coverage',lambda q:q.update(reference_year=1980),'REQUEST_INVALID')
case('missing_baseline_pair',lambda q:q.pop('historical_baseline_end_year'),'HISTORICAL_BASELINE_PAIR_REQUIRED')
case('reversed_baseline',lambda q:q.update(historical_baseline_start_year=2021,historical_baseline_end_year=2020),'HISTORICAL_BASELINE_REVERSED')
case('missing_cache',lambda q:q.update(historical_baseline_start_year=1989,historical_baseline_end_year=1990),'CACHE_COVERAGE_MISSING')
for name,old,new,error in [('wrong_metadata_unit','Degrees C','Degrees K','SOURCE_UNIT_OR_PACKING'),('wrong_metadata_clock','1200 UTC-1200 UTC','0700 UTC-0700 UTC','SOURCE_TEMPORAL_SUPPORT'),('wrong_metadata_date','<begdate>20250205</begdate>','<begdate>20250204</begdate>','SOURCE_DATE_COVERAGE')]:
 with index.open()as f:reader=csv.DictReader(f);fields=reader.fieldnames;rows=list(reader)
 row=next(x for x in rows if x['date']==q['target_date']);text=Path(row['metadata_xml']).read_text();assert old in text
 xml=out/(name+'.xml');xml.write_text(text.replace(old,new));row['metadata_xml']=str(xml);row['metadata_sha256']=hashlib.sha256(xml.read_bytes()).hexdigest()
 idx=out/(name+'.csv')
 with idx.open('w')as f:w=csv.DictWriter(f,fieldnames=fields,lineterminator='\n');w.writeheader();w.writerows(rows)
 config=out/(name+'-config.json');config.write_text(json.dumps({'cache_index':str(idx)}));cases.append((name,copy.deepcopy(q),config,error))
with index.open()as f:reader=csv.DictReader(f);fields=reader.fieldnames;rows=list(reader)
rows=[x for x in rows if x['date']!='1991-01-21']
idx=out/'missing-percentile-date.csv'
with idx.open('w')as f:w=csv.DictWriter(f,fieldnames=fields,lineterminator='\n');w.writeheader();w.writerows(rows)
config=out/'missing-percentile-config.json';config.write_text(json.dumps({'cache_index':str(idx)}))
full=json.loads((r/'examples/prism-full-baseline.json').read_text());full['sites_csv']=str(r/'examples/sites.csv')
cases.append(('missing_percentile_source_day',full,config,'CACHE_COVERAGE_MISSING'))
results=[]
for name,request,config,expected in cases:
 path=out/(name+'.json');path.write_text(json.dumps(request));dest=out/name
 proc=subprocess.run(['Rscript',str(r/'R/run_request.R'),'--request',str(path),'--config',str(config),'--output-root',str(dest)],text=True,stdout=subprocess.PIPE,stderr=subprocess.STDOUT)
 (out/(name+'.log')).write_text(proc.stdout);results.append(dict(test=name,expected=expected,exit_code=proc.returncode,passed=proc.returncode!=0 and expected in proc.stdout and not list(dest.glob('*/acceptance.json'))))
with(out/'adapter-request-tests.csv').open('w')as f:w=csv.DictWriter(f,fieldnames=results[0],lineterminator='\n');w.writeheader();w.writerows(results)
assert all(x['passed']for x in results),results
print('ADAPTER REQUEST REJECTIONS PASS:',len(results))
