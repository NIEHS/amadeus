"""Independent post-run oracle: selected baseline, complete percentile membership and type 7."""
from pathlib import Path
from datetime import date,timedelta,datetime
import argparse,csv,hashlib,json,math

p=argparse.ArgumentParser();p.add_argument('--runs',type=Path,required=True);p.add_argument('--output',type=Path,required=True);a=p.parse_args()
a.output.mkdir(parents=True,exist_ok=True)
checks=[];summary=[];outputs={};source_sets={}
root=Path(__file__).resolve().parents[1];runtime_sha=hashlib.sha256((root/'runtime-contract.json').read_bytes()).hexdigest()
def check(run,name,passed,detail=''):
    checks.append(dict(run=run.name,test=name,passed=bool(passed),detail=detail))
def quantile_type7(values,p):
    values=sorted(values);h=(len(values)-1)*p;k=math.floor(h)
    return values[k] if k==len(values)-1 else values[k]+(h-k)*(values[k+1]-values[k])

for run in sorted(a.runs.glob('run-*')):
    q=json.loads((run/'inputs/request.json').read_text());d=json.loads((run/'schema-instance.json').read_text());receipt=json.loads((run/'acceptance.json').read_text())
    if not q['profile'].startswith('prism'):continue
    obs={o['id']:o for o in d['observations']};target=date.fromisoformat(q['target_date'])
    effective=json.loads((run/'inputs/effective-reference-periods.json').read_text())
    expected_days=set()
    for y in range(1991,2021):
        anchor=date(y,target.month,target.day)
        expected_days.update(str(anchor+timedelta(days=i))for i in range(-15,16))
    years=list(range(q.get('historical_baseline_start_year',1991),q.get('historical_baseline_end_year',2020)+1))
    check(run,'selected_contiguous_baseline',effective['historical_average']['years']==years)
    check(run,'selected_baseline_count',effective['historical_average']['year_count']==len(years))
    all_ids=[e['id']for e in d['events']]
    check(run,'frozen_runtime_contract',receipt['runtime_contract_sha256']==runtime_sha)
    check(run,'daily_event_identity_unique',len(all_ids)==len(set(all_ids)))
    check(run,'technical_not_scientific_approval',receipt['technical_accepted']and not receipt['scientific_approved']and not receipt['production_approved'])
    for result in d['results']:
        members=[obs[m['observation']]for m in d['reference_members']if m['result']==result['id']]
        definition=next(x for x in d['definitions']if x['id']==result['definition'])
        expected_years=years if definition['reference_kind']=='historical_average'else[q['reference_year']]
        expected={str(date(y,target.month,target.day))for y in expected_years}
        check(run,'exact_selected_reference_dates',len(members)==len(expected)and{m['date']for m in members}==expected,result['id'])
        mean=sum(x['value']for x in members)/len(members);value=obs[result['target_observation']]['value']-mean
        check(run,'independent_mean_and_difference',abs(mean-result['reference_temperature'])<1e-8 and abs(value-result['value'])<1e-8,result['id'])
    for result in d['percentile_results']:
        members=[obs[m['observation']]for m in d['percentile_reference_members']if m['reference_set']==result['reference_set']]
        check(run,'all_930_dates_exactly_once',len(members)==930 and {m['date']for m in members}==expected_days,result['id'])
        check(run,'all_30_reference_years',len({m['date'][:4]for m in members})==30,result['id'])
        expected=quantile_type7([m['value']for m in members],result['probability'])
        check(run,'independent_sorted_type7',abs(expected-result['threshold_temperature'])<1e-8,result['id'])
        check(run,'independent_threshold_flag',result['meets_or_exceeds']==(obs[result['target_observation']]['value']>=expected),result['id'])
    norm=[]
    for f in (run/'science').glob('normalized-*.csv'):
        with f.open()as stream:norm.extend(csv.DictReader(stream))
    check(run,'native_control_and_conversion_for_all_observations',len(norm)==len(obs)and all(row['native_unit']=='Cel' and row['normalized_unit']=='K'and abs(float(row['native_value'])-float(row['control_value']))<1e-8 and abs(float(row['native_value'])+273.15-float(row['normalized_value']))<1e-8 and abs(obs[row['id']]['value']-float(row['normalized_value']))<1e-8 for row in norm))
    with(run/'query-parent-binding.csv').open()as stream:context=list(csv.DictReader(stream))
    profile=json.loads((run/'inputs/profile.json').read_text());start=datetime.combine(target,datetime.min.time())+timedelta(seconds=profile['label_to_interval_start_seconds']);end=start+timedelta(days=1)
    check(run,'native_context_unit_and_physical_interval',len(context)==len(d['results'])and all(x['original_parent_native_unit']=='Cel'and x['source_date_label']==str(target)and abs(float(x['difference']))<1e-8 and datetime.fromisoformat(x['parent_valid_time_start_utc'].replace('Z','+00:00')).replace(tzinfo=None)==start and datetime.fromisoformat(x['parent_valid_time_end_utc'].replace('Z','+00:00')).replace(tzinfo=None)==end for x in context))
    key=(years[0],years[-1]);outputs[key]=d
    source_sets[key]=sorted((x['sha256'],x['size_bytes'])for x in d['assets']if x['evidence_kind']=='downloaded_daily_grid')
    check(run,'all_932_native_source_assets',len(source_sets[key])==932)

    summary.append(dict(run=run.name,baseline_start_year=years[0],baseline_end_year=years[-1],historical_reference_years=len(years),observations=len(obs),comparison_results=len(d['results']),percentile_results=len(d['percentile_results']),percentile_reference_days_per_site=930 if d['percentile_results']else 0))

assert (1991,2020)in outputs and(2001,2020)in outputs
first=outputs[1991,2020];second=outputs[2001,2020]
def pcts(d):
    observations={o['id']:o for o in d['observations']}
    return{(observations[x['target_observation']]['site_id'],x['probability']):(x['threshold_temperature'],x['meets_or_exceeds'])for x in d['percentile_results']}
check(a.runs,'percentile_independent_of_average_baseline',pcts(first)==pcts(second))
check(a.runs,'identical_native_source_identities',source_sets[1991,2020]==source_sets[2001,2020])
for name,rows in [('full-baseline-audit.csv',checks),('full-baseline-summary.csv',summary)]:
    with(a.output/name).open('w')as f:w=csv.DictWriter(f,fieldnames=rows[0]);w.writeheader();w.writerows(rows)
assert all(c['passed']for c in checks),[c for c in checks if not c['passed']]
print('FULL BASELINE AUDIT PASS:',len(checks),'checks')
