"""Independent comparison of default/custom gridMET requests on one pinned runtime."""
from pathlib import Path
from datetime import date, datetime, timedelta, timezone
import argparse, csv, hashlib, json, math

p = argparse.ArgumentParser()
p.add_argument('--default', type=Path, required=True)
p.add_argument('--custom', type=Path, required=True)
p.add_argument('--output', type=Path, required=True)
a = p.parse_args()
a.output.mkdir(parents=True, exist_ok=False)
root = Path(__file__).resolve().parents[1]
sha = lambda f: hashlib.sha256(f.read_bytes()).hexdigest()
runtime = sha(root/'runtime-contract.json')
checks, result_rows, datasets = [], [], {}

def read_json(p):
    return json.loads(p.read_text())

def check(case, name, passed, detail=''):
    checks.append(dict(case=case, test=name, passed=bool(passed), detail=detail))

def quantile(values, probability):
    values=sorted(values); h=(len(values)-1)*probability; k=math.floor(h)
    return values[k] if k==len(values)-1 else values[k]+(h-k)*(values[k+1]-values[k])

for label, run in [('default',a.default), ('custom',a.custom)]:
    q=read_json(run/'inputs/request.json'); doc=read_json(run/'schema-instance.json')
    approval=read_json(run/'acceptance.json'); effective=read_json(run/'inputs/effective-reference-periods.json')
    profile=read_json(run/'inputs/profile.json'); target=date.fromisoformat(q['target_date'])
    obs={o['id']:o for o in doc['observations']}
    years=list(range(q.get('historical_baseline_start_year',1991), q.get('historical_baseline_end_year',2020)+1))
    check(label,'same_pinned_runtime',approval['runtime_contract_sha256']==runtime)
    check(label,'technical_not_scientific_approval',approval['technical_accepted'] and not approval['scientific_approved'] and not approval['production_approved'])
    check(label,'recorded_selected_years',effective['historical_average']['years']==years and effective['historical_average']['year_count']==len(years))
    check(label,'recorded_default_or_explicit_selection',effective['historical_average']['default_used']==(label=='default'))
    check(label,'expected_row_counts',len(obs)==1864 and len(doc['results'])==4 and len(doc['percentile_results'])==4)
    for o in obs.values():
        midnight=datetime.combine(date.fromisoformat(o['date']),datetime.min.time(),tzinfo=timezone.utc)
        start=datetime.fromisoformat(o['valid_time_start'].replace('Z','+00:00'))
        end=datetime.fromisoformat(o['valid_time_end'].replace('Z','+00:00'))
        check(label,'native_kelvin_and_daily_interval',o['unit']=='K' and math.isfinite(o['value']) and start==midnight+timedelta(seconds=profile['label_to_interval_start_seconds']) and end-start==timedelta(days=1),o['id'])
    for result in doc['results']:
        definition=next(d for d in doc['definitions'] if d['id']==result['definition'])
        members=[obs[m['observation']] for m in doc['reference_members'] if m['result']==result['id']]
        reference_years=years if definition['reference_kind']=='historical_average' else [q['reference_year']]
        expected={str(date(y,target.month,target.day)) for y in reference_years}
        check(label,'exact_reference_membership',len(members)==len(expected) and {o['date'] for o in members}==expected and all(o['site_id']==result['site_id'] for o in members),result['id'])
        mean=sum(o['value'] for o in members)/len(members)
        difference=obs[result['target_observation']]['value']-mean
        check(label,'independent_mean_and_difference',abs(mean-result['reference_temperature'])<1e-8 and abs(difference-result['value'])<1e-8 and result['reference_count']==len(members),result['id'])
        if definition['reference_kind']=='historical_average':
            result_rows.append(dict(case=label,site_id=result['site_id'],baseline_start_year=years[0],baseline_end_year=years[-1],reference_count=len(members),target_celsius=obs[result['target_observation']]['value']-273.15,reference_celsius=mean-273.15,difference_celsius=difference))
    expected_dates=set()
    for y in range(1991,2021):
        anchor=date(y,target.month,target.day)
        expected_dates.update(str(anchor+timedelta(days=d)) for d in range(-15,16))
    for result in doc['percentile_results']:
        members=[obs[m['observation']] for m in doc['percentile_reference_members'] if m['reference_set']==result['reference_set']]
        check(label,'exact_percentile_dates',len(members)==930 and {o['date'] for o in members}==expected_dates,result['id'])
        threshold=quantile([o['value'] for o in members],result['probability'])
        check(label,'independent_type7_and_flag',abs(threshold-result['threshold_temperature'])<1e-8 and result['meets_or_exceeds']==(obs[result['target_observation']]['value']>=threshold),result['id'])
    datasets[label]=(q,doc,obs)

q0,d0,o0=datasets['default']; q1,d1,o1=datasets['custom']
check('paired','same_target_profile_reference_year',all(q0[k]==q1[k] for k in ['target_date','profile','reference_year','metrics']))
check('paired','same_sites',sha(a.default/'inputs/sites.csv')==sha(a.custom/'inputs/sites.csv'))
source_kinds={'cached_annual_source','retained_reference_subset','external_reference_source'}
sources=lambda d:sorted((x['evidence_kind'],x['sha256'],x['size_bytes']) for x in d['assets'] if x['evidence_kind'] in source_kinds)
check('paired','same_raw_reference_source_identities',sources(d0)==sources(d1))
for name in ['ordinary-2025.csv','ordinary-2021.csv']:
    check('paired','identical_ordinary_calculation',sha(a.default/'science'/name)==sha(a.custom/'science'/name),name)
def percentile_map(d,o):
    return {(o[x['target_observation']]['site_id'],x['probability']):(x['threshold_temperature'],x['meets_or_exceeds']) for x in d['percentile_results']}
check('paired','unchanged_percentile_outputs',percentile_map(d0,o0)==percentile_map(d1,o1))
def selected_map(d):
    definitions={x['id']:x for x in d['definitions']}
    return {x['site_id']:(x['reference_temperature'],x['value'],x['reference_count']) for x in d['results'] if definitions[x['definition']]['reference_kind']=='selected_prior_year'}
check('paired','unchanged_selected_year_outputs',selected_map(d0)==selected_map(d1))
check('paired','fresh_execution_identity',a.default.name!=a.custom.name and {e['id'] for e in d0['events']}.isdisjoint({e['id'] for e in d1['events']}))
for name, records in [('independent-audit.csv',checks),('baseline-comparison.csv',result_rows)]:
    with (a.output/name).open('w',newline='') as f:
        w=csv.DictWriter(f,fieldnames=records[0],lineterminator='\n'); w.writeheader(); w.writerows(records)
assert all(c['passed'] for c in checks), [c for c in checks if not c['passed']]
(a.output/'audit-status.json').write_text(json.dumps(dict(passed=True,checks=len(checks),runtime_contract_sha256=runtime,default_run=a.default.name,custom_run=a.custom.name,identical_cached_sources=len(sources(d0)),scientific_approved=False,production_approved=False),indent=2)+'\n')
print('GRIDMET CUSTOM BASELINE AUDIT PASS:',len(checks),'checks')
