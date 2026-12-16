"""Maintainer orchestration only: await native acquisition, then run deterministic R evidence."""
from pathlib import Path
import argparse,csv,json,subprocess,time,os

p=argparse.ArgumentParser();p.add_argument('--wait-for-cache',action='store_true');a=p.parse_args()
root=Path(__file__).resolve().parents[1];reports=root/'reports';reports.mkdir(exist_ok=True)
with(root/'examples/prism-acquisition-dates.csv').open()as f:required=[r['date'].replace('-','')for r in csv.DictReader(f)]
status=reports/'qualification-status.json'
def state(stage,**details):status.write_text(json.dumps(dict(stage=stage,**details),indent=2)+'\n')
deadline=time.monotonic()+3*3600
while True:
    missing=[d for d in required if not(root/'cache/prism'/d/'acquisition.json').exists()]
    state('acquiring_sources' if missing else 'sources_present',required=len(required),available=len(required)-len(missing),missing=len(missing))
    if not missing:break
    if not a.wait_for_cache:raise SystemExit('Incomplete cache; run native acquisition or pass --wait-for-cache')
    if time.monotonic()>deadline:raise SystemExit('Acquisition wait timed out; receipts retained for resume')
    time.sleep(10)

log=(reports/'full-qualification.log').open('w')
resources=[]
def run(*args):
    log.write('\nCOMMAND '+json.dumps(list(map(str,args)))+'\n');log.flush()
    started=time.monotonic();process=subprocess.Popen(list(map(str,args)),cwd=root,stdout=log,stderr=subprocess.STDOUT)
    if hasattr(os,'wait4'):
        _,status_code,usage=os.wait4(process.pid,0);process.returncode=os.waitstatus_to_exitcode(status_code);peak=usage.ru_maxrss
    else:
        process.wait();peak=None
    resources.append(dict(command=list(map(str,args)),elapsed_seconds=time.monotonic()-started,peak_rss_kib=peak,memory_scope='Linux wait4 maximum RSS of the subprocess or largest waited descendant; not summed concurrent memory',exit_code=process.returncode))
    (reports/'command-resources.json').write_text(json.dumps(resources,indent=2)+'\n')
    if process.returncode:raise subprocess.CalledProcessError(process.returncode,args)


try:
    state('indexing_sources',available=len(required))
    index=root/'cache-index.csv';run('Rscript',root/'tools/index_prism_cache.R',root/'cache/prism',index)
    config=root/'prism-config.json';config.write_text(json.dumps({'cache_index':str(index)})+'\n')
    destination=reports/'full-runs';destination.mkdir(exist_ok=True)
    if any(destination.iterdir()):raise RuntimeError('Existing publication directory; select a clean qualification workspace')
    for request in ['prism-full-baseline','prism-selected-baseline']:
        state('running_native_request',request=request)
        before=set(destination.iterdir())
        run('Rscript',root/'R/run_request.R','--request',root/'examples'/f'{request}.json','--config',config,'--output-root',destination)
        created=set(destination.iterdir())-before;assert len(created)==1
        publication=created.pop();state('qualifying_publication',request=request,run=publication.name)
        run('Rscript',root/'tools/qualify.R',publication,reports/f'qualification-{request}')
    state('independent_full_baseline_audit')
    run('python3',root/'tools/audit_full_baseline.py','--runs',destination,'--output',reports/'full-baseline-audit')
    state('request_and_source_rejection_tests')
    run('python3',root/'tools/test_adapter_requests.py','--config',config,'--output',reports/'full-request-tests')
    state('passed',scientific_approved=False,production_approved=False)
except Exception as error:
    state('failed',error=str(error));raise
finally:
    log.close()
