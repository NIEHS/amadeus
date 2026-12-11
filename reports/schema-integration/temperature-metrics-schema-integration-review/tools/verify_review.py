"""Verify this selected review packet; never mistake snapshots for complete publications."""
from pathlib import Path
import argparse, csv, hashlib, io, json, subprocess

p=argparse.ArgumentParser()
p.add_argument('--staged',action='store_true',help='Verify Git index bytes after staging this folder')
a=p.parse_args(); root=Path(__file__).resolve().parents[1]
if a.staged:
    gitroot=Path(subprocess.check_output(['git','-C',str(root),'rev-parse','--show-toplevel'],text=True).strip())
    prefix=root.relative_to(gitroot).as_posix()+'/'

def read(relative):
    relative=str(relative)
    assert not Path(relative).is_absolute() and '..' not in Path(relative).parts,relative
    if a.staged:
        return subprocess.check_output(['git','-C',str(root),'show',':'+prefix+relative])
    return (root/relative).read_bytes()

def digest(relative):return hashlib.sha256(read(relative)).hexdigest()
def obj(relative):return json.loads(read(relative))
def rows(relative):return list(csv.DictReader(io.StringIO(read(relative).decode('utf-8'))))
def true(value):return str(value).lower()=='true'

manifest=obj('packet-manifest.json')
for relative,expected in manifest.items():assert digest(relative)==expected,'Changed file: '+relative
if a.staged:
    listed=subprocess.check_output(['git','-C',str(root),'ls-files','--cached','--full-name','-z','--',str(root)])
    actual={name.decode('utf-8')[len(prefix):] for name in listed.split(b'\0') if name}
else:
    actual={f.relative_to(root).as_posix() for f in root.rglob('*') if f.is_file()}
assert actual==set(manifest)|{'packet-manifest.json'},'Missing or unlisted review files'
assert not any(Path(f).suffix.lower() in {'.nc','.nc4','.zip','.tif','.duckdb','.wal'} for f in actual),'Unexpected raw grid/archive/database'
inventory=rows('file-inventory.csv')
assert {r['file'] for r in inventory}==set(manifest)-{'file-inventory.csv'},'Incomplete inventory'
for record in inventory:
    content=read(record['file'])
    assert len(content)==int(record['bytes']) and hashlib.sha256(content).hexdigest()==record['sha256'],'Inventory drift: '+record['file']

contract=obj('integration/runtime-contract.json'); runtime_sha=digest('integration/runtime-contract.json')
assert len(contract['files'])==37
for relative,expected in contract['files'].items():assert digest('integration/'+relative)==expected,'Runtime drift: '+relative
assert sum(f.startswith('integration/profiles/') and f.endswith('.yaml') for f in actual)==6
assert {'integration/R/adapters/gridmet.R','integration/R/adapters/prism.R'}<=actual

snapshots=0
for dataset in ['gridmet','prism']:
    for period in ['1991-2020','2001-2020']:
        base=f'evidence/{dataset}/average-{period}/'
        acceptance=obj(base+'acceptance.snapshot.json'); publication=obj(base+'publication-manifest.json')
        assert acceptance['technical_accepted'] and not acceptance['scientific_approved'] and not acceptance['production_approved']
        assert acceptance['runtime_contract_sha256']==runtime_sha
        assert digest(base+'schema-instance.json')==acceptance['instance_sha256']
        assert digest(base+'publication-manifest.json')==acceptance['manifest_sha256']
        # Check retained original files, without claiming that omitted files exist here.
        for relative,identity in publication['files'].items():
            if base+relative in actual:
                data=read(base+relative)
                assert len(data)==identity['bytes'] and hashlib.sha256(data).hexdigest()==identity['sha256'],base+relative
        assert obj(base+'workflow-receipt.json')['manifest_sha256']==acceptance['manifest_sha256']
        assert obj(base+'database-receipt.json')['technical_checks_passed']
        assert sum(f.startswith(base+'parquet/') and f.endswith('.parquet') for f in actual)==11
        doc=obj(base+'schema-instance.json')
        assert len(doc['observations'])==1864 and len(doc['results'])==4 and len(doc['percentile_results'])==4
        effective=obj(base+'inputs/effective-reference-periods.json')['historical_average']
        start,end=map(int,period.split('-'))
        assert effective['years']==list(range(start,end+1))
        result_rows=rows(base+'results.csv')
        assert all(int(r['reference_count'])==end-start+1 for r in result_rows if r['metric']=='historical_average')
        assert all(int(r['reference_count'])==930 for r in result_rows if r['metric']=='percentile')
        snapshots+=1
        qbase=f'evidence/{dataset}/qualification/baseline-{period}/'
        qualification=obj(qbase+'qualification.json')
        assert qualification['passed'] and qualification['positive_rules']==37 and qualification['negative_rules']==37
        assert qualification['native_context_edge_cases']==8 and qualification['independent_quantiles']==4
        assert all(qualification['publication_guards'].values())
        for filename,count in [('positive-rules.csv',37),('negative-rules.csv',37),('native-context-cases.csv',8)]:
            tests=rows(qbase+filename);assert len(tests)==count and all(true(t['passed']) for t in tests),qbase+filename
for relative in ['evidence/gridmet/audit/independent-audit.csv','evidence/prism/audit/full-baseline-audit.csv']:
    assert all(true(r['passed']) for r in rows(relative)),relative
rejections=rows('evidence/prism/request-rejections/adapter-request-tests.csv')
assert len(rejections)==15 and all(true(r['passed']) for r in rejections)
assert obj('evidence/gridmet/audit/audit-status.json')['runtime_contract_sha256']==runtime_sha
print(f'PASS: {len(manifest)} files; {len(contract["files"])} pinned inputs; {snapshots} accepted-run snapshots; 4 x 37-rule qualifications; 15 CLI rejections.')
print('Selected evidence only; scientific/catalog/production approvals remain pending.')
