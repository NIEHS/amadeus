"""Verify selected review files, contract pins and complete saved publications.

Python standard library only. --staged inspects Git index blobs, not working files.
"""
from pathlib import Path, PurePosixPath
import argparse
import csv
import hashlib
import io
import json
import subprocess
import zipfile

parser = argparse.ArgumentParser()
parser.add_argument('--staged', action='store_true')
args = parser.parse_args()
root = Path(__file__).resolve().parents[1]
if args.staged:
    gitroot = Path(subprocess.check_output(['git', '-C', str(root), 'rev-parse', '--show-toplevel'], text=True).strip())
    prefix = root.relative_to(gitroot).as_posix() + '/'

def safe(name):
    p = PurePosixPath(name)
    assert name and not p.is_absolute() and '..' not in p.parts and '\\' not in name, name
    return name

def read(name):
    safe(name)
    if args.staged:
        return subprocess.check_output(['git', '-C', str(root), 'show', ':' + prefix + name])
    p = root / name
    assert not p.is_symlink(), name
    return p.read_bytes()

def obj(name): return json.loads(read(name))
def sha(data): return hashlib.sha256(data).hexdigest()
def rows(name): return list(csv.DictReader(io.StringIO(read(name).decode('utf-8'))))

manifest = obj('packet-manifest.json')
for name, expected in manifest.items():
    assert sha(read(name)) == expected, 'Changed packet file: ' + name
if args.staged:
    files = subprocess.check_output(['git', '-C', str(root), 'ls-files', '--cached', '--full-name', '-z', '--', str(root)]).split(b'\0')
    actual = {p.decode()[len(prefix):] for p in files if p}
else:
    actual = {p.relative_to(root).as_posix() for p in root.rglob('*') if p.is_file() and
              not set(p.relative_to(root).parts) & {'replays', 'local', '__pycache__'}}
assert actual == set(manifest) | {'packet-manifest.json'}, 'Missing or extra packet files'
inventory = rows('file-inventory.csv')
assert {r['file'] for r in inventory} == set(manifest) - {'file-inventory.csv'}
for row in inventory:
    data = read(row['file'])
    assert len(data) == int(row['bytes']) and sha(data) == row['sha256'], row['file']
assert not any(Path(p).suffix.lower() in {'.nc', '.nc4', '.tif', '.duckdb', '.wal'} for p in actual), 'Unexpected loose raw data or database'
assert max(len(read(p)) for p in actual) < 100 * 1024**2, 'Oversized Git file'

for name, count in [('integration/dataset-workflow/runtime-contract.json', 70), ('integration/runtime-contract.json', 51)]:
    pin = obj(name)
    assert len(pin['files']) == count
    for relative, expected in pin['files'].items():
        assert sha(read('integration/' + safe(relative))) == expected, 'Contract drift: ' + relative

record = obj('BUILD-RECORD.json')
assert not any(name.startswith(('integration/ordinary/', 'integration/producer/')) for name in actual), 'Obsolete implementation directories'
assert record['ordinary_runtime_contract_sha256'] == sha(read('integration/dataset-workflow/runtime-contract.json'))
assert record['heat_runtime_contract_sha256'] == sha(read('integration/runtime-contract.json'))
source_bundle = obj('integration/catalog-source/source-manifest.json')
for name, identity in source_bundle['files'].items():
    assert sha(read('integration/' + safe(name))) == identity['sha256'], name
assert record['producer_commit'] == '4885102cb86a56990a6b1f42446513dfc0d6f202'
assert record['target_amadeus_commit'] == '4c13ed34f6fd6dd72ecaac2c1efa2a4bc05581a0'
assert record['qualification']['passed'] and record['independent_user_testing_completed'] is False
assert record['scientific_approved'] is False and record['production_approved'] is False
assert obj('evidence/branch-qualification/environment.json')['packages']['amadeus']['version'] == '2.1.2'
for file, count in [('ordinary-boundary/boundary-tests.csv', 28), ('source-binding/source-binding-tests.csv', 6),
                    ('catalog-import-tests.csv', 12)]:
    tests = rows('evidence/branch-qualification/' + file)
    assert len(tests) == count and all(r['passed'].lower() == 'true' for r in tests), file
assert all(r['passed'].lower() == 'true' for r in rows('evidence/branch-qualification/value-regression.csv'))
user_testing = obj('evidence/user-testing-qualification/qualification.json')
assert user_testing['passed'] and user_testing['independent_user_testing_completed'] is False
assert user_testing['testing_helper_sha256'] == sha(read('tools/user_test.R'))
assert user_testing['runtime_contract_sha256'] == record['ordinary_runtime_contract_sha256']
user_cases = rows('evidence/user-testing-qualification/case-results.csv')
assert len(user_cases) == user_testing['cases'] and all(r['passed'].lower() == 'true' for r in user_cases)
layout = obj('evidence/layout-qualification/qualification.json')
assert layout['passed'] and layout['saved_replay_passed'] and layout['result_comparisons_passed']
assert layout['runtime_contracts']['dataset_workflow'] == record['ordinary_runtime_contract_sha256']
assert layout['runtime_contracts']['heat'] == record['heat_runtime_contract_sha256']
assert all(r['passed'].lower() == 'true' for r in rows('evidence/layout-qualification/result-equivalence.csv'))
for name, count in [('catalog-import-tests.csv', 12), ('boundary-tests.csv', 28), ('source-binding-tests.csv', 6)]:
    cases = rows('evidence/layout-qualification/' + name)
    assert len(cases) == count and all(r['passed'].lower() == 'true' for r in cases), name
for dataset in ['gridmet', 'prism']:
    base = 'evidence/layout-qualification/' + dataset + '/'
    workflow = obj(base + 'workflow-receipt.json')
    assert workflow['completed'] and workflow['technical_accepted']
    for kind, child in workflow['children'].items():
        assert sha(read(base + kind + '/acceptance.json')) == child['acceptance_sha256']
    assert obj(base + 'qualification/qualification.json')['passed']

archive_index = obj('evidence/saved-publications.json')
assert set(archive_index) == {'gridmet', 'prism'}
for dataset, entry in archive_index.items():
    blob = read(entry['archive'])
    assert sha(blob) == entry['sha256'] and len(blob) == entry['bytes']
    with zipfile.ZipFile(io.BytesIO(blob)) as z:
        names = z.namelist()
        assert len(names) == len(set(names)) == entry['files'] and z.testzip() is None
        for name in names: safe(name)
        workflow = json.loads(z.read('workflow-receipt.json'))
        assert workflow['completed'] and workflow['technical_accepted']
        for kind, child in workflow['children'].items():
            base = safe(child['path']) + '/'
            assert sha(z.read(base + 'acceptance.json')) == child['acceptance_sha256']
            acceptance = json.loads(z.read(base + 'acceptance.json'))
            assert acceptance['technical_accepted'] and not acceptance['scientific_approved'] and not acceptance['production_approved']
            instance = z.read(base + 'schema-instance.json')
            publication = z.read(base + 'publication-manifest.json')
            assert sha(instance) == acceptance['instance_sha256']
            assert sha(publication) == acceptance['manifest_sha256']
            for name, identity in json.loads(publication)['files'].items():
                content = z.read(base + safe(name))
                assert len(content) == identity['bytes'] and sha(content) == identity['sha256'], name
            assert read(f'evidence/{dataset}/snapshot/{kind}/schema-instance.json') == instance
        for file in ['qualification.json', 'positive-rules.csv', 'negative-rules.csv']:
            name = 'evidence/branch-qualification/' + dataset + '/qualification/' + file
            if file.endswith('.json'):
                q = obj(name)
                assert q['passed'] and q['positive_rules'] == q['negative_rules'] == 37
                assert all(q['json_schema'].values()) and all(q['publication_guards'].values())
            else:
                tests = rows(name)
                assert len(tests) == 37 and all(r['passed'].lower() == 'true' for r in tests)
replay = rows('evidence/branch-qualification/saved-replay/replay-summary.csv')
assert len(replay) == 2 and all(r['saved_query_passed'].upper() == 'TRUE' for r in replay)
print('REVIEW PACKET PASS:', len(actual), 'files; 70 ordinary/shared pins + 51 heat pins; two complete saved workflows; staged=' + str(args.staged))
