"""Targeted maintainer tests: source identity, contract compatibility and catalog mapping."""
from pathlib import Path
import copy
import csv
import importlib.util
import json
import shutil
import sys
import tempfile
import argparse

parser=argparse.ArgumentParser();parser.add_argument('--tool-library',type=Path);args=parser.parse_args()
if args.tool_library: sys.path.insert(0,str(args.tool_library.resolve()))
spec = importlib.util.spec_from_file_location('catalog_import', Path(__file__).with_name('import_catalogs.py'))
module = importlib.util.module_from_spec(spec); spec.loader.exec_module(module)
root = Path(__file__).resolve().parents[2]
sources = json.loads((root / 'dataset-workflow/catalog-build-inputs/sources.json').read_text())
policy = json.loads((root / 'dataset-workflow/catalog-build-inputs/execution-policy.json').read_text())
results = []
with tempfile.TemporaryDirectory() as directory:
    testroot = Path(directory); shutil.copytree(root / 'catalog', testroot / 'catalog')
    def case(name, change, expected=None, rehash=False):
        shutil.copytree(root / 'catalog', testroot / 'catalog', dirs_exist_ok=True)
        s, p = copy.deepcopy(sources), copy.deepcopy(policy)
        change(s, p, testroot)
        if rehash:
            for value in s.values():
                value['catalog_sha256'] = module.sha(testroot / value['catalog_path'])
        error = None
        try:
            profiles, _, inventory, receipt = module.derive(testroot, s, p)
            assert len(profiles) == 23 and len(inventory) == 87
            assert receipt['prism']['source_kind'] == 'pinned_producer_snapshot'
        except Exception as exc:
            error = str(exc)
        passed = error is None if expected is None else error is not None and expected in error
        results.append(dict(case=name, expected=expected or 'accept', observed=error or 'accept', passed=passed))
    def edit_catalog(path, operation):
        f = path / 'catalog/gridmet.json'; data = json.loads(f.read_text()); operation(data)
        f.write_text(json.dumps(data))
    case('valid_23_mappings_and_producer_identities', lambda s,p,r: None)
    case('changed_catalog_bytes', lambda s,p,r: (r/'catalog/gridmet.json').write_text('{}'), 'CATALOG_IDENTITY')
    case('changed_schema_identity', lambda s,p,r: s['gridmet'].__setitem__('schema_sha256','0'*64), 'SCHEMA_IDENTITY')
    case('producer_commit_required', lambda s,p,r: s['gridmet'].__setitem__('commit',None), 'PRODUCER_IDENTITY_REQUIRED')
    case('producer_path_required', lambda s,p,r: s['gridmet'].__setitem__('repository_catalog_path',None), 'PRODUCER_PATH_REQUIRED')
    case('duplicate_variable_id', lambda s,p,r: edit_catalog(r,lambda d:d['product_variables'].append(d['product_variables'][0])),
         'DUPLICATE_CATALOG_ID', True)
    case('dangling_canonical_reference', lambda s,p,r: edit_catalog(r,lambda d:d['product_variables'][0].__setitem__('canonical_variable','amadeus:var/unknown')),
         'CANONICAL_REFERENCE', True)
    case('unsupported_variable_selection', lambda s,p,r:p['gridmet:pr'].__setitem__('variable','not_catalogued'), 'VARIABLE_MAPPING_NOT_UNIQUE')
    case('wrong_product_scope', lambda s,p,r:p['gridmet:pr'].__setitem__('product_scope','amadeus:product/unknown'), 'VARIABLE_MAPPING_NOT_UNIQUE')
    case('non_daily_policy_rejected', lambda s,p,r:p['gridmet:pr'].__setitem__('duration_seconds',3600), 'EXECUTION_POLICY')
    case('missing_alias_policy_rejected', lambda s,p,r:p['gridmet:pr'].__setitem__('source_unit_labels',[]), 'EXECUTION_POLICY')
    case('missing_producer_dataset', lambda s,p,r:s.pop('prism'), 'POLICY_DATASET_NOT_SUPPLIED')
target = root / 'reports/catalog-import-tests.csv'
with target.open('w') as f:
    w=csv.DictWriter(f,fieldnames=results[0].keys());w.writeheader();w.writerows(results)
for result in results: print(result['case'], result['passed'])
if not all(r['passed'] for r in results): raise SystemExit('CATALOG_TEST_FAILURE')
