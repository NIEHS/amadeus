"""Maintainer build. No source data or approvals are generated here."""
from pathlib import Path
import argparse
import hashlib
import json
import sys

p = argparse.ArgumentParser()
p.add_argument('--tool-library', type=Path)
p.add_argument('--catalog-build', type=Path, required=True,
               help='Fresh output from import_catalogs.py; preserve its receipt with generated profiles')
a = p.parse_args()
if a.tool_library:
    sys.path.insert(0, str(a.tool_library.resolve()))
from linkml.generators.jsonschemagen import JsonSchemaGenerator

root = Path(__file__).resolve().parents[2]
ordinary = root / 'dataset-workflow'
import shutil
receipt = json.loads((a.catalog_build / 'catalog-intake.json').read_text())
for path, expected in receipt['input_configuration'].items():
    if hashlib.sha256(Path(path).read_bytes()).hexdigest() != expected:
        raise ValueError('CATALOG_BUILD_CONFIGURATION_DRIFT:' + path)
from import_catalogs import derive
expected_profiles, _, _, _ = derive(root,
    json.loads(Path(receipt['source_configuration']).read_text()),
    json.loads(Path(receipt['policy_configuration']).read_text()))
if expected_profiles != json.loads((a.catalog_build / 'profiles.json').read_text()):
    raise ValueError('CATALOG_BUILD_MAPPING_DRIFT')
require_hash = hashlib.sha256((a.catalog_build / 'profiles.json').read_bytes()).hexdigest()
if require_hash != receipt['profiles_sha256']:
    raise ValueError('CATALOG_BUILD_PROFILE_DRIFT')
for dataset, source in receipt['sources'].items():
    for field, digest_field in [('catalog_path', 'catalog_sha256'), ('schema_path', 'schema_sha256')]:
        if hashlib.sha256((root / source[field]).read_bytes()).hexdigest() != source[digest_field]:
            raise ValueError('CATALOG_BUILD_SOURCE_DRIFT:' + dataset)
destination = ordinary / 'catalog-build'
destination.mkdir(exist_ok=True)
for name in ['catalog-intake.json', 'field-mapping.csv', 'binding-inventory.csv']:
    shutil.copyfile(a.catalog_build / name, destination / name)
shutil.copyfile(a.catalog_build / 'profiles.json', ordinary / 'profiles.json')
model = ordinary / 'model/amadeus_ordinary.yaml'
for cls, name in [('OrdinaryDatasetRequest', 'request'), ('OrdinaryDatasetPublication', 'publication')]:
    schema = json.loads(JsonSchemaGenerator(str(model), top_class=cls,
                       include_generation_date=False).serialize())
    (ordinary / f'contracts/{name}.schema.json').write_text(json.dumps(schema, indent=2) + '\n')

# Check explicit profile facts against the supplied catalog, rather than trusting filenames.
profiles = json.loads((ordinary / 'profiles.json').read_text())
for key, profile in profiles.items():
    catalog = json.loads((root / profile['catalog']).read_text())
    variable = next(v for v in catalog['product_variables'] if v['id'] == profile['product_variable'])
    assert variable['canonical_variable'] == profile['canonical_variable'], key
    assert variable['native_units_ucum'] == profile['unit'], key
    assert variable['native_name'] == profile['native_name'], key
    assert profile['duration_seconds'] == 86400, key

paths = [f for folder in ['dataset-workflow/R', 'dataset-workflow/contracts', 'dataset-workflow/model', 'dataset-workflow/catalog-build',
                         'dataset-workflow/catalog-build-inputs', 'R', 'contracts', 'catalog', 'profiles', 'catalog-source']
         for f in (root / folder).rglob('*') if f.is_file()]
paths += [ordinary / 'profiles.json', ordinary / 'tools/build.py', ordinary / 'tools/import_catalogs.py', root / 'runtime-contract.json']
manifest = {'version': 'general-point-observation-review-v2',
            'files': {str(f.relative_to(root)): hashlib.sha256(f.read_bytes()).hexdigest()
                      for f in sorted(set(paths))},
            'scientific_approved': False, 'production_approved': False}
(ordinary / 'runtime-contract.json').write_text(json.dumps(manifest, indent=2) + '\n')
print('Generated ordinary request/publication contracts; pinned', len(manifest['files']), 'files')
