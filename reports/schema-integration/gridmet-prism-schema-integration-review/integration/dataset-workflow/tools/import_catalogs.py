"""Read pinned catalogs, validate matching producer contracts, derive execution views.

No provider facts are invented, no network is used, and proposals retain their source status.
"""
from pathlib import Path
import argparse
import csv
import hashlib
import json
import re
import sys


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def require(ok, code):
    if not ok:
        raise ValueError(code)


def derive(root, sources, policy):
    import jsonschema
    profiles, mappings, inventory, receipts = {}, [], [], {}
    for dataset, source in sources.items():
        require(source['source_kind'] in ['pinned_producer_snapshot', 'local_review_proposal'], 'SOURCE_KIND')
        if source['source_kind'] == 'pinned_producer_snapshot':
            require(source.get('repository') and isinstance(source.get('commit'), str) and
                    re.fullmatch('[a-f0-9]{40}', source['commit']),
                    'PRODUCER_IDENTITY_REQUIRED')
            require(source.get('repository_catalog_path'), 'PRODUCER_PATH_REQUIRED')
        path, schema_path = root / source['catalog_path'], root / source['schema_path']
        require(sha(path) == source['catalog_sha256'], f'CATALOG_IDENTITY:{dataset}')
        require(sha(schema_path) == source['schema_sha256'], f'SCHEMA_IDENTITY:{dataset}')
        catalog = json.loads(path.read_text())
        schema = json.loads(schema_path.read_text())
        validator = jsonschema.validators.validator_for(schema)
        validator.check_schema(schema)
        errors = sorted(validator(schema).iter_errors(catalog), key=lambda e: str(list(e.path)))
        require(not errors, f'PRODUCER_CONTRACT:{dataset}:' + '; '.join(
            f'{list(e.path)} {e.message}' for e in errors))
        groups = {}
        for group in ['products', 'product_variables', 'canonical_variables']:
            rows = catalog[group]
            require(all('id' in r for r in rows), f'CATALOG_ID_REQUIRED:{dataset}:{group}')
            require(len({r['id'] for r in rows}) == len(rows), f'DUPLICATE_CATALOG_ID:{dataset}:{group}')
            groups[group] = {r['id']: r for r in rows}
        for variable in catalog['product_variables']:
            require(variable['product'] in groups['products'], f'PRODUCT_REFERENCE:{dataset}')
            require(variable['canonical_variable'] in groups['canonical_variables'], f'CANONICAL_REFERENCE:{dataset}')
        selected = set()
        for key, execution in policy.items():
            if execution['dataset'] != dataset:
                continue
            matches = [v for v in catalog['product_variables']
                       if v.get('amadeus_variable_code') == execution['variable']
                       and v['product'] == execution['product_scope']]
            require(len(matches) == 1, f'VARIABLE_MAPPING_NOT_UNIQUE:{key}')
            variable = matches[0]
            for field in ['native_name', 'native_units_ucum', 'canonical_variable']:
                require(isinstance(variable.get(field), str) and variable[field], f'MISSING_CATALOG_FACT:{key}:{field}')
            require(execution['duration_seconds'] == 86400 and execution['source_unit_labels'], f'EXECUTION_POLICY:{key}')
            # The selector, offsets, unit aliases and support limits are explicit execution policy.
            # Native names, identifiers and units come from the catalog, never a duplicate master.
            profile = {k: v for k, v in execution.items() if k not in ['product_scope', 'policy_authority']}
            profile.update(product_variable=variable['id'], canonical_variable=variable['canonical_variable'],
                           native_name=variable['native_name'], unit=variable['native_units_ucum'],
                           catalog=source['catalog_path'])
            profiles[key] = profile
            selected.add(variable['id'])
            for target, origin in [('product_variable', 'id'), ('canonical_variable', 'canonical_variable'),
                                   ('native_name', 'native_name'), ('unit', 'native_units_ucum')]:
                mappings.append(dict(profile=key, output_field=target, value=profile[target],
                    source=f"{source['catalog_path']}#/product_variables/{variable['id']}/{origin}",
                    source_kind=source['source_kind']))
        for variable in catalog['product_variables']:
            inventory.append(dict(dataset=dataset, product_variable=variable['id'],
                selected_for_ordinary=variable['id'] in selected,
                source_kind=source['source_kind'], qualification='requires independent native acceptance evidence'))
        require(sha(path) == source['catalog_sha256'] and sha(schema_path) == source['schema_sha256'],
                f'INPUT_CHANGED_DURING_BUILD:{dataset}')
        receipts[dataset] = dict(source, structural_validation=True,
            catalog_reference_validation=True, product_variables=len(catalog['product_variables']),
            selected_ordinary_variables=len(selected), producer_approved=False)
    require(len(profiles) == len(policy), 'POLICY_DATASET_NOT_SUPPLIED')
    return profiles, mappings, inventory, receipts


def main():
    p = argparse.ArgumentParser()
    p.add_argument('--root', type=Path, default=Path(__file__).resolve().parents[2])
    p.add_argument('--sources', type=Path, required=True)
    p.add_argument('--policy', type=Path, required=True)
    p.add_argument('--output', type=Path, required=True)
    p.add_argument('--tool-library', type=Path)
    a = p.parse_args()
    if a.tool_library:
        sys.path.insert(0, str(a.tool_library.resolve()))
    require(not a.output.exists(), 'FRESH_BUILD_DIRECTORY_REQUIRED')
    inputs = {str(x.resolve()): sha(x) for x in [a.sources, a.policy]}
    sources, policy = json.loads(a.sources.read_text()), json.loads(a.policy.read_text())
    profiles, mappings, inventory, receipts = derive(a.root.resolve(), sources, policy)
    require(all(sha(Path(f)) == h for f, h in inputs.items()), 'CONFIG_CHANGED_DURING_BUILD')
    a.output.mkdir(parents=True)
    (a.output / 'profiles.json').write_text(json.dumps(profiles, indent=2) + '\n')
    for name, rows in [('field-mapping.csv', mappings), ('binding-inventory.csv', inventory)]:
        with (a.output / name).open('w') as f:
            w = csv.DictWriter(f, fieldnames=rows[0].keys()); w.writeheader(); w.writerows(rows)
    (a.output / 'catalog-intake.json').write_text(json.dumps(dict(
        sources=receipts, input_configuration=inputs,
        source_configuration=str(a.sources.resolve()), policy_configuration=str(a.policy.resolve()),
        profiles_sha256=sha(a.output / 'profiles.json'),
        scope='Deterministic consumer projection; execution/scientific policy remains explicit',
        scientific_approved=False, production_approved=False), indent=2) + '\n')
    print('Catalog import PASS:', len(profiles), 'profiles;',
          ', '.join(f"{d}={r['source_kind']}" for d, r in receipts.items()))


if __name__ == '__main__':
    main()
