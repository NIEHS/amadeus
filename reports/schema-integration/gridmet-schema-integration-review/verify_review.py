#!/usr/bin/env python3
"""Verify this review package; no science, SQL or network operations."""
from pathlib import Path
import csv,hashlib,json,sys
root=Path(__file__).resolve().parent
sha=lambda p:hashlib.sha256(p.read_bytes()).hexdigest()
j=lambda p:json.loads((root/p).read_text())
rows=lambda p:list(csv.DictReader((root/p).open()))
fail=[]
for item in rows('CHECKSUMS.csv'):
 p=root/item['file']
 if not p.is_file() or sha(p)!=item['sha256']:fail.append('Missing/changed: '+item['file'])
listed={x['file'] for x in rows('CHECKSUMS.csv')}
actual={str(p.relative_to(root))for p in root.rglob('*')if p.is_file() and p.name!='CHECKSUMS.csv' and '__pycache__'not in p.parts}
if listed!=actual:fail.append('Unexpected or unlisted package files')
for item in rows('SOURCE-MAP.csv'):
 if sha(root/item['file'])!=item['source_sha256']:fail.append('Copied snapshot identity changed: '+item['file'])
a=j('evidence/acceptance.json');r=j('evidence/receipt.json');w=j('evidence/workflow-receipt.json');cat=j('reference/producer-gridmet.json');view=j('reference/consumer-gridmet-view.json');inst=j('evidence/schema-instance.json')
if sha(root/'reference/producer-gridmet.json')!=a['upstream_catalog_sha256']:fail.append('Producer identity differs from acceptance')
if sha(root/'reference/consumer-gridmet-view.json')!=a['dataset_catalog_sha256']:fail.append('Consumer view differs from acceptance')
if sha(root/'reference/generated-amadeus.schema.json')!=a['schema_sha256']:fail.append('Generated schema differs from acceptance')
if sha(root/'evidence/schema-instance.json')!=a['instance_sha256'] or r['accepted_instance_sha256']!=a['instance_sha256'] or w['instance_sha256']!=a['instance_sha256']:fail.append('Instance/receipt identity mismatch')
if len(cat['product_variables'])!=48 or len(view['variables'])!=16 or len(inst['ambient_values_at_location'])!=96:fail.append('Coverage counts differ')
if not a['accepted'] or not w['completed'] or a['production_approved'] or r['production_approved'] or w['production_approved']:fail.append('Acceptance/approval status differs')
pv={x['id']:x for x in cat['product_variables']};cv={x['id']:x for x in cat['canonical_variables']}
for x in view['variables']:
 b=pv[x['product_variable_id']]
 if (x['code'],x['label'],x['native_units_ucum'],x['canonical_units_ucum'])!=(b['amadeus_variable_code'],b['label'],b['native_units_ucum'],cv[b['canonical_variable']]['units_ucum']):fail.append('View mismatch: '+x['code'])
for path,field,count in [('evidence/boundary-rejection-tests.csv','passed',71),('evidence/recorded-output-rejection-tests.csv','rejected',16),('evidence/publication-guard-tests.csv','rejected',3)]:
 data=rows(path)
 if len(data)!=count or not all(x[field].lower()=='true'for x in data):fail.append('Recorded test outcome differs: '+path)
print(json.dumps({'package_integrity_and_consistency_passed':not fail,'tracked_review_files':len(listed),'catalog_bindings':len(cat['product_variables']),'consumer_rows':len(view['variables']),'instance_values':len(inst['ambient_values_at_location']),'science_or_SQL_rerun':False,'production_approved':False,'failures':fail},indent=2))
sys.exit(1 if fail else 0)
