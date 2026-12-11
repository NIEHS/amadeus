"""Developer build: compile shared/dataset YAML, then fingerprint runtime inputs."""
from pathlib import Path
import argparse,sys,json,hashlib
p=argparse.ArgumentParser();p.add_argument('--tool-library',type=Path);a=p.parse_args()
if a.tool_library:sys.path.insert(0,str(a.tool_library.resolve()))
from linkml.generators.jsonschemagen import JsonSchemaGenerator
r=Path(__file__).resolve().parents[1]
model=r/'profiles/amadeus_schema.yaml'
for name,cls in [('request.schema.json','HeatExposureRequest'),('prism-request.schema.json','PrismHeatExposureRequest'),('temperature-publication.schema.json','TemperaturePercentilePublication')]:
 schema=json.loads(JsonSchemaGenerator(str(model),top_class=cls,include_generation_date=False).serialize())
 # Distinct contract identities even though both are generated from one dataset module.
 schema['$id']='https://w3id.org/niehs/amadeus/gridmet/heat-metrics/'+cls
 # Keep only reachable definitions; this removes unrelated imported definitions without changing validation.
 definitions=schema['$defs'];needed=set()
 def visit(x):
  if isinstance(x,dict):
   ref=x.get('$ref','')
   if ref.startswith('#/$defs/'):
    key=ref[len('#/$defs/'):]
    if key not in needed:needed.add(key);visit(definitions[key])
   for key,value in x.items():
    if key!='$defs':visit(value)
  elif isinstance(x,list):
   for value in x:visit(value)
 visit(schema);schema['$defs']={k:definitions[k]for k in sorted(needed)}
 (r/'contracts'/name).write_text(json.dumps(schema,indent=2)+'\n')
files=[p for folder in ['R','contracts','catalog','profiles']for p in(r/folder).rglob('*')if p.is_file()]
sha=lambda p:hashlib.sha256(p.read_bytes()).hexdigest()
manifest=dict(id='temperature-metrics-two-adapter-review-v1',version='0.6.0-prism-full-baseline-review',profile='cache-only native R execution; existing five model modules with heat extensions',files={str(p.relative_to(r)):sha(p)for p in sorted(files)},build_qa_scope='LinkML generation and pinned configurable historical-average reference selection; acceptance evidence separate',historical_parent_required=False,scientific_approved=False,production_approved=False)
(r/'runtime-contract.json').write_text(json.dumps(manifest,indent=2)+'\n');print('Fingerprinted',len(files),'runtime/build-input files')
