"""Developer build: compile request YAML and fingerprint the self-contained runtime."""
from pathlib import Path
import argparse,sys,json,hashlib
p=argparse.ArgumentParser();p.add_argument('--tool-library',type=Path);a=p.parse_args()
if a.tool_library:sys.path.insert(0,str(a.tool_library.resolve()))
from linkml.generators.jsonschemagen import JsonSchemaGenerator
r=Path(__file__).resolve().parents[1]
text=JsonSchemaGenerator(str(r/'profiles/heat_request.yaml'),top_class='HeatExposureRequest',include_generation_date=False).serialize()
(r/'contracts/request.schema.json').write_text(text+'\n')
imports={'temperature_storage':str(r/'profiles/temperature_storage'),'historical_temperature':str(r/'profiles/historical_temperature'),'amadeus_base':str(r/'profiles/amadeus_schema')}
publication=JsonSchemaGenerator(str(r/'profiles/temperature_percentile.yaml'),importmap=imports,top_class='TemperaturePercentilePublication',include_generation_date=False).serialize()
(r/'contracts/temperature-publication.schema.json').write_text(publication+'\n')
def sha(p):return hashlib.sha256(p.read_bytes()).hexdigest()
files=[p for folder in ['R','contracts','catalog','profiles']for p in(r/folder).rglob('*')if p.is_file()]
manifest=dict(id='gridmet-heat-exposure-native-review-v1',version='0.1.0-review',profile='cache-only native R execution',files={str(p.relative_to(r)):sha(p)for p in sorted(files)},build_qa_scope='Pinned generated contracts and new request-schema generation; acceptance evidence is separate',historical_parent_required=False,scientific_approved=False,production_approved=False)
(r/'runtime-contract.json').write_text(json.dumps(manifest,indent=2)+'\n');print('Fingerprinted',len(files),'runtime/build-input files')
