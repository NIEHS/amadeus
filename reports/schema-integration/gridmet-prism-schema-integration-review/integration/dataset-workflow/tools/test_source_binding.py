"""Real source files, deliberately wrong bindings; mutate only test metadata copies."""
from pathlib import Path
import argparse
import csv
import hashlib
import json
import subprocess
import shutil
import xml.etree.ElementTree as ET

p=argparse.ArgumentParser();p.add_argument('--index',type=Path,required=True);p.add_argument('--output',type=Path,required=True);a=p.parse_args()
if a.output.exists():raise SystemExit('Fresh test output required')
a.output.mkdir(parents=True);out=a.output.resolve();root=Path(__file__).resolve().parents[2]
index=list(csv.DictReader(a.index.open()));target=next(r for r in index if r['dataset']=='prism' and r['variable']=='tmax')
minimum=next(r for r in index if r['dataset']=='prism' and r['variable']=='tmin')
request=json.loads((root/'dataset-workflow/examples/prism.json').read_text());request['variables']=['tmax'];request['sites_csv']='sites.csv'
cases=[('tmin_as_tmax','SOURCE_ELEMENT_BINDING'),('wrong_xml_pair','PRISM_METADATA_PAIR_BINDING'),
 ('wrong_xml_element','SOURCE_ELEMENT_BINDING'),('wrong_xml_unit','PRISM_UNIT_BINDING'),
 ('wrong_receipt_element','ACQUISITION_SOURCE_BINDING'),('changed_receipt_bytes','ACQUISITION_RECEIPT_IDENTITY')]
results=[]
for name,expected in cases:
 d=out/name;d.mkdir();row=dict(target)
 shutil.copyfile(root/'dataset-workflow/examples/sites.csv',d/'sites.csv')
 if name=='tmin_as_tmax':row=dict(minimum);row['variable']='tmax'
 if name=='wrong_xml_pair':row.update(metadata_xml=minimum['metadata_xml'],metadata_sha256=minimum['metadata_sha256'])
 if name in ['wrong_xml_element','wrong_xml_unit']:
  tree=ET.parse(row['metadata_xml'])
  tree.find('.//'+('attrlabl' if name=='wrong_xml_element' else 'attrunit')).text='Daily minimum temperature (netcdf format)' if name=='wrong_xml_element' else 'mm'
  f=d/Path(row['metadata_xml']).name;tree.write(f,encoding='utf-8',xml_declaration=True)
  row.update(metadata_xml=str(f),metadata_sha256=hashlib.sha256(f.read_bytes()).hexdigest())
 if name in ['wrong_receipt_element','changed_receipt_bytes']:
  receipt=json.loads(Path(row['receipt']).read_text());receipt['arguments']['element']='tmin'
  f=d/'acquisition.json';f.write_text(json.dumps(receipt));row['receipt']=str(f)
  if name=='wrong_receipt_element':row['receipt_sha256']=hashlib.sha256(f.read_bytes()).hexdigest()
 with(d/'index.csv').open('w')as f:
  w=csv.DictWriter(f,fieldnames=row.keys());w.writeheader();w.writerow(row)
 (d/'request.json').write_text(json.dumps(request))
 with(d/'console.log').open('w')as log:r=subprocess.run(['Rscript',str(root/'dataset-workflow/R/run.R'),str(d/'request.json'),str(d/'index.csv'),str(d/'run')],stdout=log,stderr=subprocess.STDOUT)
 text=(d/'console.log').read_text();passed=r.returncode!=0 and expected in text and not(d/'run/acceptance.json').exists()
 results.append(dict(case=name,expected=expected,exit_code=r.returncode,passed=passed))
with(out/'source-binding-tests.csv').open('w')as f:
 w=csv.DictWriter(f,fieldnames=results[0].keys());w.writeheader();w.writerows(results)
for row in results:print(row['case'],row['passed'])
if not all(row['passed'] for row in results):raise SystemExit('SOURCE_BINDING_FAILURE')
