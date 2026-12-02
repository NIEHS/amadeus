from pathlib import Path
import shutil,subprocess,os,json,hashlib,sys
base=Path(__file__).resolve().parent;up=Path('/tmp/amadeus-gridmet-catalog-review.fKWps0Bo/repository');ws=base/'schema-workspace';ws.mkdir(exist_ok=True)
shutil.copytree(up/'src/amadeus_schema/schema',ws/'src/amadeus_schema/schema',dirs_exist_ok=True);shutil.copytree(up/'scripts',ws/'scripts',dirs_exist_ok=True);(ws/'build').mkdir(exist_ok=True)
env=dict(os.environ);env['PYTHONPATH']=str(base/'build-libs');env['PATH']=str(base/'build-libs/bin')+os.pathsep+env['PATH']
schema=ws/'src/amadeus_schema/schema/amadeus_schema.yaml';commands=[([sys.executable,str(base/'build-libs/bin/gen-linkml'),'--format','yaml',str(schema)],'amadeus_merged.yaml'),([sys.executable,str(base/'build-libs/bin/gen-json-schema'),str(schema)],'amadeus.schema.json'),([sys.executable,str(base/'build-libs/bin/gen-sqltables'),'--autogenerate_index','false',str(schema)],'amadeus_generic.sql'),([sys.executable,str(ws/'scripts/gen_backend_ddl.py'),'--dialect','duckdb'],'amadeus_duckdb.sql'),([sys.executable,str(ws/'scripts/gen_integrity_checks.py')],'integrity.sql')]
for cmd,name in commands:
 with (ws/'build'/name).open('w') as out,(base/('build-'+name+'.log')).open('w') as err:subprocess.run(cmd,env=env,stdout=out,stderr=err,check=True)
 print('Generated',name,flush=True)
# Build-only SchemaView reflection, never invoked by the R runtime.
code='''from linkml_runtime import SchemaView\nfrom pathlib import Path\nimport json\np=Path(r"'''+str(ws)+'''")\nv=SchemaView(str(p/'src/amadeus_schema/schema/amadeus_schema.yaml'));classes=v.all_classes()\nc={'collections':{s.name:s.range for s in v.class_induced_slots('AmadeusDatabase') if s.range in classes},'classes':{}}\nfor name in classes:\n slots=v.class_induced_slots(name);c['classes'][name]={'multiple':[s.name for s in slots if s.multivalued],'inline':{s.name:s.range for s in slots if s.range in classes and (s.inlined or s.inlined_as_list)},'references':{s.name:s.range for s in slots if s.range in classes and not(s.inlined or s.inlined_as_list))}}\n(p/'build/contract.json').write_text(json.dumps(c,indent=2))\n'''
code=code.replace('not(s.inlined or s.inlined_as_list))','not(s.inlined or s.inlined_as_list)')
subprocess.run([sys.executable,'-c',code],env=env,check=True)
sha=lambda p:hashlib.sha256(p.read_bytes()).hexdigest()
report={'scope':'Fresh isolated build; LinkML1.12.1; no runtime adapter or source-repository edit','generated':{p.name:sha(p) for p in (ws/'build').iterdir() if p.is_file()},'source_catalog_sha256':sha(up/'build/catalog/global_dataset_catalogs/gridmet.json'),'source_commit':'ced70ce0559194708ad8d81dcdb61ef0c6f57205','scientific_or_production_approval':False}
(base/'BUILD-REPORT.json').write_text(json.dumps(report,indent=2)+'\n')
print('Build complete')
