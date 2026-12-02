from pathlib import Path
import json,csv,shutil,hashlib,re
b=Path(__file__).resolve().parent;old=Path('/tmp/amadeus-storage-boundary-presentation/demo/contracts/gridmet');up=Path('/tmp/amadeus-gridmet-catalog-review.fKWps0Bo/repository');root=b/'candidate';shutil.copytree(old,root,dirs_exist_ok=True)
for p in root.rglob('*'):
 if p.is_file():p.chmod(0o644)
new=json.loads((up/'build/catalog/global_dataset_catalogs/gridmet.json').read_text());bindings={v['amadeus_variable_code']:v for v in new['product_variables'] if v.get('amadeus_variable_code')};cv={x['id']:x for x in new['canonical_variables']};policy=list(csv.DictReader((old/'inputs/variables.csv').open()));sha=lambda p:hashlib.sha256(p.read_bytes()).hexdigest()
for p in (b/'schema-workspace/build').iterdir():
 if p.is_file():shutil.copy2(p,root/'schema'/p.name)
shutil.copytree(b/'schema-workspace/src/amadeus_schema/schema',root/'schema/source',dirs_exist_ok=True)
shutil.copy2(up/'build/catalog/global_dataset_catalogs/gridmet.json',root/'catalog/upstream-gridmet.json')
view={'revision':'upstream-ced70ce-candidate-shadow-v1','upstream_catalog_sha256':sha(root/'catalog/upstream-gridmet.json'),'metadata_authority':'Pinned upstream catalog only; no factual metadata fallback','variables':[{'code':p['code'],'label':bindings[p['code']].get('label'), 'native_units_ucum':bindings[p['code']]['native_units_ucum'],'canonical_units_ucum':cv[bindings[p['code']]['canonical_variable']]['units_ucum'],'product_variable_id':bindings[p['code']]['id']} for p in policy]};(root/'catalog/gridmet.json').write_text(json.dumps(view,indent=2)+'\n')
# Numeric tolerances and source spelling checks are explicit operational TEST policy,
# not a competing metadata catalog. Native units and labels come only from upstream.
for p in policy:p['native_ucum']=bindings[p['code']]['native_units_ucum'];p['label']=bindings[p['code']].get('label',p['code'])
with (root/'inputs/variables.csv').open('w',newline='') as f:
 w=csv.DictWriter(f,fieldnames=list(policy[0]));w.writeheader();w.writerows(policy)
contract=json.loads((root/'schema/contract.json').read_text())
# Fields reflection from new generated JSON Schema; list fields live in edge tables.
schema=json.loads((root/'schema/amadeus.schema.json').read_text());fields={}
for coll,cls in contract['collections'].items():fields[coll]=[x for x in schema['$defs'][cls].get('properties',{}) if x not in contract['classes'][cls]['multiple']]
(root/'storage-contract/fields.json').write_text(json.dumps(fields,indent=2)+'\n')
rules=json.loads((old/'storage-contract/rules.json').read_text());rules={k:v for k,v in rules.items() if not k.startswith(('unique_','ref_'))}
rules['unique_id']='SELECT count(*)-count(DISTINCT id) FROM v'
rules['finite_native']='SELECT count(*) FROM v WHERE value IS NULL OR native_value IS NULL OR NOT isfinite(value) OR NOT isfinite(native_value)'
rules['expected_keys_values']='''SELECT count(*) FROM (SELECT p.amadeus_variable_code AS variable,l.location_key AS site_id,substr(CAST(v.valid_time_start AS VARCHAR),1,10) AS date,v.valid_time_start,v.valid_time_end,v.value,v.native_value FROM v LEFT JOIN product_variables p ON v.product_variable=p.id LEFT JOIN locations l ON v.location=l.id) a FULL OUTER JOIN expected e USING(variable,site_id,date) WHERE a.value IS NULL OR e.value IS NULL OR abs(a.native_value-e.value)>1e-10 OR abs(a.value-(CASE WHEN e.variable IN ('tmmx','tmmn') THEN e.value-273.15 ELSE e.value END))>1e-10 OR a.valid_time_start IS DISTINCT FROM CAST(e.date||'T07:00:00Z' AS TIMESTAMP) OR a.valid_time_end IS DISTINCT FROM CAST(CAST(e.date AS DATE)+INTERVAL 1 DAY AS TIMESTAMP)+INTERVAL 7 HOUR'''
rules['lineage']='''SELECT count(*) FROM v LEFT JOIN assets a ON v.asset=a.id LEFT JOIN tool_runs r ON v.processing_run=r.id LEFT JOIN product_variables p ON v.product_variable=p.id WHERE a.id IS NULL OR r.id IS NULL OR a.produced_by_run IS DISTINCT FROM v.processing_run OR (p.amadeus_variable_code IN ('tmmx','tmmn') AND r.run_role IS DISTINCT FROM 'harmonize') OR (p.amadeus_variable_code NOT IN ('tmmx','tmmn') AND r.run_role IS DISTINCT FROM 'calculate')'''
rules['harmonize_parent']='''SELECT count(*) FROM tool_runs r WHERE r.run_role='harmonize' AND NOT EXISTS(SELECT 1 FROM tool_runs__upstream_runs e JOIN tool_runs p ON p.id=e.target WHERE e.owner=r.id AND p.run_role='calculate' AND p.status='succeeded')'''
rules['zero_semantics']="SELECT count(*) FROM v WHERE null_semantics IS DISTINCT FROM CASE WHEN value=0 THEN 'true_zero' ELSE 'present' END"
for coll,cls in contract['collections'].items():
 rules['unique_'+coll]=f'SELECT count(*)-count(DISTINCT id) FROM "{coll}"'
 for field,targetcls in contract['classes'][cls]['references'].items():
  targets=[n for n,c in contract['collections'].items() if c==targetcls]
  if not targets:continue
  target=targets[0]
  if field in contract['classes'][cls]['multiple']:sql=f'SELECT count(*) FROM "{coll}__{field}" e LEFT JOIN "{target}" t ON e.target=t.id WHERE t.id IS NULL'
  else:sql=f'SELECT count(*) FROM "{coll}" s LEFT JOIN "{target}" t ON s."{field}"=t.id WHERE s."{field}" IS NOT NULL AND t.id IS NULL'
  rules['ref_'+coll+'_'+field]=sql
(root/'storage-contract/rules.json').write_text(json.dumps(rules,indent=2)+'\n')
# Boundary scalar representation retains structured inline records as JSON in temp
# metadata tables; generated JSON Schema validates them; adapter flattens them.
p=root/'R/storage_boundary.R';t=p.read_text();t=t.replace("if(any(vapply(doc[[n]],function(x)any(names(x)%in%inline),TRUE)))stop('Storage boundary: unsupported inline records')","# Inline records are validated structurally and normalized by the qualified adapter.")
t=t.replace("if(is.null(x)||is.list(x))NA_character_ else as.character(x)","if(is.null(x))NA_character_ else if(is.list(x))as.character(jsonlite::toJSON(x,auto_unbox=TRUE,null='null',digits=NA)) else as.character(x)")
t=t.replace("'provenance/events.json','provenance/seal.json')","'provenance/events.json','provenance/seal.json','catalog-writer-events.json','catalog-mapping-policy.json')")
t=t.replace("'provenance/execution.rds','provenance/events.json','provenance/seal.json','database/duckdb/gridmet.duckdb'","'provenance/execution.rds','provenance/events.json','provenance/seal.json','catalog-writer-events.json','catalog-mapping-policy.json','database/duckdb/gridmet.duckdb'")
p.write_text(t)
# Hook is internal to this isolated candidate exporter, not core Amadeus.
p=root/'R/schema_export.R';t=p.read_text().replace("  # Full record validation occurs once on the serialized JSON below.","  source(file.path(root,'R/catalog_mapping.R'),local=TRUE)\n  doc <- catalog_map_instance(doc,root,run_dir,request,results,metadata)\n  # Full record validation occurs once on the serialized JSON below.")
t=t.replace("scientific_transformations = FALSE,","scientific_transformations = TRUE,\n    candidate_status = 'technical_shadow_catalog_interpretation; scientific approval pending',\n    upstream_catalog_sha256 = sha(file.path(root,'catalog/upstream-gridmet.json')),")
t=t.replace("Nominal UTC00 date labels only; physical interval/timezone unqualified","Technical shadow: catalog fixed-MST07UTC interval interpretation; human temporal approval pending")
p.write_text(t)
# Normalize supported inline records into new generated relational tables.
p=root/'R/parquet_experiment.R';t=p.read_text();start=t.index(' for (collection in names(contract$collections)) {');end=t.index("\n perf$stage('value_table_mapping')",start)
t=t[:start]+''' counters<-new.env(parent=emptyenv())
 add_record<-function(cls,record,forced_id=NULL){
   if(is.null(forced_id)) {
     if(!is.null(record$id))key<-record$id else {
       count<-if(exists(cls,envir=counters))get(cls,envir=counters)else 0L
       key<-count+1L;assign(cls,key,envir=counters)
     }
   }else key<-forced_id
   scalar<-list(id=key)
   info<-contract$classes[[cls]]
   for(field in names(record)){
     value<-record[[field]];if(is.null(value))next
     if(field%in%names(info$inline)){
       if(field%in%unlist(info$multiple))stop('Unqualified multivalued inline field')
       child<-add_record(info$inline[[field]],value)
       scalar[[paste0(field,'_id')]]<-child
     }else if(field%in%unlist(info$multiple)){
       junction<-paste(cls,field,sep='_')
       if(!junction%in%tables)stop('Missing generated junction: ',junction)
       columns<-cols$column_name[cols$table_name==junction];parent<-paste0(cls,'_id');child<-setdiff(columns,parent)
       if(length(child)!=1L)stop('Ambiguous junction: ',junction)
       for(v in value)rows[[junction]]<<-c(rows[[junction]],list(setNames(list(key,v),c(parent,child))))
     }else{
       if(!field%in%cols$column_name[cols$table_name==cls])stop('Unknown generated scalar column: ',cls,'.',field)
       scalar[[field]]<-value
     }
   }
   rows[[cls]]<<-c(rows[[cls]],list(scalar));key
 }
 for(collection in names(contract$collections))for(record in doc[[collection]])add_record(contract$collections[[collection]],record)
''' +t[end:];p.write_text(t)
# Target columns are unchanged; mapping identity now binds the regenerated artifacts.
p=root/'parquet/value-storage-contract.json';m=json.loads(p.read_text());m['mapping_revision']='upstream-new-model-native-canonical-shadow-v1';m['schema_sha256']=sha(root/'schema/amadeus.schema.json');m['SQL_sha256']=sha(root/'schema/amadeus_duckdb.sql');p.write_text(json.dumps(m,indent=2)+'\n')
# Schema artifact provenance updated only within the new candidate.
p=root/'schema/PROVENANCE.json';prov={'schema_source_repository':'https://github.com/NIEHS/amadeus_schema','source_checkout_commit':'ced70ce0559194708ad8d81dcdb61ef0c6f57205','schema_version':'0.1.0','fresh_generation':True,'files':{str(f.relative_to(root/'schema')):sha(f) for f in (root/'schema').rglob('*') if f.is_file() and f.name!='PROVENANCE.json'}};p.write_text(json.dumps(prov,indent=2)+'\n')
print(root,'prepared; rules',len(rules))
