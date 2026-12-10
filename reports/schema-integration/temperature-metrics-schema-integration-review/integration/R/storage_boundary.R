# Native R/JSON Schema/SQL boundary for the additive temperature publication.
# No Amadeus scientific calls or Python dependency in this boundary entry point.
args<-commandArgs(trailingOnly=TRUE);Sys.setenv(TZ='UTC')
started<-format(Sys.time(),'%Y-%m-%dT%H:%M:%OS6Z',tz='UTC');run<-normalizePath(args[1]);root<-normalizePath(args[2]);doc<-jsonlite::read_json(file.path(run,'schema-instance.json'))
source(file.path(root,'R/reference_policy.R'))
user_request<-jsonlite::read_json(file.path(run,'inputs/request.json'))
profile<-jsonlite::read_json(file.path(run,'inputs/profile.json'));reference_periods<-resolve_reference_periods(user_request,profile)
actual_sites<-as.character(read.csv(file.path(run,'inputs/sites.csv'),stringsAsFactors=FALSE)$site_id)
expected_modes<-intersect(unlist(user_request$metrics),c('selected_prior_year','historical_average'))
observed_modes<-vapply(doc$definitions,function(d)d$reference_kind,'')
if(length(observed_modes)!=length(expected_modes)||!setequal(observed_modes,expected_modes))stop('REQUEST_DEFINITION_COMPLETENESS')
encode<-function(x)as.character(jsonlite::toJSON(x,auto_unbox=TRUE,null='null',digits=NA))
jsonvalidate::json_validate(encode(doc),file.path(root,'contracts/temperature-publication.schema.json'),engine='ajv',error=TRUE,greedy=TRUE)
sha<-function(p)digest::digest(file=p,algo='sha256')
for(a in doc$assets){p<-if(a$path_scope=='publication_relative')file.path(run,a$local_path)else a$local_path
 if(a$path_scope=='publication_relative'&&(grepl('(^/|(^|/)\\.\\.(/|$))',a$local_path)))stop('Unsafe asset path')
 if(!file.exists(p)||sha(p)!=a$sha256||file.info(p)$size!=a$size_bytes)stop('Asset identity mismatch: ',a$id)
}
for(o in doc$observations)for(f in c('valid_time_start','valid_time_end'))if(!grepl('(Z|[+]00:00)$',o[[f]]))stop('canonical_utc_required')
for(e in doc$events)for(f in c('started_utc','finished_utc','run_timestamp_utc'))if(!grepl('(Z|[+]00:00)$',e[[f]]))stop('canonical_utc_required')
fields<-jsonlite::read_json(file.path(root,'contracts/storage-fields.json'));rules<-jsonlite::read_json(file.path(root,'contracts/rules.json'))
q<-function(x)paste0('"',gsub('"','""',x,fixed=TRUE),'"')
# Work only in a new staging database; the original accepted database stays read-only.
dir.create(file.path(run,'database'));dir.create(file.path(run,'parquet'))
dbpath<-file.path(run,'database/temperature.duckdb')
if(!file.copy(file.path(run,'inputs/parent.duckdb'),dbpath,overwrite=FALSE))stop('Cannot create isolated database')
if(!Sys.chmod(dbpath,mode='0600'))stop('Cannot make isolated database writable')
con<-DBI::dbConnect(duckdb::duckdb(),dbdir=dbpath)
# Shared validation policy: explicit pinned profile values, never dataset-name branches.
policy<-data.frame(source_start_year=profile$source_start_year,input_unit=profile$input_unit,native_unit=profile$native_unit,statistic=profile$statistic,product_variable=profile$product_variable,canonical_variable=profile$canonical_variable,interval_seconds=86400,label_offset_seconds=profile$label_to_interval_start_seconds,normalization_scale=profile$normalization_scale,normalization_offset=profile$normalization_offset,baseline_start=profile$baseline_start_year,baseline_end=profile$baseline_end_year,window_days=profile$window_half_width_days,day_start_utc=profile$day_start_utc,quantile_method=profile$quantile_method,comparison_operator=profile$comparison_operator)
expected_percentile<-unlist(lapply(seq.int(profile$baseline_start_year,profile$baseline_end_year),function(y){d<-as.Date(paste0(y,substr(user_request$target_date,5,10)));as.character(seq(d-profile$window_half_width_days,d+profile$window_half_width_days,by='day'))}))
policy$expected_percentile_count<-length(unique(expected_percentile));policy$expected_percentile_years<-profile$baseline_end_year-profile$baseline_start_year+1L;DBI::dbWriteTable(con,'Temperature_validation_policy',policy)
normalization<-list()
for(a in doc$assets)if(a$evidence_kind=='normalization_results')normalization[[length(normalization)+1]]<-read.csv(file.path(run,a$local_path),stringsAsFactors=FALSE)
norm<-if(length(normalization))do.call(rbind,normalization)else data.frame(id=character(),site_id=character(),date=character(),native_value=double(),native_unit=character(),normalized_value=double(),normalized_unit=character(),source_asset=character(),producer_event=character(),control_value=double())
DBI::dbWriteTable(con,'Temperature_normalization_evidence',norm)


ddl<-paste(readLines(file.path(root,'contracts/storage-tables.sql')),collapse='\n');ddl<-gsub('--[^\n]*','',ddl)
for(sql in Filter(nzchar,trimws(strsplit(ddl,';',fixed=TRUE)[[1]])))DBI::dbExecute(con,sql)
for(n in names(fields)){
 info<-fields[[n]];cols<-names(info$fields);records<-doc[[n]]
 frame<-as.data.frame(setNames(lapply(cols,function(f)vapply(records,function(z){x<-z[[f]];if(is.null(x))NA_character_ else if(isTRUE(info$fields[[f]]$list))as.character(jsonlite::toJSON(x,auto_unbox=FALSE,null='null',digits=NA))else as.character(x)},'')),cols),stringsAsFactors=FALSE)
 DBI::dbWriteTable(con,'incoming',frame,overwrite=TRUE)
 casts<-vapply(cols,function(f)paste0('CAST(',q(f),' AS ',info$fields[[f]]$type,')'),'')
 DBI::dbExecute(con,paste0('INSERT INTO ',q(info$table),' SELECT ',paste(casts,collapse=','),' FROM incoming'))
 p<-file.path(run,'parquet',paste0(n,'.parquet'))
 DBI::dbExecute(con,paste0('COPY ',q(info$table),' TO ',DBI::dbQuoteString(con,p),' (FORMAT PARQUET)'))
 for(sql in c(paste0('SELECT * FROM ',q(info$table),' EXCEPT ALL SELECT * FROM read_parquet(',DBI::dbQuoteString(con,p),')'),paste0('SELECT * FROM read_parquet(',DBI::dbQuoteString(con,p),') EXCEPT ALL SELECT * FROM ',q(info$table))))if(nrow(DBI::dbGetQuery(con,sql)))stop('Parquet readback mismatch: ',n)
 DBI::dbExecute(con,paste0('DELETE FROM ',q(info$table)))
 DBI::dbExecute(con,paste0('INSERT INTO ',q(info$table),' SELECT * FROM read_parquet(',DBI::dbQuoteString(con,p),')'))
}
# Generate expected memberships from the actual definition/request, never from results.
expected<-list();upstream<-list()
for(d in doc$definitions){
 if(d$target_date!=user_request$target_date||!identical(unlist(d$requested_sites),actual_sites))stop('ACTUAL_REQUEST_BINDING')
 if(d$reference_kind=='selected_prior_year'){
  if(is.null(d$reference_year)||!is.null(d$baseline_years)||d$reference_aggregation!='none')stop('single_year_definition')
  years<-d$reference_year
  if(!identical(as.integer(years),as.integer(user_request$reference_year)))stop('SELECTED_YEAR_REQUEST_BINDING')
 }else{
  years<-unlist(d$baseline_years)
  if(!identical(as.integer(years),as.integer(unlist(reference_periods$historical_average$years))))stop('HISTORICAL_BASELINE_BINDING')
  if(length(years)<2||anyDuplicated(years)||!is.null(d$reference_year)||d$reference_aggregation!='arithmetic_mean')stop('historical_average_definition')
 }
 reqs<-Filter(function(x)x$definition==d$id,doc$requests)
 if(length(reqs)!=1)stop('request_definition_binding')
 req<-reqs[[1]]
 if(!identical(unlist(req$sites),unlist(d$requested_sites))||req$target_date!=d$target_date||!identical(as.integer(unlist(req$selected_years)),as.integer(years)))stop('request_definition_binding')
 if(anyDuplicated(unlist(d$requested_sites))||substr(d$target_date,6,10)=='02-29')stop('site_or_leap_policy')
 expected[[length(expected)+1]]<-data.frame(definition=d$id,site_id=unlist(d$requested_sites),date=as.Date(d$target_date),role='target')
 for(y in years)expected[[length(expected)+1]]<-data.frame(definition=d$id,site_id=unlist(d$requested_sites),date=as.Date(paste0(y,substr(d$target_date,5,10))),role='reference')
}
ef<-if(length(expected))do.call(rbind,expected)else data.frame(definition=character(),site_id=character(),date=as.Date(character()),role=character());DBI::dbWriteTable(con,'Temperature_expected_references',ef)
for(e in doc$events)if(length(e$upstream_runs))upstream[[length(upstream)+1]]<-data.frame(event=e$id,upstream=unlist(e$upstream_runs))
u<-if(length(upstream))do.call(rbind,upstream)else data.frame(event=character(),upstream=character());DBI::dbWriteTable(con,'Temperature_upstream_links',u)
inputs<-do.call(rbind,lapply(doc$events,function(e){a<-unlist(e$input_asset_ids);if(!length(a))return(NULL);data.frame(event=e$id,asset=a)}))
DBI::dbWriteTable(con,'Temperature_event_inputs',inputs)
run_rules<-function(){for(n in names(rules)){bad<-DBI::dbGetQuery(con,rules[[n]])[[1]][1];if(is.na(bad)||bad!=0)stop('SEMANTIC_RULE_VIOLATION:',n,':',bad)}}
run_rules()
# Mutation tests are a separate developer suite, not runtime work.
tests<-data.frame(test=character(),passed=logical())
DBI::dbExecute(con,'CHECKPOINT');DBI::dbDisconnect(con,shutdown=TRUE)
con<-DBI::dbConnect(duckdb::duckdb(),dbdir=dbpath,read_only=TRUE);
run_rules()
queries<-jsonlite::read_json(file.path(root,'contracts/queries.json'))
for(n in names(queries))write.csv(DBI::dbGetQuery(con,queries[[n]]),file.path(run,paste0(n,'.csv')),row.names=FALSE)
count<-DBI::dbGetQuery(con,'select count(*) n from Temperature_results')$n
links<-DBI::dbGetQuery(con,'select count(*) n from Temperature_reference_members')$n
DBI::dbDisconnect(con,shutdown=TRUE)
jsonlite::write_json(list(technical_checks_passed=TRUE,started_utc=started,finished_utc=format(Sys.time(),'%Y-%m-%dT%H:%M:%OS6Z',tz='UTC'),implementation_sha256=sha(file.path(root,'R/storage_boundary.R')),input_instance_sha256=sha(file.path(run,'schema-instance.json')),scope='Native post-calculation JSON/SQL, Parquet and database operation',json_schema=TRUE,named_sql_rules=length(rules),native_sql_mutations=nrow(tests),full_column_parquet_readback=TRUE,persistent_reopen=TRUE,results=count,reference_members=links,sql_engine='DuckDB',database_sha256=sha(dbpath),scientific_approved=FALSE,production_approved=FALSE,parent_runtime_bundle_complete=doc$catalog_context$runtime_bundle_complete,parent_original_publication_complete=doc$catalog_context$original_publication_complete),file.path(run,'database-receipt.json'),auto_unbox=TRUE,pretty=TRUE)
