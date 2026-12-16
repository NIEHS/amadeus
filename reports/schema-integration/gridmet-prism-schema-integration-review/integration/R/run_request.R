#!/usr/bin/env Rscript
# Optional, native R request path. Amadeus code and ordinary call arguments are unchanged.
args<-commandArgs(trailingOnly=TRUE);script<-normalizePath(gsub('~+~',' ',sub('^--file=','',grep('^--file=',commandArgs(),value=TRUE)[1]),fixed=TRUE));root<-dirname(dirname(script));run<-NULL
for(n in c('request','heat_profile','metrics','target','sites','index','years','historical_years','percentile_years','reference_periods','adapter','prefix','doc','compute'))assign(n,NULL,envir=.GlobalEnv)
main<-function(){
 for(n in c('amadeus','terra','ncdf4','jsonlite','jsonvalidate','digest','DBI','duckdb'))if(!requireNamespace(n,quietly=TRUE))stop('MISSING_DEPENDENCY: ',n,call.=FALSE)
 source(file.path(root,'R/common.R'),local=globalenv());source(file.path(root,'R/reference_policy.R'),local=globalenv());source(file.path(root,'R/normalization.R'),local=globalenv());Sys.setenv(TZ='UTC')
 require_ok(length(args)==6&&identical(args[c(1,3,5)],c('--request','--config','--output-root')),'USAGE','Rscript R/run_request.R --request request.json --config config.json --output-root directory')
 request_file<-normalizePath(args[2],mustWork=TRUE);config_file<-normalizePath(args[4],mustWork=TRUE)
 request<<-jsonlite::read_json(request_file);config<-jsonlite::read_json(config_file)
 registry<-jsonlite::read_json(file.path(root,'profiles/dataset-registry.json'));require_ok(is.character(request$profile)&&length(request$profile)==1&&request$profile%in%names(registry),'UNSUPPORTED_PROFILE');binding<-registry[[request$profile]]
 tryCatch(jsonvalidate::json_validate(encode(request),file.path(root,binding$request_schema),engine='ajv',error=TRUE),error=function(e)abort('REQUEST_INVALID',conditionMessage(e)))
 manifest<-jsonlite::read_json(file.path(root,'runtime-contract.json'))
 for(f in names(manifest$files))require_ok(file.exists(file.path(root,f))&&sha(file.path(root,f))==manifest$files[[f]],'RUNTIME_CONTRACT_DRIFT',f)
 heat_profile<<-jsonlite::read_json(file.path(root,binding$profile))
 source(file.path(root,binding$adapter),local=globalenv());metrics<<-unlist(request$metrics);require_ok(all(metrics%in%unlist(heat_profile$supported_metrics)),'METRIC_NOT_QUALIFIED_FOR_PROFILE');require_ok(length(metrics)>0&&!anyDuplicated(metrics),'METRIC_SELECTION_INVALID')
 target<<-as.Date(request$target_date);require_ok(!is.na(target)&&as.integer(format(target,'%Y'))>=heat_profile$target_start_year,'TARGET_OUTSIDE_PROFILE')
 require_ok(format(target,'%m-%d')!='02-29','UNSUPPORTED_LEAP_DAY')
 if('selected_prior_year'%in%metrics)require_ok(!is.null(request$reference_year)&&request$reference_year<as.integer(format(target,'%Y')),'REFERENCE_YEAR_REQUIRED_OR_INVALID')
 else require_ok(is.null(request$reference_year),'REFERENCE_YEAR_NOT_USED')
 reference_periods<<-resolve_reference_periods(request,heat_profile)
 historical_years<<-as.integer(unlist(reference_periods$historical_average$years));percentile_years<<-as.integer(unlist(reference_periods$percentile$years))
 sites_path<-resolve(request$sites_csv,dirname(request_file));sites<<-read.csv(sites_path,stringsAsFactors=FALSE)
 require_ok(all(c('site_id','lon','lat')%in%names(sites))&&nrow(sites)>0,'SITES_COLUMNS_REQUIRED')
 require_ok(!anyDuplicated(sites$site_id)&&all(nzchar(sites$site_id))&&all(is.finite(sites$lon))&&all(is.finite(sites$lat))&&all(abs(sites$lon)<=180)&&all(abs(sites$lat)<=90),'SITES_INVALID')
 sites<<-sites[,c('site_id','lon','lat')];sites$site_id<<-as.character(sites$site_id)
 needs_native<-is.null(config$ordinary_publication)||is.null(config$reference_publication)
 idxfile<-NULL;index<<-data.frame(path=character())
 if(needs_native){require_ok(!is.null(config$cache_index),'CACHE_INDEX_REQUIRED');idxfile<-resolve(config$cache_index,dirname(config_file));index<<-read.csv(idxfile,stringsAsFactors=FALSE)
  for(i in seq_len(nrow(index)))index$path[i]<<-resolve(index$path[i],dirname(idxfile))
 }
 years<<-sort(unique(c(historical_years,percentile_years)));windows<-list()
 for(y in years){anchor<-as.Date(paste0(y,format(target,'-%m-%d')));ds<-if(y%in%percentile_years)seq(anchor-heat_profile$window_half_width_days,anchor+heat_profile$window_half_width_days,by='day')else anchor
  require_ok(all(format(ds,'%Y')==as.character(y)),'UNSUPPORTED_YEAR_BOUNDARY_WINDOW');require_ok(!any(format(ds,'%m-%d')=='02-29'),'UNSUPPORTED_LEAP_WINDOW');windows[[length(windows)+1]]<-ds}
 # Preflight all required coverage/hashes before ordinary scientific calls.
 for(i in seq_len(nrow(sites))){if(is.null(config$ordinary_publication))cache_file(index,sites[i,,drop=FALSE],target,TRUE)
  if(is.null(config$reference_publication)){
   if('selected_prior_year'%in%metrics)cache_file(index,sites[i,,drop=FALSE],as.Date(paste0(request$reference_year,format(target,'-%m-%d'))),TRUE)
   for(ds in windows)cache_file(index,sites[i,,drop=FALSE],ds)
  }
 }
 out<-args[6];if(!dir.exists(out))dir.create(out,recursive=TRUE);out<-normalizePath(out)
 id<-paste0(format(Sys.time(),'%Y%m%dT%H%M%SZ',tz='UTC'),'-',substr(basename(tempfile()),1,16));run<<-file.path(out,paste0('run-',id));require_ok(!dir.exists(run),'OUTPUT_EXISTS');dir.create(run)
 prefix<<-paste0('heat:',id)
 for(d in c('inputs','science','sources','contract'))dir.create(file.path(run,d))
 file.copy(request_file,file.path(run,'inputs/request.json'));file.copy(sites_path,file.path(run,'inputs/sites.csv'));if(!is.null(idxfile))file.copy(idxfile,file.path(run,'inputs/cache-index.csv'))
 write_json(heat_profile,file.path(run,'inputs/profile.json'));write_json(reference_periods,file.path(run,'inputs/effective-reference-periods.json')); write_json(list(data_mode=if(!is.null(config$ordinary_publication)||!is.null(config$reference_publication))'accepted_observations_with_explicit_source_identity'else'cache_only',cache_index_sha256=if(is.null(idxfile))NULL else sha(idxfile),native_target_extraction=is.null(config$ordinary_publication),native_reference_extraction=is.null(config$reference_publication)),file.path(run,'inputs/configuration.json'))
 doc<<-list(schema_version='0.1.0-storage-prototype',scientific_review_status='pending',catalog_context=NULL,definitions=list(),requests=list(),observations=list(),results=list(),reference_members=list(),events=list(),assets=list(),percentile_definitions=list(),percentile_reference_sets=list(),percentile_reference_members=list(),percentile_results=list(),percentile_parent_manifest_sha256=paste(rep('0',64),collapse=''))
 source(file.path(root,'R/science.R'),local=globalenv());source(file.path(root,'R/metrics.R'),local=globalenv())
 source(file.path(root,'R/import_observations.R'),local=globalenv())
 # Independent new recording; no historical publication or missing events are imported.
 if(!is.null(config$ordinary_publication))import_ordinary_target(resolve(config$ordinary_publication,dirname(config_file)))
 else ordinary_values(target,format(target,'%Y'))
 if(!is.null(config$reference_publication)){
  required_dates<-unique(unlist(lapply(windows,as.character)))
  if('selected_prior_year'%in%metrics)required_dates<-unique(c(required_dates,paste0(request$reference_year,format(target,'-%m-%d'))))
  import_reference_observations(resolve(config$reference_publication,dirname(config_file)),required_dates)
 }else{
  if('selected_prior_year'%in%metrics)ordinary_values(as.Date(paste0(request$reference_year,format(target,'-%m-%d'))),as.character(request$reference_year))
  if(length(windows))reference_observations(windows)
 }
 # Fresh catalog-only context and explicitly scoped relational bridge.
 file.copy(file.path(root,binding$catalog),file.path(run,'inputs/catalog-context.json'));file.copy(file.path(root,'catalog/catalog.schema.json'),file.path(run,'inputs/catalog.schema.json'))
 jsonvalidate::json_validate(file.path(run,'inputs/catalog-context.json'),file.path(run,'inputs/catalog.schema.json'),engine='ajv',error=TRUE)
 catalog<-jsonlite::read_json(file.path(run,'inputs/catalog-context.json'));ctx<-DBI::dbConnect(duckdb::duckdb(),dbdir=file.path(run,'inputs/parent.duckdb'))
 rows<-function(records,fields)as.data.frame(setNames(lapply(fields,function(f)vapply(records,function(x)if(is.null(x[[f]]))NA_character_ else as.character(x[[f]]),'')),fields),stringsAsFactors=FALSE)
 DBI::dbWriteTable(ctx,'ProductVariable',rows(catalog$product_variables,c('id','canonical_variable','native_units_ucum')))
 DBI::dbWriteTable(ctx,'CanonicalVariable',rows(catalog$canonical_variables,c('id','name','units_ucum')))
 DBI::dbWriteTable(ctx,'Product',rows(catalog$products,c('id','name')))
 locs<-data.frame(id=paste0(prefix,'/location/',sites$site_id),location_key=sites$site_id,location_geom_wkt=paste0('POINT (',sites$lon,' ',sites$lat,')'),lon=sites$lon,lat=sites$lat);DBI::dbWriteTable(ctx,'Location',locs)
 ts<-Filter(function(o)o$date==as.character(target),doc$observations)
 DBI::dbExecute(ctx,'CREATE TABLE AmbientValueAtLocation(id VARCHAR,location VARCHAR,product_variable VARCHAR,valid_time_start TIMESTAMP,valid_time_end TIMESTAMP,date_label DATE,native_value DOUBLE,native_unit VARCHAR)')
 for(o in ts){
  native_value<-o$value
  if(heat_profile$native_unit!=heat_profile$input_unit){
   evidence<-Filter(function(a)a$evidence_kind=='normalization_results'&&!is.null(a$produced_by_run)&&a$produced_by_run==o$producer_event,doc$assets)
   require_ok(length(evidence)==1,'NATIVE_CONTEXT_EVIDENCE_MISSING');native<-read.csv(file.path(run,evidence[[1]]$local_path),stringsAsFactors=FALSE);native<-native[native$id==o$id,,drop=FALSE]
   require_ok(nrow(native)==1&&native$native_unit==heat_profile$native_unit,'NATIVE_CONTEXT_EVIDENCE_BINDING');native_value<-native$native_value
  }
  DBI::dbExecute(ctx,'INSERT INTO AmbientValueAtLocation VALUES (?,?,?,?,?,?,?,?)',params=list(o$id,locs$id[match(o$site_id,locs$location_key)],o$product_variable,o$valid_time_start,o$valid_time_end,o$date,native_value,heat_profile$native_unit))
 }
 DBI::dbExecute(ctx,'CHECKPOINT');DBI::dbDisconnect(ctx,shutdown=TRUE)
 cf<-c('catalog-context.json','catalog.schema.json','parent.duckdb','request.json','sites.csv','effective-reference-periods.json')
 context_manifest<-list(profile='fresh-catalog-bridge-v1',scope='Pinned dataset catalog and current target evidence; native execution versus accepted-observation reuse is explicit in events and import receipts',files=setNames(lapply(cf,function(f)list(sha256=sha(file.path(run,'inputs',f)),bytes=as.numeric(file.info(file.path(run,'inputs',f))$size))),cf),historical_parent_required=FALSE,historical_missing_artifacts_recovered=FALSE)
 write_json(context_manifest,file.path(run,'inputs/catalog-context-manifest.json'))
 doc$catalog_context<<-list(instance_file='inputs/catalog-context.json',instance_sha256=sha(file.path(run,'inputs/catalog-context.json')),schema_file='inputs/catalog.schema.json',schema_sha256=sha(file.path(run,'inputs/catalog.schema.json')),database_sha256=sha(file.path(run,'inputs/parent.duckdb')),runtime_bundle_complete=TRUE,original_publication_complete=TRUE)
 doc$percentile_parent_manifest_sha256<<-sha(file.path(run,'inputs/catalog-context-manifest.json'))
 compute<<-DBI::dbConnect(duckdb::duckdb(),dbdir=':memory:');calculate_comparisons();calculate_percentiles();DBI::dbDisconnect(compute,shutdown=TRUE)
 write_json(doc,file.path(run,'schema-instance.json'))
 for(f in list.files(file.path(root,'contracts'),full.names=TRUE))file.copy(f,file.path(run,'contract',basename(f)))
 log<-file.path(run,'storage-boundary.log');status<-system2(file.path(R.home('bin'),'Rscript'),shQuote(c(file.path(root,'R/storage_boundary.R'),run,root)),stdout=log,stderr=log)
 require_ok(status==0,'STORAGE_BOUNDARY_REJECTED',paste('see',log))
 # Native runtime boundary is the enforcement path; qualification tests stay separate.
 write_json(list(structural=TRUE,semantic_sql=TRUE,recording='Observed operations and explicitly imported accepted observations; see events and import receipts',metric_selection=arr(metrics)),file.path(run,'post-calculation-validation.json'))
 # One concise user results table, retaining the fully linked objects in storage.
 comp<-read.csv(file.path(run,'query-original-comparisons.csv'));pct<-read.csv(file.path(run,'query-results.csv'))
 output<-list()
 if(nrow(comp))output[[1]]<-data.frame(metric=comp$reference_kind,site_id=comp$site_id,date=comp$date,target_celsius=comp$target_celsius,reference_celsius=comp$reference_celsius,difference_celsius=comp$difference_celsius,probability=NA_real_,meets_or_exceeds=NA,reference_count=comp$reference_count,reference_start_year=comp$reference_start_year,reference_end_year=comp$reference_end_year)
 if(nrow(pct))output[[length(output)+1]]<-data.frame(metric='percentile',site_id=pct$site_id,date=pct$date,target_celsius=pct$target_celsius,reference_celsius=pct$threshold_celsius,difference_celsius=NA_real_,probability=pct$probability,meets_or_exceeds=pct$meets_or_exceeds,reference_count=pct$reference_observations,reference_start_year=pct$reference_start_year,reference_end_year=pct$reference_end_year)
 write.csv(do.call(rbind,output),file.path(run,'results.csv'),row.names=FALSE)
 write_json(list(new_context_complete=TRUE,current_runtime_missing=0,current_publication_missing=0,historical_parent_required=FALSE,historical_missing_artifacts_recovered=FALSE,scope='Independent dataset-profile publication; configured raw inputs remain explicit'),file.path(run,'fresh-parent-audit.json'))
 write_json(list(R=R.version.string,packages=setNames(lapply(c('amadeus','terra','ncdf4','jsonlite','jsonvalidate','digest','DBI','duckdb'),function(n)as.character(utils::packageVersion(n))),c('amadeus','terra','ncdf4','jsonlite','jsonvalidate','digest','DBI','duckdb')),runtime_contract_sha256=sha(file.path(root,'runtime-contract.json'))),file.path(run,'environment.json'))
 files<-list.files(run,recursive=TRUE,full.names=TRUE);entries<-setNames(lapply(files,function(f)list(sha256=sha(f),bytes=as.numeric(file.info(f)$size))),substring(files,nchar(run)+2))
 write_json(list(revision='temperature-publication-v1',files=entries,scope='Complete owned new cached-source publication; external raw source grids remain explicit; unsigned local chain'),file.path(run,'publication-manifest.json'))
 write_json(list(technical_accepted=TRUE,instance_sha256=sha(file.path(run,'schema-instance.json')),manifest_sha256=sha(file.path(run,'publication-manifest.json')),runtime_contract_sha256=sha(file.path(root,'runtime-contract.json')),release_ready=FALSE,scientific_approved=FALSE,production_approved=FALSE,current_runtime_complete=TRUE,current_publication_complete=TRUE,historical_parent_required=FALSE),file.path(run,'acceptance.json'))
 write_json(list(completed=TRUE,manifest_sha256=sha(file.path(run,'publication-manifest.json')),scientific_approved=FALSE,release_ready=FALSE),file.path(run,'workflow-receipt.json'))
 cat('TECHNICAL PASS\nRun:',run,'\nResults:',file.path(run,'results.csv'),'\nScientific/producer approvals: pending\n')
}
tryCatch(main(),error=function(e){if(!is.null(run)&&dir.exists(run))jsonlite::write_json(list(technical_accepted=FALSE,error=conditionMessage(e)),file.path(run,'failure.json'),auto_unbox=TRUE,pretty=TRUE);message(conditionMessage(e));quit(status=1)})
