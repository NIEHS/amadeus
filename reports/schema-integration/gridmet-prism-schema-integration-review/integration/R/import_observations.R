# Optional direct derivation from accepted observations; original execution history is retained.
# No native Amadeus process/calculate call is made in this module.
parent_cache <- new.env(parent = emptyenv())
guard_parent <- function(path, kind) {
 path <- normalizePath(path, mustWork=TRUE); key<-paste(kind,path)
 if(exists(key,parent_cache,inherits=FALSE))return(get(key,parent_cache))
 script<-if(kind=='ordinary')file.path(root,'dataset-workflow/R/query.R')else file.path(root,'R/query_store.R')
 query<-if(kind=='ordinary')'values'else'query-original-comparisons'
 log<-tempfile();on.exit(unlink(log),add=TRUE)
 status<-system2(file.path(R.home('bin'),'Rscript'),shQuote(c(script,path,query)),stdout=log,stderr=log)
 require_ok(status==0,'PARENT_PUBLICATION_REJECTED',paste(readLines(log,warn=FALSE),collapse='\n'))
 d<-jsonlite::read_json(file.path(path,'schema-instance.json'))
 parent<-list(path=path,doc=d,acceptance_sha256=sha(file.path(path,'acceptance.json')),kind=kind)
 assign(key,parent,parent_cache);parent
}
parent_owned <- function(parent,relative) {
 require_ok(!grepl('(^/|(^|/)\\.\\.(/|$))',relative),'UNSAFE_PARENT_PATH')
 p<-normalizePath(file.path(parent$path,relative),mustWork=TRUE)
 require_ok(startsWith(p,paste0(parent$path,'/')),'UNSAFE_PARENT_PATH');p
}
copy_parent_file <- function(parent,relative,label) {
 p<-parent_owned(parent,relative);dir.create(file.path(run,'inputs',label),showWarnings=FALSE)
 dest<-file.path(run,'inputs',label,paste0(sha(p),'-',basename(p)))
 if(!file.exists(dest))require_ok(file.copy(p,dest),'PARENT_COPY_FAILED')
 require_ok(sha(dest)==sha(p),'PARENT_COPY_CHANGED');dest
}
parent_receipt_assets <- function(parent,label) {
 vapply(c('acceptance.json','publication-manifest.json','schema-instance.json'),function(f){
  dest<-copy_parent_file(parent,f,label);make_asset(dest,'accepted_parent_evidence')
 },'')
}
append_distinct <- function(field,records) {
 ids<-vapply(doc[[field]],`[[`,'','id')
 for(x in records){require_ok(!x$id%in%ids,'IMPORTED_ID_COLLISION',x$id);doc[[field]][[length(doc[[field]])+1L]]<<-x;ids<-c(ids,x$id)}
}
import_ordinary_target <- function(path) {
 parent<-guard_parent(path,'ordinary');p<-parent$doc
 obs<-Filter(function(o)o$date==as.character(target)&&o$product_variable==heat_profile$product_variable,p$observations)
 require_ok(length(obs)==nrow(sites)&&setequal(vapply(obs,`[[`,'','site_id'),sites$site_id),'PARENT_TARGET_MEMBERSHIP')
 assets<-setNames(p$assets,vapply(p$assets,`[[`,'','id'));events<-setNames(p$events,vapply(p$events,`[[`,'','id'))
 needed_events<-unique(vapply(obs,`[[`,'','producer_event'));todo<-needed_events
 while(length(todo)){id<-todo[1];todo<-todo[-1];require_ok(!is.null(events[[id]]),'PARENT_EVENT_MISSING')
  extra<-setdiff(unlist(events[[id]]$upstream),needed_events);needed_events<-c(needed_events,extra);todo<-c(todo,extra)}
 needed_assets<-unique(c(vapply(obs,`[[`,'','source_asset'),vapply(obs,`[[`,'','calculated_asset'),
  unlist(lapply(events[needed_events],function(e)c(unlist(e$inputs),e$output_asset)))))
 # Independent control records are owned by the guarded publication.
 ordinary_asset<-assets[[obs[[1]]$calculated_asset]]
 control_path<-sub('-ordinary.csv$','-control.csv',ordinary_asset$path)
 controls<-Filter(function(a)a$path==control_path,p$assets);require_ok(length(controls)==1,'PARENT_CONTROL_REQUIRED')
 needed_assets<-unique(c(needed_assets,controls[[1]]$id))
 namespace<-paste0('ordinary:',substr(parent$acceptance_sha256,1,16),':')
 asset_id<-function(x)paste0(namespace,x);event_id<-function(x)paste0(namespace,x)
 imported_assets<-list()
 for(id in needed_assets){a<-assets[[id]];require_ok(!is.null(a),'PARENT_ASSET_MISSING')
  external<-a$scope=='external_source';dest<-if(external)a$path else copy_parent_file(parent,a$path,'ordinary-parent')
  require_ok(file.exists(dest)&&sha(dest)==a$sha256,'PARENT_ASSET_IDENTITY')
  x<-list(id=asset_id(id),product=heat_profile$product,materialization_mode='bounded_cache',
   value_state=if(a$producer_event=='registered_only')'registered_only'else'materialized',
   local_path=if(external)dest else substring(dest,nchar(run)+2),sha256=a$sha256,size_bytes=a$bytes,
   evidence_kind=if(grepl('-ordinary.csv$',a$path))'ordinary_calculated_values'else'accepted_ordinary_asset',
   path_scope=if(external)'external_cached_source'else'publication_relative')
  if(a$producer_event!='registered_only')x$produced_by_run<-event_id(a$producer_event)
  imported_assets[[length(imported_assets)+1L]]<-x
 }
 imported_events<-lapply(events[needed_events],function(e)list(id=event_id(e$id),run_role=e$role,
  tool_name='amadeus',tool_version=e$package_version,function_name=e$function_name,
  run_arguments=encode(list(original_arguments_json=e$arguments_json,function_body_sha256=e$function_sha256,
   accepted_ordinary_publication_sha256=parent$acceptance_sha256)),run_timestamp_utc=e$started_utc,status='succeeded',
  implementation_sha256=e$function_sha256,capture_scope=paste('Imported actual native call; implementation hash identifies native function body.',e$capture_scope),
  started_utc=e$started_utc,finished_utc=e$finished_utc,input_asset_ids=arr(vapply(unlist(e$inputs),asset_id,'')),
  upstream_runs=arr(vapply(unlist(e$upstream),event_id,'')),output_file_sha256=assets[[e$output_asset]]$sha256,
  output_row_count=as.integer(if(grepl('.csv$',assets[[e$output_asset]]$path))
   nrow(read.csv(parent_owned(parent,assets[[e$output_asset]]$path)))else 1L)))
 append_distinct('assets',imported_assets);append_distinct('events',imported_events)
 control<-read.csv(parent_owned(parent,control_path),stringsAsFactors=FALSE)
 native<-data.frame(site_id=sites$site_id,native_value=vapply(sites$site_id,function(s){
  o<-Filter(function(o)o$site_id==s,obs)[[1]];i<-match(s,sites$site_id)
  require_ok(o$unit==heat_profile$native_unit&&o$canonical_variable==heat_profile$canonical_variable&&
   abs(o$lon-sites$lon[i])<1e-9&&abs(o$lat-sites$lat[i])<1e-9,'PARENT_TARGET_MEANING')
  expected<-observation('check',sites[i,,drop=FALSE],target,0,'check','check')
  require_ok(o$valid_time_start==expected$valid_time_start&&o$valid_time_end==expected$valid_time_end,'PARENT_TARGET_INTERVAL');o$value
 },0.0),control_value=control$control_value[match(sites$site_id,control$site_id)])
 require_ok(all(is.finite(native$native_value))&&all(abs(native$native_value-native$control_value)<1e-8),'PARENT_TARGET_CONTROL')
 source_ids<-unique(vapply(obs,`[[`,'','source_asset'));calc_ids<-unique(vapply(obs,`[[`,'','calculated_asset'));producer_ids<-unique(vapply(obs,`[[`,'','producer_event'))
 require_ok(length(source_ids)==1&&length(calc_ids)==1&&length(producer_ids)==1,'PARENT_DAILY_TARGET_GRAIN')
 source<-asset_id(source_ids);calculated<-asset_id(calc_ids);producer<-event_id(producer_ids)
 receipt_ids<-parent_receipt_assets(parent,'ordinary-parent')
 if(heat_profile$native_unit!=heat_profile$input_unit){
  normalize_adapter_observations(native,target,source,calculated,c(source,receipt_ids),producer)
 }else for(i in seq_len(nrow(sites)))doc$observations[[length(doc$observations)+1L]]<<-observation(
  paste0(prefix,'/ordinary/',sites$site_id[i],'/',target),sites[i,,drop=FALSE],target,native$native_value[i],source,producer)
 record_parent_import(parent,'ordinary_target',obs,receipt_ids)
}
record_parent_import <- function(parent,label,observations,inputs) {
 start<-now();out<-file.path(run,'science',paste0('import-',label,'.json'))
 write_json(list(parent_path=parent$path,parent_acceptance_sha256=parent$acceptance_sha256,
  observation_ids=arr(vapply(observations,`[[`,'','id')),scope='Reuse guarded accepted observations; no new native processing/calculation asserted'),out)
 eid<-paste0(prefix,'/import/',label)
 record_event(eid,'register','import_accepted_observations',start,now(),inputs,out,
  list(parent_acceptance_sha256=parent$acceptance_sha256,import_label=label),rows=length(observations),
  scope='Actual import operation; original native event times retained separately')
 make_asset(out,'accepted_observation_import',eid)
}
import_reference_observations <- function(path,dates) {
 parent<-guard_parent(path,'metric');p<-parent$doc;dates<-unique(as.character(dates))
 obs<-Filter(function(o)o$date%in%dates&&o$product_variable==heat_profile$product_variable&&o$site_id%in%sites$site_id,p$observations)
 require_ok(length(obs)==length(dates)*nrow(sites),'PARENT_REFERENCE_COVERAGE')
 for(o in obs){i<-match(o$site_id,sites$site_id);require_ok(o$unit==heat_profile$input_unit&&
  o$canonical_variable==heat_profile$canonical_variable&&o$statistic==heat_profile$statistic&&
  abs(o$lon-sites$lon[i])<1e-9&&abs(o$lat-sites$lat[i])<1e-9,'PARENT_REFERENCE_MEANING')
  expected<-observation('check',sites[i,,drop=FALSE],as.Date(o$date),0,'check','check')
  require_ok(o$valid_time_start==expected$valid_time_start&&o$valid_time_end==expected$valid_time_end,'PARENT_REFERENCE_INTERVAL')}
 events<-setNames(p$events,vapply(p$events,`[[`,'','id'));assets<-setNames(p$assets,vapply(p$assets,`[[`,'','id'))
 event_ids<-unique(vapply(obs,`[[`,'','producer_event'));todo<-event_ids
 while(length(todo)){id<-todo[1];todo<-todo[-1];require_ok(!is.null(events[[id]]),'PARENT_REFERENCE_EVENT')
  extra<-setdiff(unlist(events[[id]]$upstream_runs),event_ids);event_ids<-c(event_ids,extra);todo<-c(todo,extra)}
 asset_ids<-unique(c(vapply(obs,`[[`,'','source_asset'),unlist(lapply(events[event_ids],function(e)unlist(e$input_asset_ids))),
  vapply(Filter(function(a)!is.null(a$produced_by_run)&&a$produced_by_run%in%event_ids,p$assets),`[[`,'','id')))
 imported<-lapply(assets[asset_ids],function(a){require_ok(!is.null(a),'PARENT_REFERENCE_ASSET')
  if(a$path_scope=='publication_relative')a$local_path<-substring(copy_parent_file(parent,a$local_path,'reference-parent'),nchar(run)+2)
  a})
 append_distinct('assets',imported);append_distinct('events',unname(events[event_ids]));append_distinct('observations',obs)
 receipt_ids<-parent_receipt_assets(parent,'reference-parent');record_parent_import(parent,'reference_observations',obs,receipt_ids)
}
