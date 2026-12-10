# Shared native R helpers; no package modification, Python process or network fallback.
sha<-function(p)digest::digest(file=p,algo='sha256')
now<-function()format(Sys.time(),'%Y-%m-%dT%H:%M:%OS6Z',tz='UTC')
arr<-function(x)unname(as.list(x))
encode<-function(x)as.character(jsonlite::toJSON(x,auto_unbox=TRUE,null='null',digits=NA))
write_json<-function(x,p)jsonlite::write_json(x,p,auto_unbox=TRUE,pretty=TRUE,null='null',digits=NA)
abort<-function(code,detail='')stop(paste0(code,if(nzchar(detail))paste0(': ',detail)else ''),call.=FALSE)
require_ok<-function(ok,code,detail='')if(!isTRUE(ok))abort(code,detail)
resolve<-function(p,base){if(!grepl('^/',p))p<-file.path(base,p);normalizePath(p,mustWork=TRUE)}
read_native<-function(file,site,dates)adapter$read_native(file,site,dates)
cache_file<-function(index,site,dates,native=FALSE)adapter$cache_file(index,site,dates,native)
make_asset<-function(path,kind,producer=NULL,external=FALSE){
 id<-paste0(prefix,'/asset/',length(doc$assets)+1)
 x<-list(id=id,product=heat_profile$product,materialization_mode='bounded_cache',value_state=if(is.null(producer))'registered_only'else'materialized',local_path=if(external)normalizePath(path)else substring(normalizePath(path),nchar(run)+2),sha256=sha(path),size_bytes=as.numeric(file.info(path)$size),evidence_kind=kind,path_scope=if(external)'external_cached_source'else'publication_relative')
 if(!is.null(producer))x$produced_by_run<-producer
 doc$assets[[length(doc$assets)+1]]<<-x;id
}
record_event<-function(id,role,name,start,finish,inputs,output,args,upstream=character(),rows=1,scope='Observed operation; unsigned local recording',tool_name='R',tool_version=as.character(getRversion())){
 e<-list(id=id,run_role=role,tool_name=tool_name,tool_version=tool_version,function_name=name,run_arguments=encode(args),run_timestamp_utc=start,status='succeeded',implementation_sha256=sha(file.path(root,'R/run_request.R')),capture_scope=scope,started_utc=start,finished_utc=finish,input_asset_ids=arr(inputs),upstream_runs=arr(upstream),output_file_sha256=sha(output),output_row_count=as.integer(rows))
 if(is.null(rows))e$output_row_count<-NULL
 doc$events[[length(doc$events)+1]]<<-e;invisible(id)
}
observation<-function(id,site,day,value,source,event){
 start<-as.POSIXct(paste(day,'00:00:00'),tz='UTC')+heat_profile$label_to_interval_start_seconds
 list(id=id,site_id=site$site_id,lon=site$lon,lat=site$lat,date=as.character(day),valid_time_start=format(start,'%Y-%m-%dT%H:%M:%SZ',tz='UTC'),valid_time_end=format(start+86400,'%Y-%m-%dT%H:%M:%SZ',tz='UTC'),product_variable=heat_profile$product_variable,canonical_variable=heat_profile$canonical_variable,statistic=heat_profile$statistic,unit=heat_profile$input_unit,value=as.numeric(value),extraction_method='point_radius_0',source_asset=source,producer_event=event)
}

# Shared membership selection: adapter naming conventions are not a data contract.
unique_temperature_observations<-function(observations){
 if(!length(observations))return(observations)
 keys<-vapply(observations,function(o)paste(o$site_id,o$date,o$product_variable,o$statistic,o$unit,sep='|'),'')
 for(key in unique(keys)){
  group<-observations[keys==key]
  if(length(group)>1){reference<-group[[1]]
   for(o in group)require_ok(abs(o$value-reference$value)<1e-8&&o$valid_time_start==reference$valid_time_start&&o$valid_time_end==reference$valid_time_end&&abs(o$lon-reference$lon)<1e-8&&abs(o$lat-reference$lat)<1e-8&&o$extraction_method==reference$extraction_method,'AMBIGUOUS_REFERENCE_OBSERVATION')
  }
 }
 observations[!duplicated(keys)]
}
