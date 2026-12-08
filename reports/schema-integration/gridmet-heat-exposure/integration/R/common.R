# Shared native R helpers; no package modification, Python process or network fallback.
sha<-function(p)digest::digest(file=p,algo='sha256')
now<-function()format(Sys.time(),'%Y-%m-%dT%H:%M:%OS6Z',tz='UTC')
arr<-function(x)unname(as.list(x))
encode<-function(x)as.character(jsonlite::toJSON(x,auto_unbox=TRUE,null='null',digits=NA))
write_json<-function(x,p)jsonlite::write_json(x,p,auto_unbox=TRUE,pretty=TRUE,null='null',digits=NA)
abort<-function(code,detail='')stop(paste0(code,if(nzchar(detail))paste0(': ',detail)else ''),call.=FALSE)
require_ok<-function(ok,code,detail='')if(!isTRUE(ok))abort(code,detail)
resolve<-function(p,base){if(!grepl('^/',p))p<-file.path(base,p);normalizePath(p,mustWork=TRUE)}
read_native<-function(file,site,dates){
 n<-ncdf4::nc_open(file);on.exit(ncdf4::nc_close(n));at<-ncdf4::ncatt_get(n,'air_temperature')
 require_ok(at$units=='K'&&!is.null(at$scale_factor)&&!is.null(at$add_offset),'SOURCE_UNIT_OR_PACKING')
 require_ok(identical(sapply(n$var$air_temperature$dim,function(x)x$name),c('lon','lat','day')),'SOURCE_DIMENSIONS')
 ds<-as.Date(n$dim$day$vals,origin=sub('days since ([0-9-]+).*','\\1',n$dim$day$units));j<-match(dates,ds);require_ok(!anyNA(j),'SOURCE_DATE_COVERAGE')
 ix<-which.min(abs(n$dim$lon$vals-site$lon));iy<-which.min(abs(n$dim$lat$vals-site$lat))
 dx<-abs(diff(n$dim$lon$vals)[1]);dy<-abs(diff(n$dim$lat$vals)[1])
 require_ok(abs(n$dim$lon$vals[ix]-site$lon)<=dx/2+1e-7&&abs(n$dim$lat$vals[iy]-site$lat)<=dy/2+1e-7,'SOURCE_SPATIAL_COVERAGE')
 # Read only the needed cell/time slab; ncdf4 applies fill masking and packing once.
 vs<-vapply(j,function(k)as.numeric(ncdf4::ncvar_get(n,'air_temperature',start=c(ix,iy,k),count=c(1,1,1))),0.0)
 require_ok(all(is.finite(vs)),'NONFINITE_SOURCE_VALUES');vs
}
cache_file<-function(index,site,dates,annual=FALSE){
 possible<-index[as.Date(index$first_date)<=min(dates)&as.Date(index$last_date)>=max(dates)&site$lon>=index$xmin-index$dx/2&site$lon<=index$xmax+index$dx/2&site$lat>=index$ymin-index$dy/2&site$lat<=index$ymax+index$dy/2,,drop=FALSE]
 if(annual)possible<-possible[possible$n_days>=365,,drop=FALSE]
 require_ok(nrow(possible)>0,'CACHE_COVERAGE_MISSING',paste(site$site_id,min(dates),max(dates)))
 possible<-possible[order(possible$n_days,possible$path),,drop=FALSE];row<-possible[1,]
 require_ok(sha(row$path)==row$sha256,'SOURCE_HASH_MISMATCH',row$path);row
}
make_asset<-function(path,kind,producer=NULL,external=FALSE){
 id<-paste0(prefix,'/asset/',length(doc$assets)+1)
 x<-list(id=id,product='amadeus:product/gridmet',materialization_mode='bounded_cache',value_state=if(is.null(producer))'registered_only'else'materialized',local_path=if(external)normalizePath(path)else substring(normalizePath(path),nchar(run)+2),sha256=sha(path),size_bytes=as.numeric(file.info(path)$size),evidence_kind=kind,path_scope=if(external)'external_cached_source'else'publication_relative')
 if(!is.null(producer))x$produced_by_run<-producer
 doc$assets[[length(doc$assets)+1]]<<-x;id
}
record_event<-function(id,role,name,start,finish,inputs,output,args,upstream=character(),rows=1,scope='Observed operation; unsigned local recording'){
 e<-list(id=id,run_role=role,tool_name=if(grepl('gridmet',name))'amadeus'else'R/DuckDB',tool_version=if(grepl('gridmet',name))as.character(utils::packageVersion('amadeus'))else as.character(utils::packageVersion('duckdb')),function_name=name,run_arguments=encode(args),run_timestamp_utc=start,status='succeeded',implementation_sha256=sha(file.path(root,'R/run_request.R')),capture_scope=scope,started_utc=start,finished_utc=finish,input_asset_ids=arr(inputs),upstream_runs=arr(upstream),output_file_sha256=sha(output),output_row_count=as.integer(rows))
 doc$events[[length(doc$events)+1]]<<-e;invisible(id)
}
observation<-function(id,site,day,value,source,event){
 start<-as.POSIXct(paste(day,'07:00:00'),tz='UTC')
 list(id=id,site_id=site$site_id,lon=site$lon,lat=site$lat,date=as.character(day),valid_time_start=format(start,'%Y-%m-%dT%H:%M:%SZ',tz='UTC'),valid_time_end=format(start+86400,'%Y-%m-%dT%H:%M:%SZ',tz='UTC'),product_variable=heat_profile$product_variable,canonical_variable=heat_profile$canonical_variable,statistic='daily_maximum',unit='K',value=as.numeric(value),extraction_method='point_radius_0',source_asset=source,producer_event=event)
}
