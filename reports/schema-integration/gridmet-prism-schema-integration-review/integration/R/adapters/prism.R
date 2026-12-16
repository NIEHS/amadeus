# PRISM-specific source identity, native API and point control. No metric SQL here.
prism_cache_file<-function(index,site,dates,native=FALSE){
 if(length(dates)>1){return(do.call(rbind,lapply(as.character(dates),function(d)prism_cache_file(index,site,as.Date(d),native))))}
 require_ok(length(dates)==1,'PRISM_CACHE_REQUIRES_DAILY_FILES')
 rows<-index[index$date==as.character(dates),,drop=FALSE];require_ok(nrow(rows)==1,'CACHE_COVERAGE_MISSING',as.character(dates));row<-rows[1,]
 for(pair in list(c('path','sha256'),c('metadata_xml','metadata_sha256'),c('receipt','receipt_sha256')))require_ok(file.exists(row[[pair[1]]])&&sha(row[[pair[1]]])==row[[pair[2]]],'SOURCE_HASH_MISMATCH',row[[pair[1]]])
 metadata<-xml2::read_xml(row$metadata_xml);require_ok(xml2::xml_text(xml2::xml_find_first(metadata,'.//begdate'))==format(as.Date(dates),'%Y%m%d'),'SOURCE_DATE_COVERAGE')
 require_ok(xml2::xml_text(xml2::xml_find_first(metadata,'.//attrunit'))=='Degrees C','SOURCE_UNIT_OR_PACKING')
 require_ok(grepl('1200 UTC-1200 UTC',xml2::xml_text(metadata),fixed=TRUE),'SOURCE_TEMPORAL_SUPPORT')
 row
}
prism_read_native<-function(file,site,dates){
 n<-ncdf4::nc_open(file);on.exit(ncdf4::nc_close(n));require_ok(identical(sapply(n$var$Band1$dim,function(x)x$name),c('lon','lat')),'SOURCE_DIMENSIONS')
 # Explicit WGS84 input -> NAD83 native grid for the independent point read.
 point<-terra::vect(data.frame(lon=site$lon,lat=site$lat),geom=c('lon','lat'),crs='EPSG:4326');point<-terra::project(point,ncdf4::ncatt_get(n,'crs','crs_wkt')$value);xy<-terra::crds(point)[1,]
 ix<-which.min(abs(n$dim$lon$vals-xy[1]));iy<-which.min(abs(n$dim$lat$vals-xy[2]));dx<-abs(diff(n$dim$lon$vals)[1]);dy<-abs(diff(n$dim$lat$vals)[1])
 require_ok(abs(n$dim$lon$vals[ix]-xy[1])<=dx/2+1e-7&&abs(n$dim$lat$vals[iy]-xy[2])<=dy/2+1e-7,'SOURCE_SPATIAL_COVERAGE')
 value<-as.numeric(ncdf4::ncvar_get(n,'Band1',start=c(ix,iy),count=c(1,1)));require_ok(is.finite(value),'NONFINITE_SOURCE_VALUES');value
}
prism_ordinary_values<-function(day,year){
 # Daily identity is required: a percentile window contains many dates in each year.
 day<-as.Date(day,origin='1970-01-01');year<-format(day,'%Y%m%d')
 row<-prism_cache_file(index,sites[1,,drop=FALSE],day);receipt<-jsonlite::read_json(row$receipt)
 require_ok(receipt$netcdf_sha256==row$sha256&&receipt$date==as.character(day)&&
  is.character(receipt$package_version)&&nzchar(receipt$package_version)&&
  heat_profile$acquisition_replay_policy=='verified_bytes_independent_of_acquisition_package_version','ACQUISITION_IDENTITY_MISMATCH')
 id<-paste0(prefix,'/download/',year);source_asset<-make_asset(row$path,'downloaded_daily_grid',id,external=TRUE)
 record_event(tool_name='amadeus',tool_version=receipt$package_version,id,'download','download_prism',receipt$started_utc,receipt$finished_utc,character(),row$path,list(actual_call=receipt$arguments,original_url=receipt$url,archive_sha256=receipt$archive_sha256,function_body_sha256=receipt$function_sha256),rows=NULL,scope='Actual previously captured acquisition version and receipt; current processing version is recorded separately; not a new download on cache replay')
 inputs<-source_asset
 for(n in c('metadata_xml','receipt')){dest<-file.path(run,'sources',paste0(year,'-',basename(row[[n]])));file.copy(row[[n]],dest);inputs<-c(inputs,make_asset(dest,paste0('prism_',n)))}
 eid<-paste0(prefix,'/process/',year);start<-now();d<-amadeus::process_prism(path=row$path,element='tmax',time=format(day,'%Y%m%d'));finish<-now()
 summary<-file.path(run,'science',paste0('processed-',year,'.json'));write_json(list(nrow=terra::nrow(d),ncol=terra::ncol(d),layers=terra::nlyr(d),crs=terra::crs(d),day=as.character(day),scope='Observed raster metadata only; date bound to provider XML'),summary)
 record_event(tool_name='amadeus',tool_version=as.character(packageVersion('amadeus')),eid,'process','process_prism',start,finish,inputs,summary,list(path=row$path,element='tmax',time=format(day,'%Y%m%d'),function_body_sha256=digest::digest(paste(deparse(amadeus::process_prism),collapse='\n'),algo='sha256',serialize=FALSE)),id)
 processed_asset<-make_asset(summary,'processed_raster_summary',eid)
 calc<-paste0(prefix,'/calculate/',year);start<-now();locs<-sf::st_as_sf(sites,coords=c('lon','lat'),crs=4326)
 values<-amadeus::calculate_prism(from=d,locs=locs,locs_id='site_id');finish<-now();cols<-setdiff(names(values),c('site_id','time','geometry'));require_ok(length(cols)==1&&nrow(values)==nrow(sites)&&setequal(values$site_id,sites$site_id),'ORDINARY_OUTPUT_SHAPE')
 out<-file.path(run,'science',paste0('ordinary-',year,'.csv'));write.csv(values,out,row.names=FALSE)
 record_event(tool_name='amadeus',tool_version=as.character(packageVersion('amadeus')),calc,'calculate','calculate_prism',start,finish,c(inputs,processed_asset),out,list(locs_id='site_id',input_crs='EPSG:4326',sites=sites,radius=0,function_body_sha256=digest::digest(paste(deparse(amadeus::calculate_prism),collapse='\n'),algo='sha256',serialize=FALSE)),eid,nrow(values));native_asset<-make_asset(out,'ordinary_calculated_values',calc)
 native<-data.frame(site_id=sites$site_id,native_value=values[[cols]][match(sites$site_id,values$site_id)],control_value=vapply(seq_len(nrow(sites)),function(i)prism_read_native(row$path,sites[i,,drop=FALSE],day),0.0))
 prism_cache_file(index,sites[1,,drop=FALSE],day)
 normalize_adapter_observations(native,day,source_asset,native_asset,inputs,calc)

}
prism_reference_observations<-function(windows){
 existing<-vapply(doc$observations,`[[`,'','date')
 required<-sort(unique(unlist(lapply(windows,as.character))))
 for(date_text in setdiff(required,existing)){
  day<-as.Date(date_text);prism_ordinary_values(day,format(day,'%Y'))
 }
}
adapter<-list(cache_file=prism_cache_file,read_native=prism_read_native,ordinary_values=prism_ordinary_values,reference_observations=prism_reference_observations)
