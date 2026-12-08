# Ordinary Amadeus calls and reference decoding; settings are recorded, not patched.
ordinary_values<-function(day,year){
 site0<-sites[1,,drop=FALSE];cache<-cache_file(index,site0,day,annual=TRUE)
 for(i in seq_len(nrow(sites)))cache_file(index,sites[i,,drop=FALSE],day,annual=TRUE)
 source<-make_asset(cache$path,'cached_annual_source',external=TRUE)
 reg<-paste0(prefix,'/register/',year);start<-now();receipt<-file.path(run,'science',paste0('source-',year,'.json'))
 write_json(list(path=cache$path,sha256=cache$sha256,scope='Register existing cache; no historical download is asserted'),receipt)
 record_event(reg,'register','register_cached_source',start,now(),source,receipt,list(source=cache$path),scope='Actual cache registration; original source acquisition history is not invented')
 proc<-paste0(prefix,'/process/',year);start<-now()
 d<-amadeus::process_gridmet(path=dirname(cache$path),variable='tmmx',date=c(as.character(day),as.character(day)))
 finish<-now();summary<-file.path(run,'science',paste0('processed-',year,'.json'))
 write_json(list(nrow=terra::nrow(d),ncol=terra::ncol(d),layers=terra::nlyr(d),dates=as.character(terra::time(d)),scope='Observed raster metadata, not a raster-value content hash'),summary)
 record_event(proc,'process','process_gridmet',start,finish,source,summary,list(path=dirname(cache$path),variable='tmmx',date=arr(rep(as.character(day),2)),function_body_sha256=digest::digest(paste(deparse(amadeus::process_gridmet),collapse='\n'),algo='sha256',serialize=FALSE)),reg,scope='Actual science call bracket; output hash identifies metadata summary only')
 sm<-make_asset(summary,'processed_raster_summary',proc)
 calc<-paste0(prefix,'/calculate/',year);start<-now()
 x<-amadeus::calculate_gridmet(from=d,locs=sites[,c('site_id','lon','lat')],locs_id='site_id')
 finish<-now();cols<-setdiff(names(x),c('site_id','time'));require_ok(length(cols)==1&&nrow(x)==nrow(sites)&&setequal(x$site_id,sites$site_id),'ORDINARY_OUTPUT_SHAPE')
 require_ok(all(is.finite(x[[cols]]))&&all(as.Date(x$time,tz='UTC')==day),'ORDINARY_OUTPUT_INVALID')
 out<-file.path(run,'science',paste0('ordinary-',year,'.csv'));write.csv(x,out,row.names=FALSE)
 record_event(calc,'calculate','calculate_gridmet',start,finish,c(source,sm),out,list(locs_id='site_id',sites=sites,radius=0,fun='mean',function_body_sha256=digest::digest(paste(deparse(amadeus::calculate_gridmet),collapse='\n'),algo='sha256',serialize=FALSE)),proc,nrow(x))
 make_asset(out,'ordinary_calculated_values',calc)
 require_ok(sha(cache$path)==cache$sha256,'SOURCE_CHANGED_DURING_EXECUTION')
 for(i in seq_len(nrow(sites))){s<-sites[i,,drop=FALSE];value<-x[[cols]][match(s$site_id,x$site_id)];control<-read_native(cache$path,s,day)
  require_ok(abs(value-control)<1e-8,'ORDINARY_SOURCE_PARITY',s$site_id)
  o<-observation(paste0(prefix,'/ordinary/',s$site_id,'/',day),s,day,value,source,calc);doc$observations[[length(doc$observations)+1]]<<-o
 }
}
reference_observations<-function(windows){
 # windows is a list of Date vectors, one per reference year.
 plan<-list()
 for(i in seq_len(nrow(sites)))for(ds in windows){
  cache<-cache_file(index,sites[i,,drop=FALSE],ds)
  plan[[length(plan)+1]]<-list(site=i,dates=ds,cache=cache)
 }
 eid<-paste0(prefix,'/decode-reference');start<-now();inputs<-character();refs<-list();lookup<-list()
 for(p in plan){
  key<-p$cache$path
  if(is.null(lookup[[key]])){
   # Bounded subsets are archived; large annual sources stay explicit external inputs.
   if(file.info(key)$size<=1e6){dest<-file.path(run,'sources',paste0(length(lookup)+1,'-',basename(key)));file.copy(key,dest);aid<-make_asset(dest,'retained_reference_subset')}
   else aid<-make_asset(key,'external_reference_source',external=TRUE)
   lookup[[key]]<-aid
  }
  aid<-lookup[[key]];inputs<-unique(c(inputs,aid));site<-sites[p$site,,drop=FALSE];values<-read_native(key,site,p$dates)
  require_ok(sha(key)==p$cache$sha256,'REFERENCE_SOURCE_CHANGED')
  for(j in seq_along(p$dates))refs[[length(refs)+1]]<-observation(paste0(prefix,'/reference/',site$site_id,'/',p$dates[j]),site,p$dates[j],values[j],aid,eid)
 }
 out<-file.path(run,'science/reference-observations.json');write_json(refs,out)
 record_event(eid,'process','decode_reference_sources',start,now(),inputs,out,list(years=arr(years),source_selection='Verified cached grid coverage; no network fallback'),rows=length(refs))
 make_asset(out,'reference_observation_table',eid)
 doc$observations<<-c(doc$observations,refs)
}
