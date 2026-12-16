# Resumable native PRISM acquisition: one daily grid per request; provider-friendly pacing.
a<-commandArgs(trailingOnly=TRUE);if(length(a)!=2)stop('Usage: Rscript tools/acquire_prism.R CACHE_DIRECTORY DATES_CSV')
dir.create(a[1],recursive=TRUE,showWarnings=FALSE);base<-normalizePath(a[1]);sha<-function(p)digest::digest(file=p,algo='sha256');now<-function()format(Sys.time(),'%Y-%m-%dT%H:%M:%OS6Z',tz='UTC')
dates<-as.Date(read.csv(a[2],stringsAsFactors=FALSE)$date);stopifnot(length(dates)>0,!anyNA(dates),!anyDuplicated(dates));completed<-0L
for(day in format(dates,'%Y%m%d')){
 dest<-file.path(base,day);receipt<-file.path(dest,'acquisition.json')
 if(file.exists(receipt)){r<-jsonlite::read_json(receipt);stopifnot(file.exists(r$netcdf),sha(r$netcdf)==r$netcdf_sha256);completed<-completed+1L;cat('Verified cache:',day,'(',completed,'/',length(dates),')\n');flush.console();next}
 dir.create(dest,showWarnings=FALSE);started<-now();request_tick<-proc.time()[['elapsed']]
 result<-amadeus::download_prism(time=day,element='tmax',data_type='ts',format='nc',directory_to_save=dest,acknowledgement=TRUE,max_tries=1,rate_limit=2,show_progress=FALSE)
 finished<-now();paths<-list.files(file.path(dest,'data_files'),pattern='[.]nc$',full.names=TRUE,recursive=TRUE);stopifnot(length(paths)==1)
 zips<-list.files(file.path(dest,'zip_files'),pattern='[.]zip$',full.names=TRUE);stopifnot(length(zips)==1)
 r<-list(date=as.character(as.Date(day,'%Y%m%d')),started_utc=started,finished_utc=finished,function_name='download_prism',package_version=as.character(packageVersion('amadeus')),function_sha256=digest::digest(paste(deparse(amadeus::download_prism),collapse='\n'),algo='sha256',serialize=FALSE),arguments=list(time=day,element='tmax',data_type='ts',format='nc',acknowledgement=TRUE,max_tries=1,rate_limit=2),url=paste0('https://services.nacse.org/prism/data/get/us/4km/tmax/',day,'?format=nc'),summary=result,netcdf=normalizePath(paths[1]),netcdf_sha256=sha(paths[1]),netcdf_bytes=unname(file.info(paths[1])$size),archive_sha256=sha(zips[1]),scope='Actual observed Amadeus download-and-extract call; NetCDF is the captured output identity')
 jsonlite::write_json(r,receipt,auto_unbox=TRUE,pretty=TRUE,null='null',digits=NA);completed<-completed+1L;cat('Acquired:',day,'(',completed,'/',length(dates),')\n');flush.console();Sys.sleep(max(0,2-(proc.time()[['elapsed']]-request_tick)))
}
