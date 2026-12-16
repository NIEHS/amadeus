# Explicit bounded native acquisition for daily ordinary-output qualification.
a<-commandArgs(trailingOnly=TRUE)
if(length(a)<3)stop('Usage: acquire_prism_daily.R CACHE_ROOT YYYYMMDD ELEMENT ...')
stopifnot(grepl('^[0-9]{8}$',a[2]),all(a[-c(1,2)]%in%c('ppt','tmin','tmax','tmean','tdmean','vpdmin','vpdmax')))
options(timeout=120)
sha<-function(p)digest::digest(file=p,algo='sha256')
now<-function()format(Sys.time(),'%Y-%m-%dT%H:%M:%OS6Z',tz='UTC')
for(element in a[-c(1,2)]){
 directory<-file.path(a[1],element,a[2]);dir.create(directory,recursive=TRUE,showWarnings=FALSE)
 receipt_path<-file.path(directory,'acquisition.json')
 if(file.exists(receipt_path)){
  receipt<-jsonlite::read_json(receipt_path)
  if(file.exists(receipt$netcdf)&&sha(receipt$netcdf)==receipt$netcdf_sha256){cat('VERIFIED CACHE:',element,'\n');next}
  stop('Existing acquisition receipt no longer matches its grid: ',element)
 }
 arguments<-list(time=a[2],element=element,data_type='ts',format='nc',directory_to_save=normalizePath(directory),
  acknowledgement=TRUE,show_progress=FALSE,max_tries=2,rate_limit=2)
 start<-now();do.call(amadeus::download_prism,arguments);finish<-now()
 nc<-list.files(directory,pattern='\\.nc$',recursive=TRUE,full.names=TRUE)
 xml<-list.files(directory,pattern='\\.xml$',recursive=TRUE,full.names=TRUE)
 xml<-xml[!grepl('\\.aux\\.xml$',xml)]
 zip<-list.files(directory,pattern='\\.zip$',recursive=TRUE,full.names=TRUE)
 stopifnot(length(nc)==1,length(xml)==1,length(zip)==1)
 metadata<-xml2::read_xml(xml)
 stopifnot(xml2::xml_text(xml2::xml_find_first(metadata,'.//begdate'))==a[2])
 receipt<-list(date=as.character(as.Date(a[2],format='%Y%m%d')),element=element,started_utc=start,finished_utc=finish,
  package_version=as.character(packageVersion('amadeus')),arguments=arguments,
  function_sha256=digest::digest(paste(deparse(amadeus::download_prism),collapse='\n'),algo='sha256',serialize=FALSE),
  netcdf=normalizePath(nc),netcdf_sha256=sha(nc),metadata_xml=normalizePath(xml),metadata_sha256=sha(xml),
  archive_sha256=sha(zip),url=paste0('https://services.nacse.org/prism/data/get/us/4km/',element,'/',a[2],'?format=nc'),
  scope='Actual native download; original version/release info and provider metadata retained')
 jsonlite::write_json(receipt,receipt_path,auto_unbox=TRUE,pretty=TRUE,digits=NA)
 cat('ACQUIRED:',element,'XML unit:',xml2::xml_text(xml2::xml_find_first(metadata,'.//attrunit')),'\n')
}
