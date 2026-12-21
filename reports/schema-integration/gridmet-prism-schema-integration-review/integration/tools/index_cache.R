# One-time cache indexing. No network requests or Amadeus calls.
a<-commandArgs(trailingOnly=TRUE);if(length(a)<2)stop('Usage: Rscript index_cache.R OUTPUT.csv CACHE_ROOT_OR_FILE ...')
needed<-c('ncdf4','digest');for(n in needed)if(!requireNamespace(n,quietly=TRUE))stop('Missing package: ',n)
files<-unique(unlist(lapply(a[-1],function(p){if(!file.exists(p))stop('CACHE_ROOT_NOT_FOUND: ',p);if(dir.exists(p))list.files(p,pattern='[.]nc4?$',full.names=TRUE,recursive=TRUE)else p})))
rows<-list();skipped<-list()
for(p in files){
 value<-tryCatch({n<-ncdf4::nc_open(p);at<-ncdf4::ncatt_get(n,'air_temperature');dims<-sapply(n$var$air_temperature$dim,function(x)x$name)
 if(!identical(dims,c('lon','lat','day'))||at$units!='K'||!grepl('maximum|tmmx',paste(at$long_name,at$description),ignore.case=TRUE))stop('Not a supported gridMET Tmax grid')
 days<-as.Date(n$dim$day$vals,origin=sub('days since ([0-9-]+).*','\\1',n$dim$day$units));stopifnot(all(diff(days)==1))
 row<-data.frame(path=normalizePath(p),variable='tmmx',unit='K',first_date=as.character(min(days)),last_date=as.character(max(days)),n_days=length(days),xmin=min(n$dim$lon$vals),xmax=max(n$dim$lon$vals),ymin=min(n$dim$lat$vals),ymax=max(n$dim$lat$vals),dx=abs(diff(n$dim$lon$vals)[1]),dy=abs(diff(n$dim$lat$vals)[1]),sha256=digest::digest(file=p,algo='sha256'),stringsAsFactors=FALSE)
 ncdf4::nc_close(n);row},error=function(e){try(ncdf4::nc_close(n),silent=TRUE);skipped[[p]]<<-conditionMessage(e);NULL})
 if(!is.null(value))rows[[length(rows)+1]]<-value
}
if(!length(rows))stop('NO_SUPPORTED_CACHE_FILES')
write.csv(do.call(rbind,rows),a[1],row.names=FALSE);cat('Indexed',length(rows),'files; skipped',length(skipped),'\n')
