a<-commandArgs(trailingOnly=TRUE);stopifnot(length(a)==2);rows<-list()
for(p in list.files(a[1],pattern='^acquisition.json$',recursive=TRUE,full.names=TRUE)){
 r<-jsonlite::read_json(p);f<-r$netcdf;xml<-sub('[.]nc$','.xml',f);stopifnot(file.exists(xml),digest::digest(file=f,algo='sha256')==r$netcdf_sha256)
 rows[[length(rows)+1]]<-data.frame(path=normalizePath(f),date=r$date,sha256=r$netcdf_sha256,metadata_xml=normalizePath(xml),metadata_sha256=digest::digest(file=xml,algo='sha256'),receipt=normalizePath(p),receipt_sha256=digest::digest(file=p,algo='sha256'))
}
stopifnot(length(rows)>0);write.csv(do.call(rbind,rows),a[2],row.names=FALSE)
