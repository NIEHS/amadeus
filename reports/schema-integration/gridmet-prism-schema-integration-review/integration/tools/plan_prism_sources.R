# Derive actual required daily grids from the selected request and pinned policy.
args<-commandArgs(trailingOnly=TRUE);stopifnot(length(args)==2)
script<-normalizePath(sub('^--file=','',grep('^--file=',commandArgs(),value=TRUE)[1]));root<-dirname(dirname(script))
source(file.path(root,'R/reference_policy.R'))
q<-jsonlite::read_json(args[1]);p<-jsonlite::read_json(file.path(root,'profiles/prism-tmax-reference-review-v1.json'))
jsonvalidate::json_validate(args[1],file.path(root,'contracts/prism-request.schema.json'),engine='ajv',error=TRUE)
stopifnot(q$profile==p$id);periods<-resolve_reference_periods(q,p);target<-as.Date(q$target_date)
if(format(target,'%m-%d')=='02-29')stop('UNSUPPORTED_LEAP_DAY')
dates<-as.character(target)
if('selected_prior_year'%in%unlist(q$metrics)){
 if(is.null(q$reference_year)||q$reference_year>=as.integer(format(target,'%Y')))stop('REFERENCE_YEAR_REQUIRED_OR_INVALID')
 dates<-c(dates,paste0(q$reference_year,format(target,'-%m-%d')))
}
for(y in unlist(periods$historical_average$years))dates<-c(dates,paste0(y,format(target,'-%m-%d')))
for(y in unlist(periods$percentile$years)){
 anchor<-as.Date(paste0(y,format(target,'-%m-%d')));window<-seq(anchor-p$window_half_width_days,anchor+p$window_half_width_days,by='day')
 if(any(format(window,'%Y')!=as.character(y)))stop('UNSUPPORTED_YEAR_BOUNDARY_WINDOW')
 if(any(format(window,'%m-%d')=='02-29'))stop('UNSUPPORTED_LEAP_WINDOW')
 dates<-c(dates,as.character(window))
}
write.csv(data.frame(date=unique(dates)),args[2],row.names=FALSE)
cat('Required unique daily grids:',length(unique(dates)),'\n')
