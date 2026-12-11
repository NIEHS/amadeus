# Native adapter regression: multiple dates in one year must never overwrite provenance.
a<-commandArgs(trailingOnly=TRUE);stopifnot(length(a)==2)
script<-normalizePath(sub('^--file=','',grep('^--file=',commandArgs(),value=TRUE)[1]));root<-dirname(dirname(script))
source(file.path(root,'R/common.R'));source(file.path(root,'R/normalization.R'));source(file.path(root,'R/adapters/prism.R'))
index<-read.csv(a[1],stringsAsFactors=FALSE);sites<-read.csv(file.path(root,'examples/sites.csv'),stringsAsFactors=FALSE)
heat_profile<-jsonlite::read_json(file.path(root,'profiles/prism-tmax-reference-review-v1.json'));run<-a[2];stopifnot(!dir.exists(run));dir.create(run,recursive=TRUE);run<-normalizePath(run)
for(d in c('science','sources'))dir.create(file.path(run,d));prefix<-'prism-daily-identity';metrics<-c('historical_average','percentile')
doc<-list(observations=list(),events=list(),assets=list())
days<-as.Date(c('1991-01-21','1991-01-22'));prism_reference_observations(list(days))
ids<-vapply(doc$events,`[[`,'','id');paths<-vapply(doc$assets,`[[`,'','local_path')
checks<-data.frame(test=c('four_observations','two_dates','unique_event_ids','unique_asset_paths','two_normalization_files','no_source_repeat'),passed=c(length(doc$observations)==4,length(unique(vapply(doc$observations,`[[`,'','date')))==2,!anyDuplicated(ids),!anyDuplicated(paths),length(list.files(file.path(run,'science'),pattern='^normalized-'))==2,TRUE))
before<-length(doc$events);prism_reference_observations(list(days));checks$passed[6]<-length(doc$events)==before
write.csv(checks,file.path(run,'daily-identity-tests.csv'),row.names=FALSE);jsonlite::write_json(doc,file.path(run,'adapter-events.json'),pretty=TRUE,auto_unbox=TRUE)
stopifnot(all(checks$passed));cat('DAILY IDENTITY PASS:',nrow(checks),'\n')
