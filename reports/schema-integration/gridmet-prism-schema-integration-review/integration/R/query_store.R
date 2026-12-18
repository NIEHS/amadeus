# Verify a saved technical publication before querying; native R only.
args<-commandArgs(trailingOnly=TRUE)
if(length(args)!=2)stop('Usage: Rscript query_store.R RUN_DIRECTORY query-results|query-lineage|query-parent-binding|query-original-comparisons')
run<-normalizePath(args[1]);name<-match.arg(args[2],c('query-results','query-lineage','query-parent-binding','query-original-comparisons'))
sha<-function(p)digest::digest(file=p,algo='sha256')
a<-jsonlite::read_json(file.path(run,'acceptance.json'));mfile<-file.path(run,'publication-manifest.json')
if(!isTRUE(a$technical_accepted)||sha(mfile)!=a$manifest_sha256||sha(file.path(run,'schema-instance.json'))!=a$instance_sha256)stop('Publication identity mismatch')
m<-jsonlite::read_json(mfile)
required<-c('schema-instance.json','database/temperature.duckdb','database-receipt.json','contract/temperature-publication.schema.json','contract/rules.json','post-calculation-validation.json',paste0('parquet/',c('definitions','requests','observations','results','reference_members','events','assets','percentile_definitions','percentile_reference_sets','percentile_reference_members','percentile_results'),'.parquet'))
if(!all(required%in%names(m$files)))stop('Incomplete publication')
for(f in names(m$files)){
 p<-normalizePath(file.path(run,f),mustWork=TRUE)
 if(!startsWith(p,paste0(run,'/'))||file.info(p)$size!=m$files[[f]]$bytes||sha(p)!=m$files[[f]]$sha256)stop('Changed publication file: ',f)
}
if(file.exists(file.path(run,'database/temperature.duckdb.wal')))stop('Uncheckpointed database')
r<-jsonlite::read_json(file.path(run,'database-receipt.json'))
if(!isTRUE(r$technical_checks_passed)||r$database_sha256!=sha(file.path(run,'database/temperature.duckdb')))stop('Database receipt mismatch')
if(file.exists(file.path(run,'workflow-receipt.json'))){w<-jsonlite::read_json(file.path(run,'workflow-receipt.json'));if(!isTRUE(w$completed)||w$manifest_sha256!=a$manifest_sha256)stop('Workflow receipt mismatch')}
con<-DBI::dbConnect(duckdb::duckdb(),dbdir=file.path(run,'database/temperature.duckdb'),read_only=TRUE)
sql<-paste(readLines(file.path(run,'contract',paste0(name,'.sql'))),collapse='\n')
write.csv(DBI::dbGetQuery(con,sql),stdout(),row.names=FALSE);DBI::dbDisconnect(con,shutdown=TRUE)
