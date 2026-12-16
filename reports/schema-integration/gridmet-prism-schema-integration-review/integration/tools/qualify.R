# Developer qualification only. Never run mutations in the ordinary user workflow.
args<-commandArgs(trailingOnly=TRUE)
stopifnot(length(args)==2);run<-normalizePath(args[1]);out<-args[2];dir.create(out,recursive=TRUE,showWarnings=FALSE)
root<-dirname(dirname(normalizePath(gsub('~+~',' ',sub('^--file=','',grep('^--file=',commandArgs(),value=TRUE)[1]),fixed=TRUE))))
stopifnot(file.copy(file.path(run,'database/temperature.duckdb'),file.path(out,'mutations.duckdb'),overwrite=FALSE))
con<-DBI::dbConnect(duckdb::duckdb(),dbdir=file.path(out,'mutations.duckdb'))
rules<-jsonlite::read_json(file.path(run,'contract/rules.json'))
positive<-data.frame(rule=names(rules),violations=vapply(rules,function(sql)DBI::dbGetQuery(con,sql)[[1]][1],0.0));positive$passed<-positive$violations==0
write.csv(positive,file.path(out,'positive-rules.csv'),row.names=FALSE);stopifnot(all(positive$passed))
mutations<-c(
 catalog_binding="UPDATE Temperature_observations SET canonical_variable='absent:variable'",
 observation_values="UPDATE Temperature_observations SET value='NaN'::DOUBLE",
 observation_interval="UPDATE Temperature_observations SET valid_time_end=valid_time_start",
 observation_lineage="UPDATE Temperature_observations SET producer_event='absent:event'",
 mode_definition="UPDATE Temperature_definitions SET reference_aggregation='none' WHERE reference_kind='historical_average'",
 expected_year_range="UPDATE Temperature_expected_references SET date=DATE '2025-02-05' WHERE role='reference'",
 result_completeness="DELETE FROM Temperature_results WHERE id=(SELECT id FROM Temperature_results LIMIT 1)",
 result_binding="UPDATE Temperature_results SET request='absent:request'",
 member_binding="UPDATE Temperature_reference_members SET observation=(SELECT target_observation FROM Temperature_results LIMIT 1)",
 member_completeness="DELETE FROM Temperature_reference_members WHERE id=(SELECT id FROM Temperature_reference_members LIMIT 1)",
 duplicate_reference="INSERT INTO Temperature_reference_members SELECT id||'-duplicate',result,observation FROM Temperature_reference_members LIMIT 1",
 reference_count="UPDATE Temperature_results SET reference_count=0",
 result_arithmetic="UPDATE Temperature_results SET value=value+1",
 result_lineage="UPDATE Temperature_results SET producer_event='absent:event'",
 event_input_membership="DELETE FROM Temperature_event_inputs",
 event_interval="UPDATE Temperature_events SET finished_utc=started_utc-INTERVAL '1 second'",
 upstream_exists="INSERT INTO Temperature_upstream_links SELECT id,'absent:event' FROM Temperature_events LIMIT 1",
 provenance_cycle="INSERT INTO Temperature_upstream_links SELECT id,id FROM Temperature_events LIMIT 1",
 percentile_definition="UPDATE Temperature_percentile_definitions SET window_half_width_days=0",
 percentile_set_binding="UPDATE Temperature_percentile_reference_sets SET definition='absent:definition'",
 percentile_member_binding="UPDATE Temperature_percentile_reference_members SET observation='absent:observation'",
 percentile_reference_count="DELETE FROM Temperature_percentile_reference_members WHERE id=(SELECT id FROM Temperature_percentile_reference_members LIMIT 1)",
 percentile_duplicate_members="INSERT INTO Temperature_percentile_reference_members SELECT id||'-duplicate',reference_set,observation FROM Temperature_percentile_reference_members LIMIT 1",
 percentile_result_count="DELETE FROM Temperature_percentile_results WHERE id=(SELECT id FROM Temperature_percentile_results LIMIT 1)",
 percentile_result_binding="UPDATE Temperature_percentile_results SET target_observation='absent:observation'",
 percentile_arithmetic="UPDATE Temperature_percentile_results SET threshold_temperature=threshold_temperature+1",
 percentile_flag="UPDATE Temperature_percentile_results SET meets_or_exceeds=NOT meets_or_exceeds",
 percentile_lineage="UPDATE Temperature_percentile_results SET producer_event='absent:event'",
 percentile_input_membership="DELETE FROM Temperature_event_inputs",
 percentile_ordering="UPDATE Temperature_percentile_results SET threshold_temperature=1000 WHERE probability=0.9")
if(DBI::dbGetQuery(con,'SELECT count(*) n FROM Temperature_percentile_results')$n==0)mutations<-mutations[!startsWith(names(mutations),'percentile_')]
mutations<-c(mutations,normalization_values=if(DBI::dbGetQuery(con,'SELECT count(*) n FROM Temperature_normalization_evidence')$n>0)'UPDATE Temperature_normalization_evidence SET normalized_value=normalized_value+1'else"UPDATE Temperature_validation_policy SET native_unit='Cel'",observation_policy="UPDATE Temperature_observations SET statistic='daily_minimum'",definition_policy="UPDATE Temperature_definitions SET day_start_utc='00:00:00Z'")
mutations<-c(mutations,
 percentile_spatial_support="UPDATE Temperature_observations SET lon=lon+0.1 WHERE id=(SELECT observation FROM Temperature_percentile_reference_members LIMIT 1)",
 percentile_upstream_membership="DELETE FROM Temperature_upstream_links WHERE event IN (SELECT producer_event FROM Temperature_percentile_results)",
 comparison_upstream_membership="DELETE FROM Temperature_upstream_links WHERE event IN (SELECT producer_event FROM Temperature_results)")
if(DBI::dbGetQuery(con,'SELECT count(*) n FROM Temperature_percentile_results')$n==0)mutations<-mutations[!startsWith(names(mutations),'percentile_')]
mutations<-c(mutations,native_context_binding="UPDATE AmbientValueAtLocation SET native_unit='wrong'")
negative<-list()
for(n in names(mutations)){
 DBI::dbBegin(con);DBI::dbExecute(con,mutations[[n]]);bad<-DBI::dbGetQuery(con,rules[[n]])[[1]][1];DBI::dbRollback(con)
 negative[[n]]<-data.frame(rule=n,violations=bad,passed=!is.na(bad)&&bad>0)
}
negative<-do.call(rbind,negative);write.csv(negative,file.path(out,'negative-rules.csv'),row.names=FALSE)
stopifnot(all(negative$passed))
# Focused native-context edge cases: SQL NULL must not bypass a unit/value binding.
context_cases<-c(null_unit="UPDATE AmbientValueAtLocation SET native_unit=NULL",null_value="UPDATE AmbientValueAtLocation SET native_value=NULL",nonfinite_value="UPDATE AmbientValueAtLocation SET native_value=CAST('NaN' AS DOUBLE)",wrong_value="UPDATE AmbientValueAtLocation SET native_value=native_value+1",missing_parent="DELETE FROM AmbientValueAtLocation",wrong_date="UPDATE AmbientValueAtLocation SET date_label=date_label+INTERVAL '1 day'",wrong_interval="UPDATE AmbientValueAtLocation SET valid_time_start=valid_time_start+INTERVAL '1 hour'",null_interval="UPDATE AmbientValueAtLocation SET valid_time_start=NULL")
context_tests<-lapply(names(context_cases),function(n){DBI::dbBegin(con);DBI::dbExecute(con,context_cases[[n]]);bad<-DBI::dbGetQuery(con,rules[['native_context_binding']])[[1]][1];DBI::dbRollback(con);data.frame(test=n,violations=bad,passed=!is.na(bad)&&bad>0)})
context_tests<-do.call(rbind,context_tests);write.csv(context_tests,file.path(out,'native-context-cases.csv'),row.names=FALSE);stopifnot(all(context_tests$passed))
# Independent numerical oracle, using R type 7, not the calculation SQL.
sql<-paste('SELECT r.id,r.probability,r.threshold_temperature,o.value FROM Temperature_percentile_results r',
 'JOIN Temperature_percentile_reference_members m ON m.reference_set=r.reference_set JOIN Temperature_observations o ON o.id=m.observation')
v<-DBI::dbGetQuery(con,sql);oracle<-if(!nrow(v))data.frame(id=character(),expected=double(),actual=double(),passed=logical())else do.call(rbind,lapply(split(v,v$id),function(x){expected<-as.numeric(stats::quantile(x$value,probs=x$probability[1],type=7));data.frame(id=x$id[1],expected=expected,actual=x$threshold_temperature[1],passed=abs(expected-x$threshold_temperature[1])<1e-8)}))
write.csv(oracle,file.path(out,'quantile-oracle.csv'),row.names=FALSE);stopifnot(all(oracle$passed))
ties<-data.frame(target=c(10,10-1e-8,10+1e-8),threshold=10,expected=c(TRUE,FALSE,TRUE));ties$actual<-vapply(ties$target,function(x)DBI::dbGetQuery(con,'SELECT ? >= 10 AS flag',params=list(x))$flag,TRUE);ties$passed<-ties$actual==ties$expected
write.csv(ties,file.path(out,'tie-cases.csv'),row.names=FALSE);stopifnot(all(ties$passed))
DBI::dbDisconnect(con,shutdown=TRUE)
# JSON Schema rejection is independently exercised before storage casts.
doc<-jsonlite::read_json(file.path(run,'schema-instance.json'));schema<-file.path(root,'contracts/temperature-publication.schema.json')
valid<-function(x)isTRUE(jsonvalidate::json_validate(as.character(jsonlite::toJSON(x,auto_unbox=TRUE,null='null',digits=NA)),schema,engine='ajv'))
js<-list(valid_instance=valid(doc));x<-doc;x$observations[[1]]$value<-'text';js$text_in_value<-!valid(x);x<-doc;x$observations[[1]]$id<-NULL;js$missing_observation_id<-!valid(x);if(length(doc$percentile_results)){x<-doc;x$percentile_results[[1]]$probability<-'text';js$text_in_probability<-!valid(x)}
stopifnot(all(unlist(js)))
# Query guard is tested on isolated copies; accepted evidence remains unchanged.
guards<-list()
for(kind in c('intact','changed_parquet','changed_instance','missing_file')){
 d<-file.path(out,paste0('guard-',kind));dir.create(d)
 stopifnot(all(file.copy(list.files(run,full.names=TRUE),d,recursive=TRUE)))
 if(kind=='changed_parquet')cat('changed',file=file.path(d,'parquet/results.parquet'),append=TRUE)
 if(kind=='changed_instance')cat(' ',file=file.path(d,'schema-instance.json'),append=TRUE)
 if(kind=='missing_file')unlink(file.path(d,'parquet/results.parquet'))
 status<-system2(file.path(R.home('bin'),'Rscript'),shQuote(c(file.path(root,'R/query_store.R'),d,'query-results')),stdout=file.path(out,paste0(kind,'.log')),stderr=file.path(out,paste0(kind,'.log')))
 guards[[kind]]<-if(kind=='intact')status==0 else status!=0
}
stopifnot(all(unlist(guards)))
jsonlite::write_json(list(passed=TRUE,positive_rules=nrow(positive),negative_rules=nrow(negative),native_context_edge_cases=nrow(context_tests),independent_quantiles=nrow(oracle),ties=nrow(ties),json_schema=js,publication_guards=guards,scope='Isolated developer tests; no accepted publication was mutated'),file.path(out,'qualification.json'),pretty=TRUE,auto_unbox=TRUE)
cat('QUALIFICATION PASS\n')
