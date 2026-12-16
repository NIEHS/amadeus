calculate_comparisons<-function(){
 for(kind in intersect(metrics,c('selected_prior_year','historical_average'))){
  selected_years<-if(kind=='selected_prior_year')request$reference_year else historical_years
  definition<-list(id=paste0(prefix,'/definition/',kind),canonical_variable=heat_profile$canonical_variable,product_variable=heat_profile$product_variable,reference_kind=kind,reference_aggregation=if(kind=='selected_prior_year')'none'else'arithmetic_mean',temperature_statistic=heat_profile$statistic,normalized_input_unit=heat_profile$input_unit,difference_unit_ucum='K',missingness_policy='reject_incomplete',leap_day_policy='reject_february_29',scientific_review_status='pending',target_date=as.character(target),requested_sites=arr(sites$site_id),day_start_utc=heat_profile$day_start_utc,definition_note='Versioned review profile; scientific approval pending')
  if(kind=='selected_prior_year')definition$reference_year<-request$reference_year else definition$baseline_years<-arr(historical_years)
  reqid<-paste0(prefix,'/request/',kind);doc$definitions[[length(doc$definitions)+1]]<<-definition
  doc$requests[[length(doc$requests)+1]]<<-list(id=reqid,definition=definition$id,target_date=as.character(target),sites=arr(sites$site_id),selected_years=arr(selected_years),scope='Explicit post-calculation heat exposure request')
  selected<-Filter(function(o)o$date==as.character(target)||(as.integer(substr(o$date,1,4))%in%selected_years&&substr(o$date,6,10)==format(target,'%m-%d')),doc$observations)
  selected<-unique_temperature_observations(selected)
  frame<-data.frame(site_id=vapply(selected,`[[`,'','site_id'),role=vapply(selected,function(o)if(o$date==as.character(target))'target'else'reference',''),value=vapply(selected,`[[`,0.0,'value'))
  require_ok(all(table(frame$site_id,frame$role)[,'reference']==length(selected_years)),'COMPARISON_MEMBERSHIP')
  DBI::dbWriteTable(compute,'selected',frame,overwrite=TRUE)
  file<-if(kind=='selected_prior_year')'target-minus-single-year.sql'else'target-minus-reference.sql';sql<-paste(readLines(file.path(root,'contracts',file)),collapse='\n')
  eid<-paste0(prefix,'/metric/',kind);start<-now();result<-DBI::dbGetQuery(compute,sql);output<-file.path(run,'science',paste0(kind,'.csv'));write.csv(result,output,row.names=FALSE);finish<-now()
  record_event(tool_name='DuckDB',tool_version=as.character(packageVersion('duckdb')),eid,'calculate','temperature_reference_sql',start,finish,unique(vapply(selected,`[[`,'','source_asset')),output,list(definition=definition,sql_sha256=sha(file.path(root,'contracts',file))),unique(vapply(selected,`[[`,'','producer_event')),nrow(result))
  aid<-make_asset(output,'temperature_comparison_results',eid)
  for(i in seq_len(nrow(result))){x<-result[i,];sid<-x$site_id;target_o<-Filter(function(o)o$site_id==sid&&o$date==as.character(target),selected)[[1]];rid<-paste0(prefix,'/result/',kind,'/',sid)
   doc$results[[length(doc$results)+1]]<<-list(id=rid,definition=definition$id,request=reqid,site_id=sid,target_observation=target_o$id,reference_temperature=x$reference_temperature,reference_count=as.integer(x$reference_count),value=x$temperature_difference,difference_unit_ucum='K',producer_event=eid,output_asset=aid)
   for(o in selected)if(o$site_id==sid&&o$date!=as.character(target))doc$reference_members[[length(doc$reference_members)+1]]<<-list(id=paste0(rid,'/',o$date),result=rid,observation=o$id)
  }
 }
}
calculate_percentiles<-function(){
 if(!'percentile'%in%metrics)return(invisible(NULL))
 d<-list(id=paste0(prefix,'/definition/percentile'),target_date=as.character(target),sites=arr(sites$site_id),product_variable=heat_profile$product_variable,canonical_variable=heat_profile$canonical_variable,statistic=heat_profile$statistic,input_unit=heat_profile$input_unit,baseline_start_year=heat_profile$baseline_start_year,baseline_end_year=heat_profile$baseline_end_year,window_half_width_days=heat_profile$window_half_width_days,probabilities=heat_profile$probabilities,quantile_method='continuous_linear_type7',comparison_operator='greater_than_or_equal',reference_distribution='pooled_calendar_window',missingness_policy='reject_incomplete',day_start_utc=heat_profile$day_start_utc,leap_day_policy='reject_window_containing_feb29',year_boundary_policy='reject_cross_year_window',scientific_review_status='pending')
 doc$percentile_definitions<<-list(d)
 expected_dates<-unlist(lapply(percentile_years,function(y){d<-as.Date(paste0(y,format(target,'-%m-%d')));as.character(seq(d-heat_profile$window_half_width_days,d+heat_profile$window_half_width_days,by='day'))}));expected_count<-length(unique(expected_dates))
 for(site in sites$site_id){sid<-paste0(prefix,'/reference-set/',site);obs<-unique_temperature_observations(Filter(function(o)o$site_id==site&&o$date%in%expected_dates,doc$observations))
  require_ok(length(obs)==expected_count,'PERCENTILE_REFERENCE_COUNT');doc$percentile_reference_sets[[length(doc$percentile_reference_sets)+1]]<<-list(id=sid,definition=d$id,site_id=site,observation_count=as.integer(expected_count),reference_year_count=length(percentile_years))
  for(o in obs)doc$percentile_reference_members[[length(doc$percentile_reference_members)+1]]<<-list(id=paste0(sid,'/',o$date),reference_set=sid,observation=o$id)
 }
 observations<-data.frame(id=vapply(doc$observations,`[[`,'','id'),site_id=vapply(doc$observations,`[[`,'','site_id'),date=as.Date(vapply(doc$observations,`[[`,'','date')),value=vapply(doc$observations,`[[`,0.0,'value'))
 members<-data.frame(reference_set=vapply(doc$percentile_reference_members,`[[`,'','reference_set'),observation=vapply(doc$percentile_reference_members,`[[`,'','observation'))
 targets<-observations[observations$date==target,,drop=FALSE];paths<-list()
 for(n in c('observations','members','targets')){DBI::dbWriteTable(compute,n,get(n),overwrite=TRUE);paths[[n]]<-file.path(run,'science',paste0(n,'.parquet'));DBI::dbExecute(compute,paste0('COPY "',n,'" TO ',DBI::dbQuoteString(compute,paths[[n]]),' (FORMAT PARQUET)'))}
 sql<-paste(readLines(file.path(root,'contracts/percentile-threshold.sql')),collapse='\n');for(n in names(paths))sql<-gsub(paste0('$',n),as.character(DBI::dbQuoteString(compute,paths[[n]])),sql,fixed=TRUE)
 eid<-paste0(prefix,'/metric/percentile');start<-now();result<-DBI::dbGetQuery(compute,sql);out<-file.path(run,'science/percentile.csv');write.csv(result,out,row.names=FALSE);finish<-now()
 used<-Filter(function(o)o$date%in%expected_dates||o$date==as.character(target),doc$observations)
 record_event(tool_name='DuckDB',tool_version=as.character(packageVersion('duckdb')),eid,'calculate','percentile_threshold_sql',start,finish,unique(vapply(used,`[[`,'','source_asset')),out,list(definition=d,sql_sha256=sha(file.path(root,'contracts/percentile-threshold.sql'))),unique(vapply(used,`[[`,'','producer_event')),nrow(result));aid<-make_asset(out,'percentile_results',eid)
 for(i in seq_len(nrow(result))){x<-result[i,];doc$percentile_results[[length(doc$percentile_results)+1]]<<-list(id=paste0(prefix,'/percentile/',x$site_id,'/',x$probability),definition=d$id,reference_set=x$reference_set,target_observation=x$target_observation,probability=x$probability,threshold_temperature=x$threshold_temperature,threshold_unit='K',meets_or_exceeds=x$meets_or_exceeds,producer_event=eid,output_asset=aid)}
}
