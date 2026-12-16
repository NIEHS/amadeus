# Developer-only deterministic period policy checks; no source reads.
a<-commandArgs(trailingOnly=TRUE);stopifnot(length(a)==1)
script<-normalizePath(gsub('~+~',' ',sub('^--file=','',grep('^--file=',commandArgs(),value=TRUE)[1]),fixed=TRUE));root<-dirname(dirname(script))
source(file.path(root,'R/reference_policy.R'));profile<-jsonlite::read_json(file.path(root,'profiles/prism-tmax-reference-review-v1.json'))
base<-list(target_date='2025-02-05',metrics=list('historical_average','percentile'))
checks<-list();add<-function(n,ok)checks[[n]]<<-data.frame(test=n,passed=isTRUE(ok))
x<-resolve_reference_periods(base,profile);add('default_1991_2020',identical(unlist(x$historical_average$years),1991:2020));add('default_recorded',x$historical_average$default_used)
q<-base;q$historical_baseline_start_year<-2001;q$historical_baseline_end_year<-2020;x<-resolve_reference_periods(q,profile)
add('custom_contiguous_inclusive',identical(unlist(x$historical_average$years),2001:2020));add('custom_count20',x$historical_average$year_count==20L);add('custom_recorded',!x$historical_average$default_used);add('percentile_independent',identical(unlist(x$percentile$years),1991:2020))
q$historical_baseline_start_year<-2020;q$historical_baseline_end_year<-2021;x<-resolve_reference_periods(q,profile);add('minimum_two_years',identical(unlist(x$historical_average$years),2020:2021))
reject<-function(name,first,last,code,metrics=base$metrics){q<-base;q$metrics<-metrics;q$historical_baseline_start_year<-first;q$historical_baseline_end_year<-last;err<-tryCatch({resolve_reference_periods(q,profile);''},error=conditionMessage);add(name,grepl(code,err,fixed=TRUE))}
reject('start_only',2001,NULL,'PAIR_REQUIRED');reject('end_only',NULL,2020,'PAIR_REQUIRED');reject('reversed',2020,2001,'REVERSED');reject('one_year',2020,2020,'TOO_SHORT');reject('target_year_leak',2001,2025,'NOT_PRIOR_TO_TARGET');reject('future_end',2001,2026,'NOT_PRIOR_TO_TARGET');reject('unsupported_source',1978,1990,'OUTSIDE_SOURCE_SUPPORT');reject('fractional_year',2001.5,2020,'INTEGER_YEARS_REQUIRED');reject('text_year','2001',2020,'INTEGER_YEARS_REQUIRED');reject('unused_with_percentile',2001,2020,'NOT_USED',list('percentile'))
tests<-do.call(rbind,checks);write.csv(tests,a[1],row.names=FALSE);stopifnot(all(tests$passed));cat('REFERENCE POLICY PASS:',nrow(tests),'\n')
