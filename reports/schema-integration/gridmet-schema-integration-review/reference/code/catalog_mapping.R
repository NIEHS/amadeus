# Isolated technical-shadow catalog mapping. No Amadeus call or source-data decode.
catalog_map_instance <- function(doc,root,run_dir,request,results,metadata) {
  upstream <- jsonlite::read_json(file.path(root,'catalog/upstream-gridmet.json'))
  hash <- function(p) digest::digest(file=p,algo='sha256')
  encode <- function(x)as.character(jsonlite::toJSON(x,auto_unbox=TRUE,null='null',digits=NA))
  allpv <- setNames(upstream$product_variables,vapply(upstream$product_variables,function(x)x$id,''))
  bycode <- setNames(Filter(function(x)!is.null(x$amadeus_variable_code)&&x$amadeus_variable_code%in%request$variables,upstream$product_variables),request$variables)
  # Code order from source JSON is not the caller order: resolve by the actual code.
  bycode <- setNames(unname(bycode),vapply(bycode,function(x)x$amadeus_variable_code,''))
  if(!setequal(names(bycode),request$variables))stop('Catalog binding coverage mismatch')
  canonical <- setNames(upstream$canonical_variables,vapply(upstream$canonical_variables,function(x)x$id,''))
  selectedpv <- lapply(request$variables,function(c)bycode[[c]])
  productids <- unique(vapply(selectedpv,function(x)x$product,''));canonicalids <- unique(vapply(selectedpv,function(x)x$canonical_variable,''))
  products <- Filter(function(x)x$id%in%productids,upstream$products)
  if(length(products)!=1L||products[[1]]$id!='amadeus:product/gridmet')stop('Candidate profile covers daily product only')
  description <- products[[1]]$description
  if(!grepl('07:00 UTC on the labelled date through 07:00 UTC the next date',description,fixed=TRUE)||products[[1]]$day_boundary_convention!='local_midnight')stop('Catalog temporal description changed; review explicit test interpretation')
  oldpv <- setNames(doc$product_variables,vapply(doc$product_variables,function(x)x$id,''))
  old_to_code <- setNames(vapply(doc$product_variables,function(x)x$amadeus_variable_code,''),vapply(doc$product_variables,function(x)x$id,''))
  doc$data_sources <- Filter(function(x)x$id%in%vapply(products,function(x)x$data_source,''),upstream$data_sources)
  doc$products <- products
  doc$grid_definitions <- Filter(function(x)x$id%in%vapply(products,function(x)x$grid_definition,''),upstream$grid_definitions)
  doc$canonical_variables <- Filter(function(x)x$id%in%canonicalids,upstream$canonical_variables)
  doc$product_variables <- selectedpv
  doc$privacy_profiles <- upstream$privacy_profiles
  # Actual source observations are checked against declared metadata before reuse.
  source_checks <- list()
  for(code in request$variables){
    pv <- bycode[[code]];m <- metadata[[code]];a <- m$attributes
    if(!identical(m$source_variable,pv$native_name))stop('CATALOG_SOURCE_NAME_MISMATCH: ',code)
    if(!is.null(pv$native_value_scale_factor)&&!is.null(a$scale_factor)&&abs(pv$native_value_scale_factor-a$scale_factor)>1e-12)stop('CATALOG_PACKING_SCALE_MISMATCH: ',code)
    if(!is.null(pv$native_value_offset)&&!is.null(a$add_offset)&&abs(pv$native_value_offset-a$add_offset)>1e-12)stop('CATALOG_PACKING_OFFSET_MISMATCH: ',code)
    source_checks[[code]]<-list(native_name=m$source_variable,source_units=a$units,catalog_native_units=pv$native_units_ucum,source_hash=m$sha256,packing_applied_by_exporter=FALSE)
  }
  for(i in seq_along(doc$assets)){
    x<-doc$assets[[i]];x$product<-productids[1]
    x$variables_present<-unname(lapply(x$variables_present,function(id)bycode[[old_to_code[[id]]]]$id))
    doc$assets[[i]]<-x
  }
  for(i in seq_along(doc$extraction_requests)){
    q<-doc$extraction_requests[[i]];q$requested_product_variables<-unname(lapply(selectedpv,function(x)x$id));q$requested_canonical_variables<-unname(lapply(selectedpv,function(x)x$canonical_variable))
    q$time_window_start<-paste0(request$dates[1],'T07:00:00Z');q$time_window_end<-paste0(request$dates[2]+1,'T07:00:00Z')
    doc$extraction_requests[[i]]<-q
  }
  writer_events<-list();values<-doc$ambient_values_at_location
  for(i in seq_along(values)){
    v<-values[[i]];code<-old_to_code[[v$product_variable]];pv<-bycode[[code]];cvar<-canonical[[pv$canonical_variable]]
    v$product_variable<-pv$id;v$canonical_variable<-cvar$id;v$native_value_unit_ucum<-pv$native_units_ucum;v$value_unit_ucum<-cvar$units_ucum
    date<-substr(v$valid_time_start,1,10);v$valid_time_start<-paste0(date,'T07:00:00Z');v$valid_time_end<-paste0(as.Date(date)+1,'T07:00:00Z')
    if(code%in%c('tmmx','tmmn')){
      started<-Sys.time()
      if(pv$native_units_ucum!='K'||cvar$units_ucum!='Cel'||!grepl('canonical_value = decoded_native - 273.15',pv$unit_conversion_formula,fixed=TRUE))stop('Unqualified temperature formula')
      original_run<-v$processing_run;original_asset<-v$asset
      v$value<-v$native_value-273.15
      transform_id<-paste0(v$id,'/canonicalize');asset_id<-paste0(transform_id,'/asset')
      path<-file.path(run_dir,paste0('canonical-',i,'.json'));jsonlite::write_json(list(input_asset=original_asset,input_run=original_run,native_value=v$native_value,native_unit='K',canonical_value=v$value,canonical_unit='Cel',formula='canonical = decoded_native - 273.15'),path,auto_unbox=TRUE,pretty=TRUE,digits=NA)
      ended<-Sys.time()
      doc$tool_runs<-c(doc$tool_runs,list(list(id=transform_id,run_role='harmonize',tool_name='catalog_boundary_candidate',tool_version='technical-shadow-v1',function_name='catalog_map_instance',run_arguments=encode(list(formula='canonical=decoded_native-273.15',packing_reapplied=FALSE,input_value=v$native_value)),run_timestamp_utc=format(started,'%Y-%m-%dT%H:%M:%SZ',tz='UTC'),run_duration_seconds=round(as.numeric(difftime(ended,started,units='secs')),6),status='succeeded',upstream_runs=list(original_run),input_asset_ids=list(original_asset),output_row_count=1L)))
      doc$assets<-c(doc$assets,list(list(id=asset_id,product=productids[1],local_path=normalizePath(path),size_bytes=as.numeric(file.info(path)$size),sha256=hash(path),produced_by_run=transform_id,variables_present=list(pv$id),materialization_mode='full_materialization',value_state='materialized')))
      v$processing_run<-transform_id;v$asset<-asset_id
      writer_events[[length(writer_events)+1L]]<-list(kind='observed_canonical_conversion',run=transform_id,input_run=original_run,input_asset=original_asset,output_asset=asset_id,output_sha256=hash(path),started=format(started,'%Y-%m-%dT%H:%M:%OS6Z',tz='UTC'),ended=format(ended,'%Y-%m-%dT%H:%M:%OS6Z',tz='UTC'),native_value=v$native_value,canonical_value=v$value,formula='canonical=decoded_native-273.15')
    }else if(pv$native_units_ucum!=cvar$units_ucum)stop('Unqualified native/canonical conversion: ',code)
    v$null_semantics<-if(v$value==0)'true_zero'else'present'
    values[[i]]<-v
  }
  doc$ambient_values_at_location<-values
  policy<-list(status='technical_shadow_not_scientific_approval',upstream_catalog_sha256=hash(file.path(root,'catalog/upstream-gridmet.json')),metadata_authority='upstream catalog only; explicit operational test policy separate',source_checks=source_checks,physical_time_interpretation='Catalog prose fixed MST07UTC to07UTC; explicit candidate test interpretation, human review pending',packing_state='Ordinary Amadeus outputs treated as decoded native values; source attributes checked; no second packing decode',sph_unit='Catalog kg/kg used for dimensionless decoded numeric values; equivalence review pending',scientific_or_production_approval=FALSE)
  jsonlite::write_json(policy,file.path(run_dir,'catalog-mapping-policy.json'),auto_unbox=TRUE,pretty=TRUE,digits=NA)
  jsonlite::write_json(writer_events,file.path(run_dir,'catalog-writer-events.json'),auto_unbox=TRUE,pretty=TRUE,digits=NA)
  doc
}
