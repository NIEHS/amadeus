# Shared affine normalization and actual recording. Native extraction stays in adapters.
normalize_adapter_observations<-function(native,day,source_asset,native_asset,input_assets,upstream){
 require_ok(nrow(native)==nrow(sites)&&identical(as.character(native$site_id),sites$site_id),'ORDINARY_OUTPUT_SHAPE')
 require_ok(all(is.finite(native$native_value))&&all(is.finite(native$control_value))&&all(abs(native$native_value-native$control_value)<1e-8),'ORDINARY_SOURCE_PARITY')
 eid<-paste0(prefix,'/normalize/',format(day,'%Y%m%d'));start<-now()
 normalized<-data.frame(id=paste0(prefix,'/ordinary/',native$site_id,'/',day),site_id=native$site_id,date=as.character(day),native_value=native$native_value,native_unit=heat_profile$native_unit,normalized_value=native$native_value*heat_profile$normalization_scale+heat_profile$normalization_offset,normalized_unit=heat_profile$input_unit,source_asset=source_asset,producer_event=eid,control_value=native$control_value)
 output<-file.path(run,'science',paste0('normalized-',format(day,'%Y%m%d'),'.csv'));write.csv(normalized,output,row.names=FALSE)
 record_event(eid,'harmonize','normalize_temperature_unit',start,now(),c(input_assets,native_asset),output,list(source_unit=heat_profile$native_unit,target_unit=heat_profile$input_unit,scale=heat_profile$normalization_scale,offset=heat_profile$normalization_offset,method='explicit_affine_temperature_conversion_v1'),upstream,nrow(normalized))
 make_asset(output,'normalization_results',eid)
 for(i in seq_len(nrow(sites)))doc$observations[[length(doc$observations)+1]]<<-observation(normalized$id[i],sites[i,,drop=FALSE],day,normalized$normalized_value[i],source_asset,eid)
}
