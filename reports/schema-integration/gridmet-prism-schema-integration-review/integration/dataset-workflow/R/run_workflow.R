# One explicit coordinator: ordinary publication first, optional derived heat publication second.
a<-commandArgs(trailingOnly=TRUE)
script<-normalizePath(sub('^--file=','',grep('^--file=',commandArgs(),value=TRUE)[1]))
root<-dirname(dirname(dirname(script)));source(file.path(dirname(script),'common.R'))
out<-NULL
main<-function(){
 ordinary_fail(length(a)==2,'USAGE: run_workflow.R CONFIG_JSON NEW_OUTPUT_DIRECTORY')
 ordinary_pin(root);config_file<-normalizePath(a[1],mustWork=TRUE);config<-jsonlite::read_json(config_file)
 ordinary_fail(all(names(config)%in%c('ordinary_request','source_index','heat_request','reference_publication','metric_cache_index')),'UNKNOWN_WORKFLOW_CONFIG_FIELD')
 path<-function(x){ordinary_fail(is.character(x)&&length(x)==1,'CONFIG_PATH_REQUIRED');normalizePath(if(grepl('^/',x))x else file.path(dirname(config_file),x),mustWork=TRUE)}
 request<-path(config$ordinary_request);index<-path(config$source_index)
 heat_request<-if(is.null(config$heat_request))NULL else path(config$heat_request)
 reference<-if(is.null(config$reference_publication))NULL else path(config$reference_publication)
 cache<-if(is.null(config$metric_cache_index))NULL else path(config$metric_cache_index)
 ordinary_fail(is.null(heat_request)||!is.null(reference)||!is.null(cache),'METRIC_REFERENCE_INPUT_REQUIRED')
 ordinary_fail(is.null(reference)||is.null(cache),'AMBIGUOUS_METRIC_REFERENCE_MODE')
 ordinary_fail(!is.null(heat_request)||(is.null(reference)&&is.null(cache)),'METRIC_REFERENCE_WITHOUT_METRIC_REQUEST')
 ordinary_fail(!file.exists(a[2]),'OUTPUT_ALREADY_EXISTS');dir.create(a[2],recursive=TRUE);out<<-normalizePath(a[2])
 ordinary_json(config,file.path(out,'workflow-inputs.json'))
 invoke<-function(script,args,log){
  status<-system2(file.path(R.home('bin'),'Rscript'),shQuote(c(file.path(root,script),args)),
   stdout=file.path(out,log),stderr=file.path(out,paste0(log,'.stderr.log')))
  ordinary_fail(status==0,paste0('WORKFLOW_STAGE_FAILED:',log))
 }
 ordinary<-file.path(out,'ordinary');invoke('dataset-workflow/R/run.R',c(request,index,ordinary),'ordinary.log')
 invoke('dataset-workflow/R/query.R',c(ordinary,'lineage'),'ordinary-lineage.csv')
 children<-list(ordinary=list(path='ordinary',acceptance_sha256=ordinary_sha(file.path(ordinary,'acceptance.json'))))
 if(!is.null(heat_request)){
  cfg<-list(ordinary_publication=ordinary)
  if(!is.null(reference))cfg$reference_publication<-reference else cfg$cache_index<-cache
  cfgfile<-file.path(out,'metric-config.json');ordinary_json(cfg,cfgfile)
  invoke('R/run_request.R',c('--request',heat_request,'--config',cfgfile,'--output-root',file.path(out,'heat')),'heat.log')
  heat<-list.dirs(file.path(out,'heat'),recursive=FALSE,full.names=TRUE)
  ordinary_fail(length(heat)==1,'HEAT_PUBLICATION_NOT_UNIQUE')
  invoke('R/query_store.R',c(heat,'query-lineage'),'heat-lineage.csv')
  invoke('dataset-workflow/R/link_metrics.R',c(ordinary,heat,file.path(out,'ordinary-heat-link.json')),'link.log')
  children$heat<-list(path=substring(heat,nchar(out)+2),acceptance_sha256=ordinary_sha(file.path(heat,'acceptance.json')))
 }
 dataset<-jsonlite::read_json(request)$dataset
 authority<-jsonlite::read_json(file.path(root,'dataset-workflow/catalog-build/catalog-intake.json'))$sources[[dataset]]
 ordinary_json(list(completed=TRUE,technical_accepted=TRUE,children=children,dataset=dataset,
  catalog_source_kind=authority$source_kind,producer_approved=FALSE,
  runtime_contract_sha256=ordinary_sha(file.path(root,'dataset-workflow/runtime-contract.json')),
  scope='Sequential ordinary publication and optional direct derivation; each child independently guarded; not a cross-publication atomic transaction',
  scientific_approved=FALSE,production_approved=FALSE),file.path(out,'workflow-receipt.json'))
 cat('GENERAL WORKFLOW PASS:',out,'\n')
}
tryCatch(main(),error=function(e){
 if(!is.null(out))ordinary_json(list(completed=FALSE,technical_accepted=FALSE,error=conditionMessage(e),
  scope='Inspect child receipts; an ordinary child may remain accepted when the optional heat stage fails'),file.path(out,'workflow-receipt.json'))
 stop(conditionMessage(e),call.=FALSE)
})
