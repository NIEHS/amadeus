# Maintainer adversarial tests use explicitly synthetic fixtures, never fabricated native evidence.
a <- commandArgs(trailingOnly = TRUE)
script <- normalizePath(sub('^--file=', '', grep('^--file=', commandArgs(), value = TRUE)[1]))
root <- dirname(dirname(dirname(script)))
source(file.path(root, 'dataset-workflow/R/common.R')); source(file.path(root, 'dataset-workflow/R/storage.R'))
ordinary_fail(length(a) == 1 && !file.exists(a[1]), 'USAGE: test_boundary.R NEW_TEST_DIRECTORY')
dir.create(a[1], recursive = TRUE); output <- normalizePath(a[1])
fixture <- function(path) {
    dir.create(path); dir.create(file.path(path, 'science'))
    source <- file.path(output, 'synthetic-source.txt')
    writeLines('Synthetic boundary fixture; not a provider raster.', source)
    writeLines('Synthetic raster summary.', file.path(path, 'science/summary.txt'))
    write.csv(data.frame(site_id = 'test', time = '2025-02-05', pr_0 = 2),
        file.path(path, 'science/pr-ordinary.csv'), row.names = FALSE)
    write.csv(data.frame(site_id = 'test', date = '2025-02-05', value = 2, control_value = 2),
        file.path(path, 'science/pr-control.csv'), row.names = FALSE)
    asset <- function(id, file, producer, external = FALSE) list(id = id,
        path = if (external) file else paste0('science/', basename(file)),
        scope = if (external) 'external_source' else 'publication_relative', sha256 = ordinary_sha(file),
        bytes = as.numeric(file.info(file)$size), producer_event = producer)
    event <- function(id, role, inputs, upstream, out) list(id = id, role = role,
        function_name = paste0(role, '_gridmet'), package_version = 'synthetic',
        function_sha256 = paste(rep('a', 64), collapse = ''), started_utc = '2025-02-06T00:00:00Z',
        finished_utc = '2025-02-06T00:00:01Z', inputs = as.list(inputs), upstream = as.list(upstream),
        output_asset = out, arguments_json = '{}', capture_scope = 'SYNTHETIC TEST; no native operation asserted')
    profile <- jsonlite::read_json(file.path(root, 'dataset-workflow/profiles.json'))[['gridmet:pr']]
    doc <- list(schema_version = 'ordinary-dataset-publication-v1',
        request = list(dataset = 'gridmet', variables = list('pr'), start_date = '2025-02-05', end_date = '2025-02-05',
            sites_csv = 'sites.csv', missingness_policy = 'reject_nonfinite'),
        locations = list(list(site_id = 'test', lon = -78.6, lat = 35.7)),
        observations = list(list(id = 'test:pr', dataset = 'gridmet', variable = 'pr',
            product_variable = profile$product_variable, canonical_variable = profile$canonical_variable,
            site_id = 'test', lon = -78.6, lat = 35.7, date = '2025-02-05',
            valid_time_start = '2025-02-05T07:00:00Z', valid_time_end = '2025-02-06T07:00:00Z',
            unit = 'mm', value = 2, source_asset = 'source', calculated_asset = 'calculated', producer_event = 'calculate')),
        events = list(event('process', 'process', 'source', character(), 'summary'),
                      event('calculate', 'calculate', c('source', 'summary'), 'process', 'calculated')),
        assets = list(asset('source', source, 'registered_only', TRUE),
                      asset('summary', file.path(path, 'science/summary.txt'), 'process'),
                      asset('calculated', file.path(path, 'science/pr-ordinary.csv'), 'calculate'),
                      asset('control', file.path(path, 'science/pr-control.csv'), 'registered_only')),
        runtime_contract_sha256 = ordinary_sha(file.path(root, 'dataset-workflow/runtime-contract.json')))
    doc
}
cases <- list(
    valid = list(change = function(d) d, error = NULL),
    text_in_numeric_value = list(change = function(d) {d$observations[[1]]$value <- 'text'; d}, error = ''),
    missing_numeric_value = list(change = function(d) {d$observations[[1]]$value <- NULL; d}, error = ''),
    nonfinite_numeric_value = list(change = function(d) {d$observations[[1]]$value <- Inf; d}, error = ''),
    missing_request_field = list(change = function(d) {d$request$dataset <- NULL; d}, error = ''),
    heat_field_in_ordinary_request = list(change = function(d) {d$request$reference_year <- 2021; d}, error = ''),
    wrong_unit = list(change = function(d) {d$observations[[1]]$unit <- 'K'; d}, error = 'catalog_unit_binding'),
    wrong_variable_binding = list(change = function(d) {d$observations[[1]]$canonical_variable <- 'wrong'; d}, error = 'catalog_unit_binding'),
    changed_value = list(change = function(d) {d$observations[[1]]$value <- 3; d}, error = 'ordinary_native_values'),
    missing_observation = list(change = function(d) {d$observations <- list(); d}, error = 'OBSERVATIONS_REQUIRED'),
    duplicated_observation = list(change = function(d) {d$observations[[2]] <- d$observations[[1]]; d}, error = 'complete_request_membership'),
    wrong_site = list(change = function(d) {d$observations[[1]]$site_id <- 'other'; d}, error = 'complete_request_membership'),
    wrong_coordinate = list(change = function(d) {d$observations[[1]]$lon <- -90; d}, error = 'location_binding'),
    wrong_date = list(change = function(d) {d$observations[[1]]$date <- '2025-02-06'; d}, error = 'complete_request_membership'),
    wrong_interval = list(change = function(d) {d$observations[[1]]$valid_time_start <- '2025-02-05T08:00:00Z'; d}, error = 'physical_interval'),
    dangling_source = list(change = function(d) {d$observations[[1]]$source_asset <- 'missing'; d}, error = 'source_lineage'),
    dangling_producer = list(change = function(d) {d$observations[[1]]$producer_event <- 'missing'; d}, error = 'ordinary_asset_binding'),
    wrong_function = list(change = function(d) {d$events[[2]]$function_name <- 'calculate_prism'; d}, error = 'ordinary_asset_binding'),
    missing_input = list(change = function(d) {d$events[[2]]$inputs <- list('summary'); d}, error = 'source_lineage'),
    missing_process_link = list(change = function(d) {d$events[[2]]$upstream <- list(); d}, error = 'processing_lineage'),
    reversed_event = list(change = function(d) {d$events[[2]]$finished_utc <- '2025-02-05T00:00:00Z'; d}, error = 'event_intervals'),
    provenance_cycle = list(change = function(d) {d$events[[1]]$upstream <- list('calculate'); d}, error = 'provenance_cycles'),
    contract_drift = list(change = function(d) {d$runtime_contract_sha256 <- paste(rep('b',64),collapse=''); d}, error = 'PUBLICATION_CONTRACT_BINDING'),
    asset_hash = list(change = function(d) {d$assets[[1]]$sha256 <- paste(rep('b',64),collapse=''); d}, error = 'ASSET_IDENTITY'),
    unsafe_path = list(change = function(d) {d$assets[[2]]$path <- '../outside'; d}, error = 'UNSAFE_ARTIFACT_PATH'),
    unknown_profile = list(change = function(d) {d$request$variables <- list('not_supported'); d}, error = 'PROFILE_NOT_IMPLEMENTED')
)
report <- list()
for (name in names(cases)) {
    path <- file.path(output, name); doc <- cases[[name]]$change(fixture(path))
    ordinary_json(doc, file.path(path, 'schema-instance.json'))
    error <- tryCatch({ordinary_store(path, root); NULL}, error = function(e) conditionMessage(e))
    expected <- cases[[name]]$error
    passed <- if (is.null(expected)) is.null(error) && file.exists(file.path(path, 'acceptance.json')) else
        !is.null(error) && grepl(expected, error, fixed = TRUE) && !file.exists(file.path(path, 'acceptance.json'))
    report[[length(report) + 1L]] <- data.frame(case = name, expected = if (is.null(expected)) 'accept' else expected,
        observed = if (is.null(error)) 'accept' else error, passed = passed)
}
query_script <- file.path(root, 'dataset-workflow/R/query.R')
valid <- file.path(output, 'valid')
log <- file.path(output, 'query.log')
status <- system2(file.path(R.home('bin'),'Rscript'), shQuote(c(query_script, valid, 'lineage')), stdout = log, stderr = log)
report[[length(report)+1L]] <- data.frame(case = 'guarded_query', expected = 'accept', observed = status, passed = status == 0)
cat('tampered bytes', file = file.path(valid, 'parquet/observations.parquet'), append = TRUE)
status <- system2(file.path(R.home('bin'),'Rscript'), shQuote(c(query_script, valid, 'values')), stdout = log, stderr = log)
report[[length(report)+1L]] <- data.frame(case = 'tampered_parquet', expected = 'reject', observed = status, passed = status != 0)
result <- do.call(rbind, report); write.csv(result, file.path(output, 'boundary-tests.csv'), row.names = FALSE)
print(result[, c('case','passed')], row.names = FALSE)
ordinary_fail(all(result$passed), 'BOUNDARY_TEST_FAILURE')
