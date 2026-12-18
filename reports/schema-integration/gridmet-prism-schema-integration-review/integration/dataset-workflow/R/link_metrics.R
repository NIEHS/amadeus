# Explicit optional extension: prove that independently accepted metrics use matching ordinary targets.
# This does not claim that metric reference observations were produced by the ordinary run.
a <- commandArgs(trailingOnly = TRUE)
script <- normalizePath(sub('^--file=', '', grep('^--file=', commandArgs(), value = TRUE)[1]))
root <- dirname(dirname(dirname(script))); source(file.path(dirname(script), 'common.R'))
ordinary_fail(length(a) == 3, 'USAGE: link_metrics.R ORDINARY_RUN COMPLETE_METRIC_RUN NEW_LINK_JSON')
ordinary_pin(root)
ordinary <- normalizePath(a[1], mustWork = TRUE); metric <- normalizePath(a[2], mustWork = TRUE)
ordinary_fail(!file.exists(a[3]), 'LINK_OUTPUT_EXISTS')
guard <- function(run, metric = FALSE) {
    script <- if (metric) file.path(root, 'R/query_store.R') else file.path(root, 'dataset-workflow/R/query.R')
    query <- if (metric) 'query-original-comparisons' else 'values'
    log <- tempfile(); on.exit(unlink(log), add = TRUE)
    status <- system2(file.path(R.home('bin'), 'Rscript'), shQuote(c(script, run, query)), stdout = log, stderr = log)
    ordinary_fail(status == 0, paste0('PUBLICATION_GUARD_FAILED:', paste(readLines(log, warn = FALSE), collapse = '\n')))
}
guard(ordinary); guard(metric, TRUE)
o <- jsonlite::read_json(file.path(ordinary, 'schema-instance.json'))
m <- jsonlite::read_json(file.path(metric, 'schema-instance.json'))
profile <- jsonlite::read_json(file.path(metric, 'inputs/profile.json'))
periods <- jsonlite::read_json(file.path(metric, 'inputs/effective-reference-periods.json'))
metric_request <- jsonlite::read_json(file.path(metric, 'inputs/request.json'))
targets <- Filter(function(x) x$date == metric_request$target_date &&
    x$product_variable == profile$product_variable, m$observations)
ordinary_fail(length(targets) > 0, 'METRIC_TARGETS_REQUIRED')
metric_sites <- sort(unique(vapply(targets, `[[`, '', 'site_id')))
ordinary_fail(identical(metric_sites, sort(vapply(o$locations, `[[`, '', 'site_id'))), 'METRIC_SITE_SELECTION')
checked <- list()
for (target in targets) {
    match <- Filter(function(x) x$date == target$date && x$site_id == target$site_id &&
        x$product_variable == target$product_variable, o$observations)
    ordinary_fail(length(match) == 1, 'METRIC_TARGET_MEMBERSHIP')
    x <- match[[1]]
    ordinary_fail(x$canonical_variable == target$canonical_variable && x$unit == profile$native_unit &&
        abs(x$value * profile$normalization_scale + profile$normalization_offset - target$value) < 1e-7 &&
        x$valid_time_start == target$valid_time_start && x$valid_time_end == target$valid_time_end &&
        abs(x$lon - target$lon) < 1e-9 && abs(x$lat - target$lat) < 1e-9, 'METRIC_TARGET_MEANING')
    oa <- Filter(function(a) a$id == x$source_asset, o$assets)
    ma <- Filter(function(a) a$id == target$source_asset, m$assets)
    ordinary_fail(length(oa) == 1 && length(ma) == 1 && oa[[1]]$sha256 == ma[[1]]$sha256, 'METRIC_TARGET_SOURCE')
    checked[[length(checked) + 1L]] <- list(ordinary_observation = x$id, metric_target = target$id,
        source_sha256 = oa[[1]]$sha256, passed = TRUE)
}
ordinary_json(list(scope = 'Linked accepted publications with matching native target evidence; reference history belongs to metric publication',
    ordinary_run = ordinary, ordinary_acceptance_sha256 = ordinary_sha(file.path(ordinary, 'acceptance.json')),
    metric_run = metric, metric_acceptance_sha256 = ordinary_sha(file.path(metric, 'acceptance.json')),
    runtime_contract_sha256 = ordinary_sha(file.path(root, 'dataset-workflow/runtime-contract.json')),
    effective_reference_periods = periods, target_checks = checked, technical_link_passed = TRUE,
    scientific_approved = FALSE, production_approved = FALSE), a[3])
cat('OPTIONAL METRIC LINK PASS:', normalizePath(a[3]), '\n')
