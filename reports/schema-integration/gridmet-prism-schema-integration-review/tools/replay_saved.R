# A saved-publication review. Does not download data or rerun native scientific calls.
a <- commandArgs(trailingOnly = TRUE)
if (length(a) != 1L) stop('Usage: Rscript tools/replay_saved.R NEW_OUTPUT_DIRECTORY')
Sys.setenv(TZ = 'UTC')
script <- normalizePath(sub('^--file=', '', grep('^--file=', commandArgs(), value = TRUE)[1]))
root <- dirname(dirname(script))
for (n in c('jsonlite', 'digest', 'DBI', 'duckdb'))
    if (!requireNamespace(n, quietly = TRUE)) stop('Missing package: ', n)
sha <- function(p) digest::digest(file = p, algo = 'sha256')
pin <- jsonlite::read_json(file.path(root, 'integration/dataset-workflow/runtime-contract.json'))
for (f in names(pin$files))
    stopifnot(sha(file.path(root, 'integration', f)) == pin$files[[f]])
if (file.exists(a[1])) stop('Choose a new output directory')
dir.create(a[1], recursive = TRUE)
out <- normalizePath(a[1])
index <- jsonlite::read_json(file.path(root, 'evidence/saved-publications.json'))
rows <- list()
invoke <- function(relative, args, output) {
    status <- system2(file.path(R.home('bin'), 'Rscript'),
        shQuote(c(file.path(root, 'integration', relative), args)),
        stdout = output, stderr = paste0(output, '.stderr.log'))
    if (status != 0) stop('Saved publication check failed: ', relative, '; inspect ', output, '.stderr.log')
}
for (dataset in names(index)) {
    entry <- index[[dataset]]
    archive <- file.path(root, entry$archive)
    stopifnot(sha(archive) == entry$sha256)
    listing <- utils::unzip(archive, list = TRUE)$Name
    stopifnot(!anyDuplicated(listing), !any(grepl('(^/|^[A-Za-z]:|(^|/)\\.\\.(/|$)|\\\\)', listing)))
    dest <- file.path(out, dataset)
    dir.create(dest)
    utils::unzip(archive, exdir = dest)
    workflow <- jsonlite::read_json(file.path(dest, 'workflow-receipt.json'))
    stopifnot(isTRUE(workflow$completed), isTRUE(workflow$technical_accepted))
    for (child in workflow$children) {
        stopifnot(!grepl('(^/|(^|/)\\.\\.(/|$))', child$path))
        stopifnot(sha(file.path(dest, child$path, 'acceptance.json')) == child$acceptance_sha256)
    }
    ordinary <- file.path(dest, workflow$children$ordinary$path)
    heat <- file.path(dest, workflow$children$heat$path)
    invoke('dataset-workflow/R/query.R', c(ordinary, 'values'), file.path(dest, 'ordinary-query.csv'))
    invoke('dataset-workflow/R/query.R', c(ordinary, 'lineage'), file.path(dest, 'ordinary-lineage-query.csv'))
    invoke('R/query_store.R', c(heat, 'query-original-comparisons'), file.path(dest, 'comparisons-query.csv'))
    invoke('R/query_store.R', c(heat, 'query-results'), file.path(dest, 'percentiles-query.csv'))
    invoke('R/query_store.R', c(heat, 'query-lineage'), file.path(dest, 'heat-lineage-query.csv'))
    counts <- vapply(c('ordinary-query.csv', 'comparisons-query.csv', 'percentiles-query.csv'),
        function(f) nrow(read.csv(file.path(dest, f))), 0L)
    stopifnot(identical(unname(counts), as.integer(unlist(entry$expected_rows))))
    for (kind in c('ordinary', 'heat')) {
        run <- if (kind == 'ordinary') ordinary else heat
        database <- file.path(run, 'database', if (kind == 'ordinary') 'observations.duckdb' else 'temperature.duckdb')
        con <- DBI::dbConnect(duckdb::duckdb(), dbdir = database, read_only = TRUE)
        rules <- jsonlite::read_json(file.path(run, 'contract/rules.json'))
        violations <- vapply(rules, function(sql) as.numeric(DBI::dbGetQuery(con, sql)[[1]][1]), 0.0)
        DBI::dbDisconnect(con, shutdown = TRUE)
        write.csv(data.frame(rule = names(violations), violations, passed = violations == 0),
            file.path(dest, paste0(kind, '-rules.csv')), row.names = FALSE)
        stopifnot(length(violations) == if (kind == 'ordinary') 20 else 37, all(violations == 0))
    }
    rows[[dataset]] <- data.frame(dataset, ordinary_records = counts[1], comparison_results = counts[2],
        percentile_results = counts[3], ordinary_rules = 20L, metric_rules = 37L,
        publication_guards_passed = TRUE, saved_query_passed = TRUE)
}
write.csv(do.call(rbind, rows), file.path(out, 'replay-summary.csv'), row.names = FALSE)
jsonlite::write_json(list(completed = TRUE, scope = 'Saved evidence: publication guards, stored SQL and queries; no new acquisition or native extraction',
    runtime_contract_sha256 = sha(file.path(root, 'integration/dataset-workflow/runtime-contract.json')),
    packages = setNames(lapply(c('jsonlite', 'digest', 'DBI', 'duckdb'), function(n) as.character(packageVersion(n))),
        c('jsonlite', 'digest', 'DBI', 'duckdb')), session = capture.output(sessionInfo())),
    file.path(out, 'replay-receipt.json'), auto_unbox = TRUE, pretty = TRUE)
cat('SAVED REPLAY PASS:', out, '\n')
