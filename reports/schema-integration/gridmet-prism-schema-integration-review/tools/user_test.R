# User testing only: existing runners/rules are reused; accepted input data stay read-only.
args <- commandArgs(trailingOnly = TRUE)
Sys.setenv(TZ = 'UTC')
usage <- paste('Usage:',
    'Rscript tools/user_test.R prepare gridmet|prism NEW_WORKSPACE',
    'Rscript tools/user_test.R saved NEW_OUTPUT [TESTER_ID]',
    'Rscript tools/user_test.R workflow CONFIG_JSON NEW_OUTPUT [TESTER_ID]', sep = '\n')
if (!length(args) || !args[1] %in% c('prepare', 'saved', 'workflow')) stop(usage, call. = FALSE)
mode <- args[1]
valid <- switch(mode, prepare = length(args) == 3L && args[2] %in% c('gridmet', 'prism'),
    saved = length(args) %in% 2:3, workflow = length(args) %in% 3:4)
if (!valid) stop(usage, call. = FALSE)
script <- normalizePath(sub('^--file=', '', grep('^--file=', commandArgs(), value = TRUE)[1]))
root <- dirname(dirname(script))
out_arg <- if (mode == 'saved') args[2] else args[3]
if (file.exists(out_arg)) stop('OUTPUT_EXISTS: choose a new output directory; existing results are preserved', call. = FALSE)
if (!dir.create(out_arg, recursive = TRUE)) stop('OUTPUT_NOT_WRITABLE: ', out_arg, call. = FALSE)
out <- normalizePath(out_arg)
tester <- if (mode == 'saved' && length(args) == 3L) args[3] else
    if (mode == 'workflow' && length(args) == 4L) args[4] else 'not supplied'
stages <- data.frame(stage = character(), status = character(), elapsed_seconds = numeric(), detail = character())
negative <- data.frame(dataset = character(), test = character(), observed = character(), expected = character(), passed = logical())
checkpoints <- data.frame(checkpoint = character(), status = character(), detail = character())
completed <- FALSE
current <- 'setup'
failure <- NULL
versions <- NULL
summary <- NULL
now <- function() format(Sys.time(), '%Y-%m-%dT%H:%M:%SZ', tz = 'UTC')
started <- now()
say <- function(...) {
    s <- paste0(..., collapse = '')
    cat(s, '\n')
    cat(s, '\n', file = file.path(out, 'run.log'), append = TRUE)
}
sha <- function(p) digest::digest(file = p, algo = 'sha256')
csv <- function(x, name) write.csv(x, file.path(out, name), row.names = FALSE)
stage <- function(name, action) {
    current <<- name
    say('STAGE: ', name)
    begin <- proc.time()[['elapsed']]
    tryCatch({
        value <- action()
        stages <<- rbind(stages, data.frame(stage = name, status = 'passed',
            elapsed_seconds = proc.time()[['elapsed']] - begin, detail = ''))
        value
    }, error = function(e) {
        stages <<- rbind(stages, data.frame(stage = name, status = 'failed',
            elapsed_seconds = proc.time()[['elapsed']] - begin, detail = conditionMessage(e)))
        stop(e)
    })
}
invoke <- function(relative, arguments, log, expected_success = TRUE) {
    path <- file.path(out, log)
    status <- system2(file.path(R.home('bin'), 'Rscript'),
        shQuote(c(file.path(root, relative), arguments)), stdout = path, stderr = paste0(path, '.stderr.log'))
    if (expected_success && status != 0) stop('CHILD_FAILED: ', relative, '; see ', log, ' and ', log, '.stderr.log', call. = FALSE)
    list(status = status, log = path, stderr = paste0(path, '.stderr.log'))
}
identity <- function() {
    git <- Sys.which('git')
    result <- list(commit = NULL, package_tracked_in_commit = NULL, working_tree_changes = NULL)
    if (nzchar(git)) {
        run <- function(a) suppressWarnings(system2(git, shQuote(c('-C', root, a)), stdout = TRUE, stderr = FALSE))
        head <- run(c('rev-parse', 'HEAD'))
        top <- run(c('rev-parse', '--show-toplevel'))
        if (length(head) == 1L && is.null(attr(head, 'status')) && length(top) == 1L) {
            result$commit <- head
            prefix <- substring(root, nchar(normalizePath(top)) + 2L)
            tracked <- run(c('cat-file', '-e', paste0('HEAD:', prefix, '/packet-manifest.json')))
            result$package_tracked_in_commit <- is.null(attr(tracked, 'status'))
            result$working_tree_changes <- unname(as.list(run(c('status', '--porcelain', '--', root))))
        }
    }
    result
}
reject_on_copies <- function(dataset, ordinary) {
    dest <- file.path(out, 'negative-cases', dataset)
    dir.create(dest, recursive = TRUE)
    original <- file.path(ordinary, 'database/observations.duckdb')
    before <- sha(original)
    original_parquet <- file.path(ordinary, 'parquet/observations.parquet')
    parquet_before <- sha(original_parquet)
    copy <- file.path(dest, 'wrong-unit.duckdb')
    stopifnot(file.copy(original, copy))
    con <- DBI::dbConnect(duckdb::duckdb(), dbdir = copy)
    test <- tryCatch({
        row <- DBI::dbGetQuery(con, 'SELECT id,unit FROM observations ORDER BY id LIMIT 1')
        stopifnot(nrow(row) == 1L)
        wrong <- if (row$unit == 'K') 'mm' else 'K'
        DBI::dbExecute(con, 'UPDATE observations SET unit=? WHERE id=?', params = list(wrong, row$id))
        sql <- jsonlite::read_json(file.path(ordinary, 'contract/rules.json'))$catalog_unit_binding
        violations <- as.numeric(DBI::dbGetQuery(con, sql)[[1]][1])
        stopifnot(is.finite(violations), violations > 0)
        data.frame(dataset, test = 'wrong_unit_sql_rule', observed = paste('violations', violations),
            expected = 'catalog_unit_binding returns one or more violations', passed = TRUE)
    }, finally = DBI::dbDisconnect(con, shutdown = TRUE))
    stopifnot(sha(original) == before)
    negative <<- rbind(negative, test)
    # Exercise the actual guarded query against a changed owned Parquet file.
    damaged <- file.path(dest, 'changed-parquet-publication')
    dir.create(damaged)
    files <- list.files(ordinary, full.names = TRUE, all.files = TRUE, no.. = TRUE)
    stopifnot(all(file.copy(files, damaged, recursive = TRUE)))
    parquet <- file.path(damaged, 'parquet/observations.parquet')
    connection <- file(parquet, open = 'ab')
    writeBin(charToRaw('isolated user-test mutation'), connection)
    close(connection)
    result <- invoke('integration/dataset-workflow/R/query.R', c(damaged, 'values'),
        paste0(dataset, '-changed-parquet.log'), expected_success = FALSE)
    text <- paste(readLines(result$stderr, warn = FALSE), collapse = '\n')
    stopifnot(result$status != 0, grepl('CHANGED_PUBLICATION_FILE:', text, fixed = TRUE),
        sha(original) == before, sha(original_parquet) == parquet_before)
    negative <<- rbind(negative, data.frame(dataset, test = 'changed_parquet_query_guard',
        observed = paste('query rejected; exit', result$status), expected = 'CHANGED_PUBLICATION_FILE', passed = TRUE))
}
main <- function() {
    required <- if (mode == 'workflow') c('amadeus', 'terra', 'ncdf4', 'sf', 'xml2', 'jsonlite', 'jsonvalidate', 'digest', 'DBI', 'duckdb') else
        if (mode == 'prepare') 'jsonlite' else c('jsonlite', 'digest', 'DBI', 'duckdb')
    stage('dependency check', function() {
        available <- vapply(required, function(n) withCallingHandlers(requireNamespace(n, quietly = TRUE),
            warning = function(w) { say('DEPENDENCY WARNING: ', conditionMessage(w)); invokeRestart('muffleWarning') },
            message = function(m) { cat(conditionMessage(m), file = file.path(out, 'dependency-messages.log'), append = TRUE); invokeRestart('muffleMessage') }), logical(1))
        versions <<- data.frame(package = required, available,
            version = vapply(required, function(n) if (available[[n]]) as.character(packageVersion(n)) else NA_character_, ''),
            path = vapply(required, function(n) if (available[[n]]) find.package(n) else NA_character_, ''))
        csv(versions, 'package-versions.csv')
        if (!all(available)) stop('MISSING_PACKAGES: ', paste(required[!available], collapse = ', '), call. = FALSE)
    })
    if (mode == 'prepare') {
        dataset <- args[2]
        request <- jsonlite::read_json(file.path(root, 'integration/dataset-workflow/examples', paste0(dataset, '.json')))
        request$variables <- list(if (dataset == 'gridmet') 'pr' else 'ppt')
        jsonlite::write_json(request, file.path(out, 'request.json'), auto_unbox = TRUE, pretty = TRUE)
        stopifnot(file.copy(file.path(root, 'integration/dataset-workflow/examples/sites.csv'), file.path(out, 'sites.csv')))
        columns <- c('dataset', 'variable', 'date', 'path', 'sha256',
            if (dataset == 'prism') c('metadata_xml', 'metadata_sha256', 'receipt', 'receipt_sha256'))
        index <- setNames(as.data.frame(replicate(length(columns), character(), simplify = FALSE)), columns)
        write.csv(index, file.path(out, 'source-index.csv'), row.names = FALSE)
        jsonlite::write_json(list(ordinary_request = 'request.json', source_index = 'source-index.csv'),
            file.path(out, 'workflow.json'), auto_unbox = TRUE, pretty = TRUE)
        writeLines(c('Native test workspace', '',
            'request.json selects one precipitation variable for two sites on 2025-02-05.',
            'source-index.csv has headers only: populate it with actual accessible sources and SHA256 identities.',
            'PRISM requires the paired provider XML; receipt columns are optional when no acquisition receipt is supplied.',
            'No sources have been downloaded, registered or accepted by preparation.',
            'Use the User Testing Guide source-index recipe, then run user_test.R workflow with workflow.json.'), file.path(out, 'WORKSPACE.md'))
        say('WORKSPACE PREPARED: ', out, '; source-index.csv still needs real source entries')
        return(invisible(NULL))
    }
    if (mode == 'saved') {
        stage('saved publication replay', function() invoke('tools/replay_saved.R', file.path(out, 'saved'), 'saved-replay.log'))
        summary <<- read.csv(file.path(out, 'saved/replay-summary.csv'))
        stopifnot(nrow(summary) == 2L, setequal(summary$dataset, c('gridmet', 'prism')))
        for (dataset in summary$dataset) stage(paste(dataset, 'rejection demonstrations'), function()
            reject_on_copies(dataset, file.path(out, 'saved', dataset, 'ordinary')))
        checkpoints <<- data.frame(checkpoint = c('1. Build/pin', '2. Request/source/native execution',
            '3. Post-calculation acceptance', '4. Publication verification/query'),
            status = c('reused evidence', 'not exercised', 'reused evidence', 'passed'),
            detail = c('Pinned current inputs checked by replay; no new LinkML build', 'No new acquisition, processing or calculation',
                'Saved acceptance verified; 20 ordinary and 37 heat positive SQL rules rerun per dataset', 'Owned artifacts guarded and saved databases queried'))
    } else {
        config <- stage('configuration check', function() normalizePath(args[2], mustWork = TRUE))
        stage('native dataset workflow', function() invoke('integration/dataset-workflow/R/run_workflow.R',
            c(config, file.path(out, 'workflow')), 'workflow.log'))
        receipt <- jsonlite::read_json(file.path(out, 'workflow/workflow-receipt.json'))
        stopifnot(isTRUE(receipt$completed), isTRUE(receipt$technical_accepted))
        ordinary <- file.path(out, 'workflow', receipt$children$ordinary$path)
        stage('guarded ordinary queries', function() {
            invoke('integration/dataset-workflow/R/query.R', c(ordinary, 'values'), 'ordinary-query.csv')
            stopifnot(file.copy(file.path(out, 'workflow/ordinary-lineage.csv'), file.path(out, 'ordinary-lineage-query.csv')))
        })
        stage('rejection demonstrations', function() reject_on_copies(receipt$dataset, ordinary))
        summary <<- data.frame(dataset = receipt$dataset, ordinary_records = nrow(read.csv(file.path(out, 'ordinary-query.csv'))),
            heat_selected = !is.null(receipt$children$heat), comparison_results = NA_integer_, percentile_results = NA_integer_, technical_accepted = TRUE)
        if (!is.null(receipt$children$heat)) stage('guarded heat queries', function() {
            heat <- file.path(out, 'workflow', receipt$children$heat$path)
            invoke('integration/R/query_store.R', c(heat, 'query-original-comparisons'), 'comparisons-query.csv')
            invoke('integration/R/query_store.R', c(heat, 'query-results'), 'percentiles-query.csv')
            summary$comparison_results <<- nrow(read.csv(file.path(out, 'comparisons-query.csv')))
            summary$percentile_results <<- nrow(read.csv(file.path(out, 'percentiles-query.csv')))
        })
        checkpoints <<- data.frame(checkpoint = c('1. Build/pin', '2. Request/source/native execution',
            '3. Post-calculation acceptance', '4. Publication verification/query'),
            status = c('reused evidence', 'passed', 'passed', 'passed'),
            detail = c('Pinned generated artifacts consumed; no new LinkML build', 'Native process/calculate observed; source acquisition history retains its declared scope',
                'Current instance and storage boundary accepted; optional heat depends on config', 'Accepted publication queried through its guards'))
    }
}
tryCatch({main(); completed <- TRUE}, error = function(e) {failure <<- conditionMessage(e); say('USER TEST FAILED: ', failure)})
environment <- capture.output(sessionInfo())
if (mode == 'workflow' && 'sf' %in% loadedNamespaces())
    environment <- c(environment, '', 'sf external libraries:', capture.output(sf::sf_extSoftVersion()))
if (mode == 'workflow' && 'terra' %in% loadedNamespaces())
    environment <- c(environment, '', 'terra external libraries:', capture.output(terra::gdal(lib = 'all')))
writeLines(environment, file.path(out, 'environment.txt'))
csv(stages, 'stage-results.csv')
csv(checkpoints, 'checkpoint-results.csv')
csv(negative, 'rejection-results.csv')
if (!is.null(summary)) csv(summary, 'test-summary.csv')
scope <- if (mode == 'prepare') 'Workspace preparation only; no execution evidence' else
    if (mode == 'saved') 'Saved integrity/query/rule evidence and isolated rejection demonstrations; no native execution or new derivation' else
        'Native ordinary workflow and optional heat derivation using the declared input configuration'
if (requireNamespace('jsonlite', quietly = TRUE)) {
    report <- list(completed = completed, mode = mode, tester_id = tester, started_utc = started, finished_utc = now(),
        failed_stage = if (!completed) current else NULL, error = failure, scope = scope,
        command_arguments = unname(as.list(args)), working_directory = getwd(),
        repository = identity(), independent_user_testing_established_automatically = FALSE,
        scientific_approved = FALSE, production_approved = FALSE)
    if (requireNamespace('digest', quietly = TRUE)) {
        report$runtime_contract_sha256 <- sha(file.path(root, 'integration/dataset-workflow/runtime-contract.json'))
        report$packet_manifest_sha256 <- sha(file.path(root, 'packet-manifest.json'))
        report$testing_helper_sha256 <- sha(script)
        if (mode == 'workflow' && file.exists(args[2])) report$config_sha256 <- sha(args[2])
    }
    jsonlite::write_json(report, file.path(out, 'user-test-receipt.json'), auto_unbox = TRUE, pretty = TRUE, null = 'null')
}
writeLines(c('# User test results', '', paste('Status:', if (completed) 'PASS' else 'FAIL'),
    paste('Mode:', mode), paste('Scope:', scope), paste('Tester:', tester),
    if (!completed) paste('Failure:', failure), '',
    'Open stage-results.csv, checkpoint-results.csv and package-versions.csv.',
    if (mode != 'prepare') 'Open test-summary.csv when present, rejection-results.csv, and the stage logs.',
    'A passed rejection test means the isolated invalid condition was detected.',
    'negative-cases/ contains deliberately modified copies, not accepted outputs.',
    'SQL-rule rejection demonstrates the named rule; it does not rerun the full writer acceptance gate.',
    'user-test-report.tar.gz contains selected diagnostics when archive creation is available; review before sharing.',
    'Automated tests do not establish tester independence or scientific approval.'), file.path(out, 'USER-TEST-RESULTS.md'))
bundle_report <- function() {
    previous <- getwd()
    on.exit(setwd(previous), add = TRUE)
    setwd(out)
    files <- c('USER-TEST-RESULTS.md', 'user-test-receipt.json', 'environment.txt', 'package-versions.csv',
        'stage-results.csv', 'checkpoint-results.csv', 'rejection-results.csv', 'test-summary.csv', 'run.log', 'dependency-messages.log',
        list.files('.', pattern = '\\.log$', full.names = FALSE),
        file.path('workflow', c('workflow-receipt.json', 'ordinary.log', 'ordinary.log.stderr.log', 'heat.log', 'heat.log.stderr.log')))
    files <- unique(files[file.exists(files)])
    withCallingHandlers(utils::tar('user-test-report.tar.gz', files = files, compression = 'gzip', tar = 'internal'),
        warning = function(w) if (grepl('invalid (uid|gid) value replaced', conditionMessage(w))) invokeRestart('muffleWarning'))
}
tryCatch(bundle_report(), error = function(e) say('REPORT ARCHIVE UNAVAILABLE: ', conditionMessage(e)))
if (!completed) quit(save = 'no', status = 1L)
say(if (mode == 'prepare') 'USER TEST WORKSPACE READY: ' else 'USER TEST PASS: ', out)
