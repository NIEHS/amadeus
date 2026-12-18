# Shared dataset-independent point-observation acceptance. Native units are preserved.
ordinary_store <- function(run, root) {
    ordinary_pin(root)
    ordinary_fail(!file.exists(file.path(run, 'acceptance.json')) &&
        !dir.exists(file.path(run, 'database')), 'FRESH_STAGING_REQUIRED')
    instance <- file.path(run, 'schema-instance.json'); doc <- jsonlite::read_json(instance)
    ordinary_validate(doc, file.path(root, 'dataset-workflow/contracts/publication.schema.json'))
    ordinary_validate(doc$request, file.path(root, 'dataset-workflow/contracts/request.schema.json'))
    ordinary_fail(doc$runtime_contract_sha256 == ordinary_sha(file.path(root, 'dataset-workflow/runtime-contract.json')), 'PUBLICATION_CONTRACT_BINDING')
    profiles <- jsonlite::read_json(file.path(root, 'dataset-workflow/profiles.json'))
    keys <- paste(doc$request$dataset, unlist(doc$request$variables), sep = ':')
    ordinary_fail(length(keys) > 0 && !anyDuplicated(keys) && all(keys %in% names(profiles)), 'PROFILE_NOT_IMPLEMENTED')
    locations <- ordinary_frame(doc$locations, c('site_id', 'lon', 'lat'))
    ordinary_fail(nrow(locations) > 0 && !anyDuplicated(locations$site_id) && !anyNA(locations) &&
        all(nzchar(locations$site_id)) && all(is.finite(as.numeric(locations$lon))) &&
        all(is.finite(as.numeric(locations$lat))) && all(abs(as.numeric(locations$lon)) <= 180) &&
        all(abs(as.numeric(locations$lat)) <= 90), 'PUBLICATION_SITES_INVALID')
    for (key in keys) {
        p <- profiles[[key]]
        catalog <- jsonlite::read_json(file.path(root, p$catalog))
        jsonvalidate::json_validate(file.path(root, p$catalog), file.path(root, 'catalog/catalog.schema.json'), engine = 'ajv', error = TRUE)
        v <- Filter(function(v) v$id == p$product_variable, catalog$product_variables)
        ordinary_fail(length(v) == 1 && v[[1]]$canonical_variable == p$canonical_variable &&
            v[[1]]$native_units_ucum == p$unit && v[[1]]$native_name == p$native_name, 'CATALOG_PROFILE_BINDING')
    }
    assets <- ordinary_frame(doc$assets, c('id', 'path', 'scope', 'sha256', 'bytes', 'producer_event'))
    ordinary_fail(!anyDuplicated(assets$id), 'DUPLICATE_ASSET')
    for (asset in doc$assets) {
        ordinary_fail(asset$scope %in% c('publication_relative', 'external_source'), 'ASSET_SCOPE')
        path <- if (asset$scope == 'publication_relative') ordinary_safe(run, asset$path) else normalizePath(asset$path, mustWork = TRUE)
        ordinary_fail(ordinary_sha(path) == asset$sha256 && file.info(path)$size == asset$bytes, 'ASSET_IDENTITY')
    }
    obs <- ordinary_frame(doc$observations, c('id', 'dataset', 'variable', 'product_variable', 'canonical_variable',
        'site_id', 'lon', 'lat', 'date', 'valid_time_start', 'valid_time_end', 'unit', 'value', 'source_asset', 'calculated_asset', 'producer_event'))
    ordinary_fail(nrow(obs) > 0 && !anyNA(obs), 'OBSERVATIONS_REQUIRED')
    # Bind published observations to the actual saved ordinary outputs; metadata alone is insufficient.
    raw <- list(); controls <- list()
    for (asset in doc$assets) if (asset$scope == 'publication_relative' && grepl('-ordinary.csv$', asset$path)) {
        f <- read.csv(ordinary_safe(run, asset$path), stringsAsFactors = FALSE)
        columns <- setdiff(names(f), c('site_id', 'time', 'geometry'))
        ordinary_fail(length(columns) == 1 && 'site_id' %in% names(f), 'ORDINARY_ASSET_SHAPE')
        raw[[length(raw) + 1L]] <- data.frame(asset = asset$id, site_id = f$site_id, native_value = f[[columns]])
    }
    for (asset in doc$assets) if (asset$scope == 'publication_relative' && grepl('-control.csv$', asset$path)) {
        f <- read.csv(ordinary_safe(run, asset$path), stringsAsFactors = FALSE)
        # Each control file shares the exact native output stem.
        ordinary_path <- sub('-control.csv$', '-ordinary.csv', asset$path)
        native <- Filter(function(x) x$path == ordinary_path && x$scope == 'publication_relative', doc$assets)
        ordinary_fail(length(native) == 1, 'CONTROL_ASSET_BINDING')
        controls[[length(controls) + 1L]] <- data.frame(asset = native[[1]]$id, site_id = f$site_id,
            date = f$date, value = f$value, control_value = f$control_value)
    }
    ordinary_fail(length(raw) > 0 && length(controls) == length(raw), 'NATIVE_EVIDENCE_REQUIRED')
    for (event in doc$events) for (t in c('started_utc', 'finished_utc'))
        ordinary_fail(grepl('Z$', event[[t]]), 'CANONICAL_UTC_REQUIRED')
    ordinary_fail(all(grepl('Z$', obs$valid_time_start)) && all(grepl('Z$', obs$valid_time_end)), 'CANONICAL_UTC_REQUIRED')
    dates <- seq(as.Date(doc$request$start_date), as.Date(doc$request$end_date), by = 'day')
    expected <- expand.grid(dataset = doc$request$dataset, variable = unlist(doc$request$variables),
        site_id = locations$site_id, date = as.character(dates), stringsAsFactors = FALSE)
    pframe <- ordinary_frame(profiles[keys], c('dataset', 'variable', 'product_variable', 'canonical_variable',
        'unit', 'label_offset_seconds', 'duration_seconds'))
    events <- ordinary_frame(doc$events, c('id', 'role', 'function_name', 'package_version', 'function_sha256',
        'started_utc', 'finished_utc', 'output_asset', 'arguments_json', 'capture_scope'))
    links <- function(field, column) {
        rows <- lapply(doc$events, function(e) {
            values <- unlist(e[[field]])
            if (!length(values)) return(NULL)
            setNames(data.frame(event = e$id, value = values), c('event', column))
        })
        if (all(vapply(rows, is.null, TRUE))) return(setNames(data.frame(character(), character()), c('event', column)))
        do.call(rbind, rows)
    }
    dir.create(file.path(run, 'database')); dir.create(file.path(run, 'parquet'))
    dbpath <- file.path(run, 'database/observations.duckdb')
    con <- DBI::dbConnect(duckdb::duckdb(), dbdir = dbpath)
    on.exit(if (!is.null(con)) DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
    for (name in c('expected', 'locations', 'assets', 'events')) DBI::dbWriteTable(con, name, get(name))
    DBI::dbWriteTable(con, 'policy', pframe)
    DBI::dbWriteTable(con, 'event_inputs', links('inputs', 'asset'))
    DBI::dbWriteTable(con, 'upstream', links('upstream', 'parent'))
    DBI::dbWriteTable(con, 'native', do.call(rbind, raw))
    DBI::dbWriteTable(con, 'controls', do.call(rbind, controls))
    DBI::dbWriteTable(con, 'incoming', obs)
    DBI::dbExecute(con, paste0('CREATE TABLE observations AS SELECT id,dataset,variable,product_variable,canonical_variable,',
        'site_id,CAST(lon AS DOUBLE) lon,CAST(lat AS DOUBLE) lat,CAST(date AS DATE) date,',
        'CAST(valid_time_start AS TIMESTAMP) valid_time_start,CAST(valid_time_end AS TIMESTAMP) valid_time_end,',
        'unit,CAST(value AS DOUBLE) AS "value",source_asset,calculated_asset,producer_event FROM incoming'))
    DBI::dbExecute(con, 'DROP TABLE incoming')
    rules <- jsonlite::read_json(file.path(root, 'dataset-workflow/contracts/rules.json'))
    report <- list()
    check_rules <- function(phase) {
        for (name in names(rules)) {
            bad <- DBI::dbGetQuery(con, rules[[name]])[[1]][1]
            ordinary_fail(!is.na(bad) && bad == 0, paste0('SEMANTIC_RULE:', name))
            report[[length(report) + 1L]] <<- list(phase = phase, rule = name, violations = bad, passed = TRUE)
        }
    }
    check_rules('staging')
    # Copy every persisted table, including lineage and validation context, to typed Parquet.
    for (table in DBI::dbListTables(con)) {
        quote <- as.character(DBI::dbQuoteIdentifier(con, table))
        path <- as.character(DBI::dbQuoteString(con, file.path(run, 'parquet', paste0(table, '.parquet'))))
        DBI::dbExecute(con, paste('COPY', quote, 'TO', path, '(FORMAT PARQUET)'))
        for (sql in c(paste('SELECT * FROM', quote, 'EXCEPT ALL SELECT * FROM read_parquet(', path, ')'),
                      paste('SELECT * FROM read_parquet(', path, ') EXCEPT ALL SELECT * FROM', quote)))
            ordinary_fail(nrow(DBI::dbGetQuery(con, sql)) == 0, 'PARQUET_READBACK_MISMATCH')
        DBI::dbExecute(con, paste('DELETE FROM', quote))
        DBI::dbExecute(con, paste('INSERT INTO', quote, 'SELECT * FROM read_parquet(', path, ')'))
    }
    DBI::dbExecute(con, 'CHECKPOINT'); DBI::dbDisconnect(con, shutdown = TRUE); con <- NULL
    con <- DBI::dbConnect(duckdb::duckdb(), dbdir = dbpath, read_only = TRUE)
    check_rules('persistent_reopen')
    write.csv(DBI::dbGetQuery(con, 'SELECT * FROM observations ORDER BY variable,site_id,date'),
        file.path(run, 'ordinary-values.csv'), row.names = FALSE)
    DBI::dbDisconnect(con, shutdown = TRUE); con <- NULL
    ordinary_json(report, file.path(run, 'validation-results.json'))
    dir.create(file.path(run, 'contract'))
    for (f in c('publication.schema.json', 'request.schema.json', 'rules.json'))
        file.copy(file.path(root, 'dataset-workflow/contracts', f), file.path(run, 'contract', f))
    file.copy(file.path(root, 'dataset-workflow/runtime-contract.json'), file.path(run, 'contract/runtime-contract.json'))
    ordinary_json(list(technical_checks_passed = TRUE, records = nrow(obs), named_sql_rules = length(rules),
        parquet_readback = TRUE, persistent_reopen = TRUE, database_sha256 = ordinary_sha(dbpath),
        metrics_required = FALSE, scientific_approved = FALSE, production_approved = FALSE),
        file.path(run, 'database-receipt.json'))
    ordinary_json(list(files = ordinary_manifest(run), scope = 'Owned ordinary-output publication; external source bytes remain explicit'),
        file.path(run, 'publication-manifest.json'))
    ordinary_json(list(technical_accepted = TRUE, instance_sha256 = ordinary_sha(instance),
        manifest_sha256 = ordinary_sha(file.path(run, 'publication-manifest.json')),
        scientific_approved = FALSE, production_approved = FALSE), file.path(run, 'acceptance.json'))
    invisible(TRUE)
}
