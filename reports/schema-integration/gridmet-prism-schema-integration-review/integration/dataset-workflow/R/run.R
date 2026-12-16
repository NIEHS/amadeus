# Native ordinary-output route: no metric or temperature conversion is required.
a <- commandArgs(trailingOnly = TRUE)
script <- normalizePath(sub('^--file=', '', grep('^--file=', commandArgs(), value = TRUE)[1]))
root <- dirname(dirname(dirname(script)))
source(file.path(root, 'dataset-workflow/R/common.R'))
Sys.setenv(TZ = 'UTC')
run <- NULL
main <- function() {
    ordinary_fail(length(a) == 3L, 'USAGE: run.R REQUEST_JSON SOURCE_INDEX_CSV NEW_OUTPUT_DIRECTORY')
    for (n in c('amadeus', 'terra', 'ncdf4', 'sf', 'xml2', 'jsonlite', 'jsonvalidate', 'digest', 'DBI', 'duckdb'))
        ordinary_fail(requireNamespace(n, quietly = TRUE), paste0('MISSING_DEPENDENCY:', n))
    ordinary_pin(root)
    request_path <- normalizePath(a[1], mustWork = TRUE)
    request <- jsonlite::read_json(request_path)
    ordinary_validate(request, file.path(root, 'dataset-workflow/contracts/request.schema.json'))
    variables <- unlist(request$variables)
    dates <- seq(as.Date(request$start_date), as.Date(request$end_date), by = 'day')
    ordinary_fail(length(dates) > 0 && !anyDuplicated(variables) && length(variables) > 0, 'REQUEST_SELECTION_INVALID')
    profiles <- jsonlite::read_json(file.path(root, 'dataset-workflow/profiles.json'))
    keys <- paste(request$dataset, variables, sep = ':')
    ordinary_fail(all(keys %in% names(profiles)), 'PROFILE_NOT_IMPLEMENTED')
    sites <- read.csv(file.path(dirname(request_path), request$sites_csv), stringsAsFactors = FALSE)
    ordinary_fail(all(c('site_id', 'lon', 'lat') %in% names(sites)) && nrow(sites) > 0, 'SITES_REQUIRED')
    sites <- sites[, c('site_id', 'lon', 'lat')]; sites$site_id <- as.character(sites$site_id)
    ordinary_fail(!anyNA(sites) && !anyDuplicated(sites$site_id) && all(nzchar(sites$site_id)) &&
        all(is.finite(sites$lon)) && all(is.finite(sites$lat)) && all(abs(sites$lon) <= 180) &&
        all(abs(sites$lat) <= 90), 'SITES_INVALID')
    index_path <- normalizePath(a[2], mustWork = TRUE)
    index <- read.csv(index_path, stringsAsFactors = FALSE)
    ordinary_fail(all(c('dataset', 'variable', 'date', 'path', 'sha256') %in% names(index)), 'SOURCE_INDEX_COLUMNS')
    selected <- list()
    for (variable in variables) for (day in as.character(dates)) {
        row <- index[index$dataset == request$dataset & index$variable == variable & index$date == day, , drop = FALSE]
        ordinary_fail(nrow(row) == 1, 'SOURCE_SELECTION_NOT_UNIQUE')
        if (!grepl('^/', row$path)) row$path <- file.path(dirname(index_path), row$path)
        row$path <- normalizePath(row$path, mustWork = TRUE)
        ordinary_fail(ordinary_sha(row$path) == row$sha256, 'SOURCE_IDENTITY_MISMATCH')
        selected[[length(selected) + 1L]] <- row
    }
    ordinary_fail(!file.exists(a[3]), 'OUTPUT_ALREADY_EXISTS')
    dir.create(a[3], recursive = TRUE); run <<- normalizePath(a[3]); dir.create(file.path(run, 'science'))
    doc <- list(schema_version = 'ordinary-dataset-publication-v1', request = request,
        locations = lapply(seq_len(nrow(sites)), function(i) as.list(sites[i, ])),
        observations = list(), events = list(), assets = list(),
        runtime_contract_sha256 = ordinary_sha(file.path(root, 'dataset-workflow/runtime-contract.json')))
    add_asset <- function(path, producer = 'registered_only', external = FALSE) {
        id <- paste0('asset:', length(doc$assets) + 1L)
        doc$assets[[length(doc$assets) + 1L]] <<- list(id = id,
            path = if (external) normalizePath(path) else substring(normalizePath(path), nchar(run) + 2),
            scope = if (external) 'external_source' else 'publication_relative',
            sha256 = ordinary_sha(path), bytes = as.numeric(file.info(path)$size), producer_event = producer)
        id
    }
    add_event <- function(id, role, name, begin, end, inputs, upstream, output, arguments) {
        doc$events[[length(doc$events) + 1L]] <<- list(id = id, role = role, function_name = name,
            package_version = as.character(packageVersion('amadeus')),
            function_sha256 = digest::digest(paste(deparse(getExportedValue('amadeus', name)), collapse = '\n'),
                                           algo = 'sha256', serialize = FALSE),
            started_utc = begin, finished_utc = end, inputs = unname(as.list(inputs)),
            upstream = unname(as.list(upstream)), output_asset = output,
            arguments_json = as.character(jsonlite::toJSON(arguments, auto_unbox = TRUE)),
            capture_scope = 'Observed successful native call; raster output hash identifies a metadata summary only; cached acquisition history not asserted')
    }
    for (row in selected) {
        profile <- profiles[[paste(request$dataset, row$variable, sep = ':')]]
        key <- paste(row$variable, row$date, sep = '-')
        source_id <- add_asset(row$path, external = TRUE)
        source_inputs <- source_id
        if (request$dataset == 'prism') {
            expected_name <- paste0('prism_', row$variable, '_us_25m_', gsub('-', '', row$date), '.nc')
            ordinary_fail(basename(row$path) == expected_name, 'SOURCE_ELEMENT_BINDING')
            ordinary_fail(all(c('metadata_xml', 'metadata_sha256') %in% names(row)), 'PRISM_METADATA_REQUIRED')
            ordinary_fail(file.exists(row$metadata_xml) && ordinary_sha(row$metadata_xml) == row$metadata_sha256, 'PRISM_METADATA_IDENTITY')
            ordinary_fail(basename(row$metadata_xml) == sub('\\.nc$', '.xml', expected_name), 'PRISM_METADATA_PAIR_BINDING')
            metadata <- xml2::read_xml(row$metadata_xml)
            expected_attribute <- c(ppt='daily total precipitation',tmin='daily minimum temperature',
                tmax='daily maximum temperature',tmean='daily mean temperature',tdmean='daily mean dew point temperature',
                vpdmin='daily minimum vapor pressure deficit',vpdmax='daily maximum vapor pressure deficit')
            label <- tolower(xml2::xml_text(xml2::xml_find_first(metadata, './/attrlabl')))
            ordinary_fail(startsWith(label, expected_attribute[[row$variable]]), 'SOURCE_ELEMENT_BINDING')
            ordinary_fail(xml2::xml_text(xml2::xml_find_first(metadata, './/begdate')) == gsub('-', '', row$date), 'PRISM_DATE_BINDING')
            ordinary_fail(xml2::xml_text(xml2::xml_find_first(metadata, './/attrunit')) %in%
                unlist(profile$source_unit_labels), 'PRISM_UNIT_BINDING')
            ordinary_fail(grepl('1200 UTC-1200 UTC', xml2::xml_text(metadata), fixed = TRUE), 'PRISM_INTERVAL_BINDING')
            source_inputs <- c(source_inputs, add_asset(row$metadata_xml, external = TRUE))
            # Retain source release info and acquisition evidence when supplied; never invent a download.
            info <- sub('\\.nc$', '.info.txt', row$path)
            if (file.exists(info)) source_inputs <- c(source_inputs, add_asset(info, external = TRUE))
            if ('receipt' %in% names(row) && !is.na(row$receipt) && nzchar(row$receipt)) {
                ordinary_fail('receipt_sha256' %in% names(row) && file.exists(row$receipt) &&
                    ordinary_sha(row$receipt) == row$receipt_sha256, 'ACQUISITION_RECEIPT_IDENTITY')
                acquisition <- jsonlite::read_json(row$receipt)
                ordinary_fail(acquisition$netcdf_sha256 == row$sha256 && acquisition$date == row$date &&
                    acquisition$arguments$element == row$variable, 'ACQUISITION_SOURCE_BINDING')
                source_inputs <- c(source_inputs, add_asset(row$receipt, external = TRUE))
            }
        }
        process_id <- paste0('process:', key); calculate_id <- paste0('calculate:', key)
        if (request$dataset == 'gridmet') {
            arguments <- list(path = dirname(row$path), variable = row$variable, date = rep(row$date, 2))
            process_name <- 'process_gridmet'; calculate_name <- 'calculate_gridmet'
        } else {
            arguments <- list(path = row$path, element = row$variable, time = gsub('-', '', row$date))
            process_name <- 'process_prism'; calculate_name <- 'calculate_prism'
        }
        # No extent override, patched reader, or change to ordinary scientific arguments.
        begin <- ordinary_now(); raster <- do.call(getExportedValue('amadeus', process_name), arguments); end <- ordinary_now()
        summary <- file.path(run, 'science', paste0(key, '-raster.json'))
        ordinary_json(list(rows = terra::nrow(raster), columns = terra::ncol(raster), layers = terra::nlyr(raster),
            crs = terra::crs(raster), scope = 'Metadata summary; not full raster content'), summary)
        processed <- add_asset(summary, process_id)
        add_event(process_id, 'process', process_name, begin, end, source_inputs, character(), processed, arguments)
        locs <- if (request$dataset == 'prism') sf::st_as_sf(sites, coords = c('lon', 'lat'), crs = 4326) else sites
        begin <- ordinary_now()
        values <- do.call(getExportedValue('amadeus', calculate_name), list(from = raster, locs = locs, locs_id = 'site_id'))
        end <- ordinary_now()
        columns <- setdiff(names(values), c('site_id', 'time', 'geometry'))
        ordinary_fail(length(columns) == 1 && nrow(values) == nrow(sites) &&
            setequal(as.character(values$site_id), sites$site_id), 'ORDINARY_OUTPUT_SHAPE')
        if ('time' %in% names(values)) ordinary_fail(all(as.Date(values$time, tz = 'UTC') == as.Date(row$date)), 'ORDINARY_OUTPUT_DATE')
        v <- as.numeric(values[[columns]][match(sites$site_id, as.character(values$site_id))])
        ordinary_fail(all(is.finite(v)), 'ORDINARY_OUTPUT_NONFINITE')
        # Read native source cells independently of the processed raster. ncdf4 decodes packing once.
        nc <- ncdf4::nc_open(row$path)
        control <- tryCatch({
            ordinary_fail(profile$native_name %in% names(nc$var), 'SOURCE_VARIABLE_BINDING')
            if (request$dataset == 'gridmet') ordinary_fail(as.character(ncdf4::ncatt_get(nc, profile$native_name, 'units')$value) %in%
                unlist(profile$source_unit_labels), 'SOURCE_UNIT_BINDING')
            points <- sf::st_as_sf(sites, coords = c('lon', 'lat'), crs = 4326)
            points <- sf::st_transform(points, terra::crs(raster)); xy <- sf::st_coordinates(points)
            dims <- vapply(nc$var[[profile$native_name]]$dim, function(x) x$name, '')
            ordinary_fail(identical(dims, if (request$dataset == 'gridmet') c('lon', 'lat', 'day') else c('lon', 'lat')), 'SOURCE_DIMENSION_BINDING')
            z <- vapply(seq_len(nrow(sites)), function(i) {
                ix <- which.min(abs(nc$dim$lon$vals - xy[i, 1])); iy <- which.min(abs(nc$dim$lat$vals - xy[i, 2]))
                ordinary_fail(abs(nc$dim$lon$vals[ix] - xy[i, 1]) <= abs(diff(nc$dim$lon$vals)[1])/2 + 1e-7 &&
                    abs(nc$dim$lat$vals[iy] - xy[i, 2]) <= abs(diff(nc$dim$lat$vals)[1])/2 + 1e-7, 'SOURCE_SPATIAL_COVERAGE')
                start <- c(ix, iy)
                if (request$dataset == 'gridmet') {
                    ds <- as.Date(nc$dim$day$vals, origin = sub('days since ([0-9-]+).*', '\\1', nc$dim$day$units))
                    k <- match(as.Date(row$date), ds); ordinary_fail(!is.na(k), 'SOURCE_DATE_COVERAGE'); start <- c(start, k)
                }
                as.numeric(ncdf4::ncvar_get(nc, profile$native_name, start = start, count = rep(1, length(start))))
            }, 0.0)
            ordinary_fail(all(is.finite(z)) && all(abs(v - z) < 1e-7), 'NATIVE_SOURCE_PARITY'); z
        }, finally = ncdf4::nc_close(nc))
        ordinary_fail(ordinary_sha(row$path) == row$sha256, 'SOURCE_CHANGED_DURING_EXECUTION')
        raw <- file.path(run, 'science', paste0(key, '-ordinary.csv')); write.csv(values, raw, row.names = FALSE)
        calculated <- add_asset(raw, calculate_id)
        add_event(calculate_id, 'calculate', calculate_name, begin, end, c(source_id, processed), process_id, calculated,
            list(locs_id = 'site_id', locations = sites, source = row$path))
        evidence <- file.path(run, 'science', paste0(key, '-control.csv'))
        write.csv(data.frame(site_id = sites$site_id, date = row$date, value = v, control_value = control), evidence, row.names = FALSE)
        add_asset(evidence)
        start <- as.POSIXct(paste(row$date, '00:00:00'), tz = 'UTC') + profile$label_offset_seconds
        for (i in seq_len(nrow(sites))) doc$observations[[length(doc$observations) + 1L]] <- list(
            id = paste(request$dataset, row$variable, sites$site_id[i], row$date, sep = ':'),
            dataset = request$dataset, variable = row$variable, product_variable = profile$product_variable,
            canonical_variable = profile$canonical_variable, site_id = sites$site_id[i], lon = sites$lon[i], lat = sites$lat[i],
            date = row$date, valid_time_start = format(start, '%Y-%m-%dT%H:%M:%SZ', tz = 'UTC'),
            valid_time_end = format(start + profile$duration_seconds, '%Y-%m-%dT%H:%M:%SZ', tz = 'UTC'),
            unit = profile$unit, value = v[i], source_asset = source_id, calculated_asset = calculated, producer_event = calculate_id)
    }
    ordinary_json(doc, file.path(run, 'schema-instance.json'))
    file.copy(index_path, file.path(run, 'source-index.csv'))
    ordinary_json(list(R = R.version.string, amadeus = as.character(packageVersion('amadeus')),
        package_path = find.package('amadeus'), source_mode = 'verified cache; no fresh downloads'), file.path(run, 'environment.json'))
    source(file.path(root, 'dataset-workflow/R/storage.R'))
    ordinary_store(run, root)
    cat('ORDINARY TECHNICAL PASS:', run, '\n')
}
tryCatch(main(), error = function(e) {
    if (!is.null(run)) ordinary_json(list(technical_accepted = FALSE, error = conditionMessage(e)), file.path(run, 'failure.json'))
    stop(conditionMessage(e), call. = FALSE)
})
