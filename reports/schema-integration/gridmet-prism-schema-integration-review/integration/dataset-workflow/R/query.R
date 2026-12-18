a <- commandArgs(trailingOnly = TRUE)
script <- normalizePath(sub('^--file=', '', grep('^--file=', commandArgs(), value = TRUE)[1]))
source(file.path(dirname(script), 'common.R'))
ordinary_fail(length(a) == 2 && a[2] %in% c('values', 'lineage'), 'USAGE: query.R RUN_DIRECTORY values|lineage')
run <- normalizePath(a[1], mustWork = TRUE)
acceptance <- jsonlite::read_json(file.path(run, 'acceptance.json'))
manifest_path <- file.path(run, 'publication-manifest.json')
ordinary_fail(isTRUE(acceptance$technical_accepted) && ordinary_sha(manifest_path) == acceptance$manifest_sha256 &&
    ordinary_sha(file.path(run, 'schema-instance.json')) == acceptance$instance_sha256, 'PUBLICATION_IDENTITY')
m <- jsonlite::read_json(manifest_path)
required <- c('schema-instance.json', 'database/observations.duckdb', 'database-receipt.json',
    'parquet/observations.parquet', 'validation-results.json', 'contract/publication.schema.json',
    'contract/rules.json', 'contract/runtime-contract.json')
ordinary_fail(all(required %in% names(m$files)), 'INCOMPLETE_PUBLICATION')
for (f in names(m$files)) {
    path <- ordinary_safe(run, f)
    ordinary_fail(ordinary_sha(path) == m$files[[f]]$sha256 && file.info(path)$size == m$files[[f]]$bytes,
        paste0('CHANGED_PUBLICATION_FILE:', f))
}
dbpath <- file.path(run, 'database/observations.duckdb')
receipt <- jsonlite::read_json(file.path(run, 'database-receipt.json'))
ordinary_fail(!file.exists(paste0(dbpath, '.wal')) && isTRUE(receipt$technical_checks_passed) &&
    ordinary_sha(dbpath) == receipt$database_sha256, 'DATABASE_RECEIPT')
con <- DBI::dbConnect(duckdb::duckdb(), dbdir = dbpath, read_only = TRUE)
sql <- if (a[2] == 'values') 'SELECT * FROM observations ORDER BY variable,site_id,date' else
    'SELECT o.id,o.variable,o.site_id,o.date,o.value,o.unit,e.function_name,e.package_version,a.path source,a.sha256 source_sha256 FROM observations o JOIN events e ON o.producer_event=e.id JOIN assets a ON o.source_asset=a.id ORDER BY o.variable,o.site_id,o.date'
write.csv(DBI::dbGetQuery(con, sql), stdout(), row.names = FALSE)
DBI::dbDisconnect(con, shutdown = TRUE)
