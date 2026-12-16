# General observations retain native units. Heat derivations are an optional separate extension.
ordinary_sha <- function(path) digest::digest(file = path, algo = 'sha256')
ordinary_json <- function(x, path) jsonlite::write_json(x, path, auto_unbox = TRUE,
    pretty = TRUE, null = 'null', digits = NA)
ordinary_fail <- function(ok, code) if (!isTRUE(ok)) stop(code, call. = FALSE)
ordinary_now <- function() format(Sys.time(), '%Y-%m-%dT%H:%M:%OS6Z', tz = 'UTC')
ordinary_validate <- function(x, schema) jsonvalidate::json_validate(
    as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = 'null', digits = NA)),
    schema, engine = 'ajv', error = TRUE, greedy = TRUE)
ordinary_pin <- function(root) {
    m <- jsonlite::read_json(file.path(root, 'dataset-workflow/runtime-contract.json'))
    for (f in names(m$files)) ordinary_fail(file.exists(file.path(root, f)) &&
        identical(ordinary_sha(file.path(root, f)), m$files[[f]]), paste0('CONTRACT_DRIFT:', f))
    invisible(m)
}
ordinary_safe <- function(run, relative) {
    ordinary_fail(!grepl('(^/|(^|/)\\.\\.(/|$))', relative), 'UNSAFE_ARTIFACT_PATH')
    p <- normalizePath(file.path(run, relative), mustWork = TRUE)
    ordinary_fail(startsWith(p, paste0(normalizePath(run), '/')), 'ARTIFACT_OUTSIDE_PUBLICATION')
    p
}
ordinary_manifest <- function(run) {
    paths <- list.files(run, recursive = TRUE, full.names = TRUE)
    paths <- paths[!dir.exists(paths)]
    setNames(lapply(paths, function(f) list(sha256 = ordinary_sha(f),
        bytes = as.numeric(file.info(f)$size))), substring(paths, nchar(normalizePath(run)) + 2L))
}
ordinary_frame <- function(records, names) {
    as.data.frame(setNames(lapply(names, function(n) vapply(records, function(x)
        if (is.null(x[[n]])) NA_character_ else as.character(x[[n]]), '')), names),
        stringsAsFactors = FALSE)
}
