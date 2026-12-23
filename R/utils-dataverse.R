################################################################################
# Shared Harvard Dataverse PM2.5 helpers.
################################################################################

download_dataverse <- function(
  doi, directory_to_save, acknowledgement, files, download,
  dataverse_token_file, hash, show_progress, max_tries, rate_limit
) {
  download_permit(acknowledgement)
  checkmate::assert_string(directory_to_save, min.chars = 1L)
  checkmate::assert_flag(download)
  checkmate::assert_character(files, min.len = 1L, any.missing = FALSE,
                              unique = TRUE, null.ok = TRUE)
  if (download && is.null(files)) {
    stop("Use the preview to select the Dataverse file paths to download.")
  }
  checkmate::assert_file_exists(dataverse_token_file, access = "r")
  token <- trimws(readLines(dataverse_token_file, n = 1L, warn = FALSE))
  checkmate::assert_string(token, min.chars = 1L)

  base <- "https://dataverse.harvard.edu"
  response <- httr2::request(paste0(base, "/api/datasets/:persistentId")) |>
    httr2::req_url_query(persistentId = paste0("doi:", doi)) |>
    httr2::req_headers(
      Accept = "application/json",
      `X-Dataverse-key` = token,
      .redact = "X-Dataverse-key"
    ) |>
    httr2::req_options(followlocation = FALSE) |>
    httr2::req_timeout(30) |>
    httr2::req_retry(max_tries = max_tries) |>
    httr2::req_perform()
  metadata <- tryCatch(
    httr2::resp_body_json(response),
    error = function(error) {
      stop(
        "Harvard Dataverse did not return JSON metadata for ", doi,
        " (HTTP ", httr2::resp_status(response), ").",
        call. = FALSE
      )
    }
  )
  entries <- metadata$data$latestVersion$files
  entries <- Filter(function(entry) !isTRUE(entry$restricted), entries)
  if (length(entries) == 0L) {
    stop("No public files found in Harvard Dataverse record ", doi, ".")
  }

  # Use original names to keep shapefile sidecars and restore ingested CSVs.
  paths <- vapply(entries, function(entry) {
    name <- entry$dataFile$originalFileName
    if (is.null(name)) {
      name <- entry$dataFile$filename
    }
    if (is.null(entry$directoryLabel) || !nzchar(entry$directoryLabel)) {
      return(name)
    }
    paste(entry$directoryLabel, name, sep = "/")
  }, character(1))
  ids <- vapply(entries, function(entry) entry$dataFile$id, numeric(1))
  if (!is.null(files)) {
    selected <- match(files, paths)
    if (anyNA(selected)) {
      stop("File paths not present in the Dataverse preview: ",
           paste(files[is.na(selected)], collapse = ", "))
    }
    ids <- ids[selected]
    paths <- paths[selected]
  }
  if (anyDuplicated(paths) ||
      any(grepl("^/|[:\\\\]|(^|/)\\.{1,2}(/|$)", paths))) {
    stop("Dataverse returned duplicate or invalid file paths.")
  }

  directory_to_save <- path.expand(directory_to_save)
  urls <- paste0(base, "/api/access/datafile/", ids, "?format=original")
  destinations <- file.path(directory_to_save, paths)
  if (!download) {
    preview <- download_preview(urls, destinations)
    preview$files <- paths
    return(invisible(preview))
  }

  directory_to_save <- normalizePath(download_setup_dir(directory_to_save))
  # The selected files are public. Keep the token on the metadata request.
  result <- download_run(
    urls = urls,
    destfiles = file.path(directory_to_save, paths),
    show_progress = show_progress,
    max_tries = max_tries,
    rate_limit = rate_limit
  )
  download_return(result, hash, directory_to_save)
}

read_dataverse_table <- function(path, columns = NULL) {
  checkmate::assert_file_exists(path, access = "r")
  if (grepl("\\.zip$", path, ignore.case = TRUE)) {
    members <- utils::unzip(path, list = TRUE)$Name
    member <- grep("\\.(csv|txt|tsv|tab|rds)$", members, ignore.case = TRUE,
                   value = TRUE)
    if (length(member) != 1L) {
      stop("Expected one prediction table in ZIP file ", basename(path), ".")
    }
    directory <- tempfile()
    dir.create(directory)
    on.exit(unlink(directory, recursive = TRUE), add = TRUE)
    path <- utils::unzip(
      path, files = member, exdir = directory, junkpaths = TRUE
    )
  }
  if (grepl("\\.rds$", path, ignore.case = TRUE)) {
    return(data.table::as.data.table(readRDS(path)))
  }
  data.table::fread(path, select = columns)
}

dataverse_dates <- function(date) {
  if (inherits(date, "Date")) {
    if (anyNA(date)) {
      stop("Dates must be valid ISO dates or YYYYMMDD/YYYYDDD codes.")
    }
    return(date)
  }
  text <- as.character(date)
  formats <- c(
    "^[0-9]{4}-[0-9]{2}-[0-9]{2}$" = "%Y-%m-%d",
    "^[0-9]{8}$" = "%Y%m%d",
    "^[0-9]{7}$" = "%Y%j"
  )
  dates <- as.Date(rep(NA_character_, length(text)))
  for (pattern in names(formats)) {
    matching <- grepl(pattern, text)
    dates[matching] <- as.Date(text[matching], format = formats[[pattern]])
  }
  if (anyNA(dates)) {
    stop("Dates must be valid ISO dates or YYYYMMDD/YYYYDDD codes.")
  }
  dates
}
