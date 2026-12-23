################################################################################
# ACAG SatPM North American PM2.5 chemical composition.
################################################################################

#' Download ACAG North American PM2.5 composition
#'
#' Discover component NetCDF files in ACAG's public SatPM S3 catalog. Version
#' V6.NA.01 provides annual and monthly estimates for 2000–2023. The archived
#' V5.NA.04.02 release also provides biweekly estimates for 2000–2022.
#' @param variable character(1). Component code. One of `"SO4"`, `"NO3"`,
#'   `"NH4"`, `"OM"`, `"BC"`, `"DUST"`, `"SS"`, or `"PM25"` for total mass.
#' @param year integer. One or more prediction years to select.
#' @param resolution_temporal character(1). One of `"annual"`, `"monthly"`,
#'   or `"biweekly"` (V5 only).
#' @param version character(1). Either `"V6.NA.01"` (default) or
#'   `"V5.NA.04.02"`.
#' @param download logical(1). Download the selected NetCDF files when
#'   `TRUE`. The default (`FALSE`) previews matching catalog entries.
#' @inheritParams download_liu
#' @return An invisible download preview or summary, or a visible hash.
#' @author Insang Song
#' @seealso [process_acag()], [calculate_acag()],
#'   [Current SatPM release](https://www.satpm.org/v6-na-01),
#'   [Archived SatPM release](https://www.satpm.org/v5-na-04-02).
#' @examples
#' \dontrun{
#' download_acag("SO4", year = 2020L, directory_to_save = tempdir(),
#'               acknowledgement = TRUE)
#' }
#' @export
download_acag <- function(
  variable = "SO4",
  year,
  resolution_temporal = c("annual", "monthly", "biweekly"),
  version = c("V6.NA.01", "V5.NA.04.02"),
  directory_to_save = NULL,
  acknowledgement = FALSE,
  download = FALSE,
  hash = FALSE,
  show_progress = TRUE,
  max_tries = 3L,
  rate_limit = 2
) {
  download_permit(acknowledgement)
  checkmate::assert_string(directory_to_save, min.chars = 1L)
  checkmate::assert_flag(download)
  variable <- acag_component(variable)
  version <- match.arg(version)
  temporal <- match.arg(resolution_temporal)
  max_year <- if (version == "V6.NA.01") 2023L else 2022L
  checkmate::assert_integerish(year, lower = 2000L, upper = max_year,
                              any.missing = FALSE, min.len = 1L)
  frequency <- paste0(toupper(substr(temporal, 1L, 1L)), substring(temporal, 2L))
  if (version == "V6.NA.01") {
    if (temporal == "biweekly") {
      stop("Biweekly ACAG predictions are available in V5.NA.04.02.")
    }
    prefix <- paste0("V6NA01/CNN", variable, "/", frequency, "/")
  } else {
    prefix <- paste0(
      "archive/V5NA0402/GWR", variable, "/", frequency, "/NorthAmerica/"
    )
  }

  base <- "https://satpmdata.s3.us-east-1.amazonaws.com"
  response <- httr2::request(base) |>
    httr2::req_url_query(`list-type` = 2, prefix = prefix, delimiter = "/") |>
    httr2::req_timeout(30) |>
    httr2::req_retry(max_tries = max_tries) |>
    httr2::req_perform()
  catalog <- httr2::resp_body_xml(response)
  keys <- xml2::xml_text(xml2::xml_find_all(
    catalog, '//*[local-name()="Contents"]/*[local-name()="Key"]'
  ))
  keys <- keys[startsWith(keys, prefix) & grepl("\\.nc$", keys)]
  dates <- acag_period_starts(basename(keys))
  selected <- !is.na(dates) & as.integer(format(dates, "%Y")) %in% year
  if (!all(year %in% as.integer(format(dates[selected], "%Y")))) {
    stop("No ACAG NetCDF files matched one or more requested years.")
  }
  keys <- keys[selected][order(dates[selected])]
  urls <- paste0(base, "/", keys)
  directory_to_save <- path.expand(directory_to_save)
  if (!download) {
    return(invisible(download_preview(
      urls, file.path(directory_to_save, basename(keys))
    )))
  }
  directory_to_save <- download_setup_dir(directory_to_save)
  result <- download_run(
    urls = urls,
    destfiles = paste0(directory_to_save, basename(keys)),
    show_progress = show_progress,
    max_tries = max_tries,
    rate_limit = rate_limit
  )
  download_return(result, hash, directory_to_save)
}

#' Process ACAG North American PM2.5 composition
#'
#' Build a time-indexed WGS84 raster for a single component and release.
#' Supply files of one temporal resolution. Each layer is dated by the
#' start of its published averaging period.
#' @param path character. Paths to ACAG NetCDF files, or one directory
#'   containing the files.
#' @param extent numeric(4), SpatExtent, or NULL. Optional longitude/latitude
#'   extent, ordered xmin, xmax, ymin, ymax.
#' @inheritParams download_acag
#' @return A SpatRaster with concentrations in micrograms per cubic metre.
#' @author Insang Song
#' @seealso [download_acag()], [calculate_acag()]
#' @examples
#' \dontrun{
#' process_acag("./data/acag", variable = "SO4")
#' }
#' @export
process_acag <- function(path, variable = "SO4", extent = NULL) {
  checkmate::assert_character(path, any.missing = FALSE, min.len = 1L)
  variable <- acag_component(variable)
  if (length(path) == 1L && dir.exists(path)) {
    path <- list.files(path, pattern = "\\.nc$", full.names = TRUE, recursive = TRUE)
  }
  files <- basename(path)
  v6 <- grepl(paste0("^V6NA01\\.CNNPM25\\.", variable, "\\."), files)
  v5 <- grepl(paste0(
    "^V5NA04\\.02\\.Hybrid", variable,
    "(-", variable, ")?\\.NorthAmerica\\."
  ), files)
  selected <- v6 | v5
  if (!any(selected)) {
    stop("No ACAG NetCDF files found for component ", variable, ".")
  }
  path <- path[selected]
  files <- files[selected]
  dates <- acag_period_starts(files)
  if (anyNA(dates) || anyDuplicated(dates)) {
    stop("Select ACAG files with distinct, recognized averaging periods.")
  }
  if (any(v6[selected]) && any(v5[selected])) {
    stop("Select files from one ACAG release.")
  }
  sequence <- order(dates)
  rasters <- lapply(path[sequence], function(file) {
    result <- terra::rast(file)
    if (terra::nlyr(result) != 1L) {
      stop("Expected one ACAG raster layer in ", basename(file), ".")
    }
    # The provider specifies WGS84 for both releases.
    terra::crs(result) <- "EPSG:4326"
    if (!is.null(extent)) {
      result <- terra::crop(result, terra::ext(extent))
    }
    result
  })
  result <- do.call(c, rasters)
  dates <- dates[sequence]
  names(result) <- paste0(tolower(variable), "_", format(dates, "%Y%m%d"))
  terra::time(result) <- dates
  result
}

#' Calculate ACAG PM2.5 composition covariates
#'
#' Extract component concentrations at points, polygons, and circular buffers.
#' @param from SpatRaster. Output of [process_acag()].
#' @inheritParams calculate_xis
#' @return A data.frame, sf, or SpatVector containing location IDs, time, and
#'   component concentrations in micrograms per cubic metre.
#' @author Insang Song
#' @seealso [process_acag()], [calculate_covariates()]
#' @examples
#' \dontrun{
#' calculate_acag(from, data.frame(site_id = "a", lon = -122, lat = 38))
#' }
#' @export
calculate_acag <- function(
  from, locs, locs_id = "site_id", radius = 0, fun = "mean",
  weights = NULL, .by_time = NULL, geom = FALSE, max_cells = 1e8, ...
) {
  check_unsupported_by(..., .call = sys.call())
  calculate_pm25_raster(
    "acag", from, locs, locs_id, radius, fun, weights, .by_time, geom, max_cells
  )
}

acag_component <- function(variable) {
  checkmate::assert_string(variable)
  match.arg(toupper(variable), c("SO4", "NO3", "NH4", "OM", "BC", "DUST", "SS", "PM25"))
}

acag_period_starts <- function(files) {
  starts <- as.Date(rep(NA_character_, length(files)))
  v6 <- grepl("\\.[0-9]{6}-[0-9]{6}\\.nc$", files)
  starts[v6] <- as.Date(
    paste0(sub("^.*\\.([0-9]{6})-[0-9]{6}\\.nc$", "\\1", files[v6]), "01"),
    format = "%Y%m%d"
  )
  v5_daily_codes <- grepl("\\.[0-9]{7}-[0-9]{7}\\.nc$", files)
  starts[v5_daily_codes] <- as.Date(
    sub("^.*\\.([0-9]{7})-[0-9]{7}\\.nc$", "\\1", files[v5_daily_codes]),
    format = "%Y%j"
  )
  v5_monthly <- grepl("\\.[0-9]{4}-[0-9]{4}-[A-Z]{3}\\.nc$", files)
  if (any(v5_monthly)) {
    period <- sub(
      "^.*\\.[0-9]{4}-([0-9]{4}-[A-Z]{3})\\.nc$", "\\1", files[v5_monthly]
    )
    month <- match(sub("^.*-", "", period), toupper(month.abb))
    starts[v5_monthly] <- as.Date(sprintf("%s-%02d-01", substr(period, 1L, 4L), month))
  }
  starts
}
