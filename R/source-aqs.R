################################################################################
# {amadeus} functions for US EPA Air Data Pre-Generated Data Files (AQS).
################################################################################

################################################################################
# {download} tier
################################################################################
#' Download air quality data
#' @description
#' The \code{download_aqs()} function accesses and downloads daily, hourly,
#' or annual Air Quality System (AQS) data from the U.S. Environmental
#' Protection Agency's (EPA) Pre-Generated Data Files.
#' @note AQS data does not require authentication.
#' AQS measurements are generally intended for use as dependent variables, so
#' the package supports download and processing for AQS but does not expose
#' AQS through `calculate_covariates()`.
#' @details Daily and hourly downloads contain data for the selected
#' `parameter_code`. Annual downloads use the
#' `annual_conc_by_monitor_<year>.zip` archives, which contain annual
#' concentration summaries by monitor for all AQS parameters;
#' `parameter_code` is ignored when selecting annual archives.
#'
#' Common AQS parameter codes include:
#' * `88101` — PM2.5 - Local Conditions
#' * `88502` — Acceptable PM2.5 AQI & Speciation Mass
#' * `81102` — PM10 Total 0-10um STP
#' * `44201` — Ozone
#' * `42602` — Nitrogen dioxide (NO2)
#' * `42401` — Sulfur dioxide (SO2)
#' * `42101` — Carbon monoxide
#'
#' This list is not exhaustive; for the full official table, see the linked EPA
#' AQS parameter code table.
#'
#' Downloaded and existing archives are extracted into the shared `data_files/`
#' directory. The CSV layout is then normalized, followed by optional archive
#' removal and hashing of the resulting data directory.
#' @param parameter_code integer(1). EPA pollutant parameter code for daily
#'   or hourly downloads. Ignored for annual archive selection because annual
#'   files include all parameters. See Details for a short list of common codes.
#' @param resolution_temporal character(1). One of `"daily"`, `"hourly"`, or
#'   `"annual"`. Default is `"daily"`.
#' @param year integer(1 or more). One year, two endpoints, or a non-empty
#'   vector of years. Every year from the minimum through the maximum is
#'   requested, including gaps: `c(2018, 2023)` requests `2018:2023`.
#'   Default is `c(2018, 2022)`. Missing and fractional years are rejected.
#' @param directory_to_save character(1). Parent directory. Archives are saved
#'   in `zip_files/` and extracted data in `data_files/`.
#' @param acknowledgement logical(1). Must be TRUE to proceed.
#' @param download logical(1). DEPRECATED. Downloads happen automatically.
#' @param remove_command logical(1). Deprecated, ignored.
#' @param unzip logical(1). Extract all planned ZIP archives, including existing
#'   archives, into `data_files/`. Default is `TRUE`; `FALSE` skips extraction
#'   and CSV layout normalization.
#' @param remove_zip logical(1). Remove archives and their `zip_files/`
#'   directory recursively, including remaining contents, after extraction and
#'   CSV layout normalization. Default is `FALSE`; requires `unzip = TRUE`.
#' @param show_progress logical(1). Show download progress (default TRUE)
#' @param hash logical(1). Return a combined MD5 hash of all files recursively
#'   under `data_files/`, including existing files. Default is `FALSE`; ignored
#'   when `download = FALSE`. With `unzip = FALSE`, hashing still uses
#'   `data_files/`, which may be empty or contain previously extracted data.
#' @param max_tries integer(1). Maximum retry attempts (default 20)
#' @param rate_limit numeric(1). Minimum seconds between requests (default 2)
#' @author Mariana Kassien, Insang Song, Mitchell Manware
#' @return With `download = FALSE`, an invisible preview list containing
#' `urls`, `destfiles`, and `n_files`. With `download = TRUE` and
#' `hash = FALSE`, an invisible summary from [download_run_method()] containing
#' `success`, `failed`, `skipped`, `failed_urls`, and `failed_files`. The two
#' failure vectors are `character(0)` when no downloads failed, including when
#' every file was skipped. With `download = TRUE` and `hash = TRUE`, a visible
#' character scalar containing the combined MD5 hash of `data_files/`.
#' @importFrom Rdpack reprompt
#' @seealso
#'   [EPA AQS Parameter Codes](
#'     https://aqs.epa.gov/aqsweb/documents/codetables/parameters.csv
#'   )
#' @references
#' \insertRef{data_usepa2023airdata}{amadeus}
#' @examples
#' \dontrun{
#' download_aqs(
#'   parameter_code = 88101,
#'   resolution_temporal = "daily",
#'   year = 2023,
#'   directory_to_save = tempdir(),
#'   acknowledgement = TRUE
#' )
#'
#' # Download annual concentration summaries for all AQS parameters.
#' download_aqs(
#'   resolution_temporal = "annual",
#'   year = 2023,
#'   directory_to_save = tempdir(),
#'   acknowledgement = TRUE
#' )
#' }
#' @export
download_aqs <- function(
  parameter_code = 88101,
  resolution_temporal = "daily",
  year = c(2018, 2022),
  directory_to_save = NULL,
  acknowledgement = FALSE,
  download = TRUE,
  remove_command = FALSE,
  unzip = TRUE,
  remove_zip = FALSE,
  show_progress = TRUE,
  hash = FALSE,
  max_tries = 20,
  rate_limit = 2
) {
  # ----------------------------------------------------------------------------
  # Check common arguments.
  download_check(
    dataset_name = "aqs",
    acknowledgement = acknowledgement,
    download = download,
    remove_command = remove_command,
    unzip = unzip,
    remove_zip = remove_zip,
    directory_to_save = directory_to_save,
    show_progress = show_progress,
    max_tries = max_tries,
    rate_limit = rate_limit,
    hash = hash
  )
  # ----------------------------------------------------------------------------
  # Check source-specific arguments.
  checkmate::assert_int(parameter_code, lower = 1L)
  checkmate::assert_choice(resolution_temporal, c("daily", "hourly", "annual"))
  # ----------------------------------------------------------------------------
  # Check `years` and generate sequence.
  int_years <- sequence_years(year)
  # ----------------------------------------------------------------------------
  # Generate zip and data file directories.
  chr_directories <- download_setup_dir(directory_to_save, zip = TRUE)
  chr_dir_to_download <- chr_directories[1]
  chr_dir_to_save <- chr_directories[2]
  # ----------------------------------------------------------------------------
  # Generate download URLs.
  chr_filemid <- if (resolution_temporal == "annual") {
    message(
      "Annual data contains all AQS parameters; `parameter_code`` is ignored."
    )
    "annual_conc_by_monitor"
  } else {
    paste0(resolution_temporal, "_", parameter_code)
  }
  chr_urls <- sprintf(
    paste(
      "https://aqs.epa.gov/aqsweb/airdata/",
      chr_filemid,
      "_%d.zip",
      sep = ""
    ),
    int_years
  )
  # ----------------------------------------------------------------------------
  # Generate download file names.
  chr_filenames <- sprintf(
    paste(
      chr_dir_to_download,
      "aqs_",
      chr_filemid,
      "_%d.zip",
      sep = ""
    ),
    int_years
  )
  # ----------------------------------------------------------------------------
  # Exit early if download = FALSE. !! INVESTIGATE FOR DEPRECATION. !!
  if (!isTRUE(download)) {
    return(invisible(download_preview(chr_urls, chr_filenames)))
  }
  # ----------------------------------------------------------------------------
  # Run download.
  download_result <- download_run_method(
    urls = chr_urls,
    destfiles = chr_filenames,
    token = NULL,
    show_progress = show_progress,
    max_tries = max_tries,
    rate_limit = rate_limit
  )
  # ----------------------------------------------------------------------------
  # Unzip downloaded .zip files.
  download_unzip(
    file_name = chr_filenames,
    directory_to_unzip = chr_dir_to_save,
    unzip = unzip
  )
  # ----------------------------------------------------------------------------
  # Flatten nested AQS CSV output.
  if (isTRUE(unzip)) {
    sapply(
      int_years,
      function(year_i) {
        download_normalize_aqs_unzip(
          directory_to_unzip = chr_dir_to_save,
          resolution_temporal = resolution_temporal,
          parameter_code = parameter_code,
          year = year_i
        )
      }
    )
  }
  # ----------------------------------------------------------------------------
  # Remove zip files.
  download_remove_zips(
    remove = remove_zip,
    download_name = chr_filenames
  )
  # ----------------------------------------------------------------------------
  # Return results or hash.
  download_return(download_result, hash, chr_dir_to_save)
}

################################################################################
#' Normalize AQS unzip layout
#' @description
#' Move files from an AQS archive's nested year directory into the main
#' `data_files` directory when the archive unpacks into a single folder.
#' @param directory_to_unzip character(1). Directory where files were unzipped.
#' @param resolution_temporal character(1). Temporal resolution used in the
#'   AQS archive name.
#' @param parameter_code integer(1). AQS parameter code used in the archive
#'   name.
#' @param year integer(1). Year represented by the archive.
#' @return NULL; normalizes the AQS data file layout in place
#' @keywords internal
#' @noRd
download_normalize_aqs_unzip <- function(
  directory_to_unzip,
  resolution_temporal,
  parameter_code,
  year
) {
  # ----------------------------------------------------------------------------
  # Locate the nested directory for this AQS year.
  nested_dir <- file.path(
    directory_to_unzip,
    sprintf("%s_%s_%s", resolution_temporal, parameter_code, year)
  )
  # ----------------------------------------------------------------------------
  # Skip years without a nested directory.
  if (!dir.exists(nested_dir)) {
    return(invisible(NULL))
  }
  # ----------------------------------------------------------------------------
  # List the immediate contents of the nested directory.
  nested_files <- list.files(
    nested_dir,
    full.names = TRUE,
    recursive = FALSE
  )
  # ----------------------------------------------------------------------------
  # Leave empty directories or further nested layouts unchanged.
  if (length(nested_files) == 0 || any(dir.exists(nested_files))) {
    return(invisible(NULL))
  }
  # ----------------------------------------------------------------------------
  # Move files into the main data directory.
  for (nested_file in nested_files) {
    # --------------------------------------------------------------------------
    # Move a nested file when its destination does not already exist.
    target_file <- file.path(directory_to_unzip, basename(nested_file))
    if (!file.exists(target_file)) {
      moved <- file.rename(nested_file, target_file)
      if (!isTRUE(moved)) {
        # nocov start
        stop(sprintf(
          "Failed to normalize AQS unzip layout for %s.",
          basename(nested_file)
        ))
        # nocov end
      }
    } else {
      # ------------------------------------------------------------------------
      # Keep the existing destination and remove this nested file.
      unlink(nested_file)
    }
  }
  # ----------------------------------------------------------------------------
  # Remove the flattened directory.
  unlink(nested_dir, recursive = TRUE)
  invisible(NULL)
}

################################################################################
# {process} tier
################################################################################
# nolint start
#' Process U.S. EPA AQS daily, hourly, or annual CSV data
#' @description
#' Import pre-generated daily, hourly, or annual AQS CSV files, filter records
#' by time and optionally parameter, and return measurement records or
#' extraction locations. Spatial outputs and coordinate columns use WGS84
#' (EPSG:4326).
#' @param path character. One directory containing CSV files, or one or more
#'   CSV file paths. Directory searches are not recursive. Each file is checked
#'   for the AQS columns required by the selected temporal resolution, mode,
#'   and `data_field` before files are combined.
#' @param date character(1 or 2). A single date or inclusive range endpoints
#'   in `"YYYY-MM-DD"` format. Endpoints may be supplied in either order.
#'   Daily and hourly filtering uses the date column selected by `tz`.
#'   Annual filtering uses `Year` and includes every calendar year covered by
#'   the date range. A partial-year range or single date selects whole annual
#'   summaries: `"2020-07-01"` selects records for 2020.
#' @param mode character(1). One of:
#'   * `"date-location"` (default): each retained site and coordinate
#'     combination at every requested date for daily data, all 24 hours of
#'     each date for hourly data, or every requested year for annual data.
#'     Annual expansion includes requested years without observations for a
#'     retained location. Measurement columns are omitted.
#'   * `"available-data"`: distinct retained measurement or summary records,
#'     including
#'     time, `data_field`, and measurement and quality-control metadata.
#'   * `"location"`: unique site and coordinate combinations, without time
#'     or measurement columns, after time and parameter filtering.
#' @param data_field character. Measurement column name(s), using the names
#'   produced by [utils::read.csv()], such as `"Arithmetic.Mean"`. Used only
#'   for `mode = "available-data"`. When omitted, defaults to
#'   `"Arithmetic.Mean"` for daily and annual data and `"Sample.Measurement"`
#'   for hourly data. An explicitly supplied value is used unchanged. Annual
#'   fields also include `"Arithmetic.Standard.Dev"` and `"X98th.Percentile"`.
#' @param return_format character(1). `"terra"` (default), `"sf"`, or
#'   `"data.table"`.
#' @param resolution_temporal character(1). `"daily"` (default), `"hourly"`,
#'   or `"annual"`. Must match the files being read and the resolution
#'   requested from [download_aqs()]. Annual files contain concentration
#'   summaries by monitor.
#' @param tz character(1). `"local"` (default) selects `Date.Local` and
#'   `Time.Local`; `"gmt"` selects `Date.GMT` and `Time.GMT` for hourly data.
#'   This selects existing CSV fields rather than converting timestamps.
#'   Daily data always use `Date.Local`; requesting `"gmt"` prints a message.
#'   Annual data use `Year`; `tz` has no effect on annual results.
#' @param parameter_code NULL or integer(1 or more). Optional EPA parameter
#'   codes to retain. Default `NULL` retains all parameters. Otherwise, supply
#'   a non-empty vector of positive whole numbers without missing values.
#'   Applies to all temporal resolutions and modes. Annual downloads contain
#'   all parameters; use this argument to select parameters during processing.
#' @param extent NULL, numeric(4), or SpatExtent. Optional spatial subset in
#'   WGS84, ordered as `c(xmin, xmax, ymin, ymax)`. Applied to `"terra"` and
#'   `"sf"` results. Ignored with a warning for `"data.table"` results.
#' @param ... Reserved arguments. Currently unused.
#' @details
#' Daily records are retained when `Sample.Duration` starts with `"24"` or,
#' when present, `Observation.Count` equals 24. Hourly and annual records are
#' not filtered by sample duration. In daily available-data mode,
#' `Event.Type = "Excluded"` rows are removed when multiple retained records
#' share a `site_id` and time.
#'
#' Annual records use `Year` rather than observation dates or times. Each
#' input file must contain non-missing, whole-number `Year` values. Annual
#' summaries can differ by monitor (`POC`), sample duration, pollutant standard,
#' metric, method, and event treatment. All annual event variants and
#' incomplete summaries are retained; no completeness or certification filter
#' is applied.
#'
#' The function filters out non-CONUS site-code prefixes, transforms NAD83
#' coordinates to WGS84, and retains existing WGS84 records. Records with other
#' datum labels are not retained. `site_id` concatenates zero-padded state,
#' county, site, and parameter codes, so different parameters at one monitoring
#' site have different identifiers.
#'
#' All available-data results retain `POC` and `Units.of.Measure`. Daily and
#' hourly results retain `Method.Code`; annual results retain `Method.Name`.
#' Hourly results also retain `Date.Local`, `Method.Type`, `Qualifier`, and
#' `MDL`. Daily and annual results retain `Sample.Duration`, `Observation.Count`,
#' `Event.Type`, and `Pollutant.Standard`.
#'
#' Annual available-data results additionally retain `Year`, `Parameter.Code`,
#' `Parameter.Name`, `Metric.Used`, `Observation.Percent`,
#' `Completeness.Indicator`, `Valid.Day.Count`, `Required.Day.Count`, and
#' `Certification.Indicator`. `Metric.Used` identifies the summary metric
#' underlying the annual measurements. Multiple records per site and time can
#' remain when retained fields differ. Exact duplicates in the retained
#' columns are removed; measurements are not averaged.
#' @seealso
#' * [`download_aqs()`]
#' * [EPA, n.d., _AQS Parameter Codes_](
#'   https://aqs.epa.gov/aqsweb/documents/codetables/parameters.csv)
#' @return A SpatVector, sf, or data.table according to `return_format`, with
#'   `site_id`, `lon`, and `lat`. When present, `time` is a character column:
#'   `"YYYY-MM-DD"` for daily data, `"YYYY-MM-DD HH:MM"` for hourly data, or
#'   `"YYYY"` for annual data. Annual available-data results also include an
#'   integer `Year` column. Selections without matching records return zero rows.
#'   Measurement columns retain their CSV names. The `Datum` column is removed.
#' @author amadeus contributors
#' @importFrom data.table as.data.table
#' @importFrom utils read.csv
#' @importFrom terra vect project
#' @importFrom sf st_as_sf
#' @importFrom dplyr group_by ungroup filter mutate select distinct
#' @importFrom rlang .data
#' @note In `"date-location"` mode, output size grows with the number of
#' locations and dates, with an additional factor of 24 for hourly data.
#' Annual output grows with the number of retained locations and requested years.
#' AQS data are generally intended for use as dependent variables, so
#' `process_aqs()` does not have a companion route in `calculate_covariates()`.
#' @examples
#' ## NOTE: Example is wrapped in `\dontrun{}` as function requires a large
#' ##       amount of data which is not included in the package.
#' \dontrun{
#' aqs <- process_aqs(
#'   path = "./data/aqs_daily_example.csv",
#'   date = c("2022-12-01", "2023-01-31"),
#'   mode = "date-location",
#'   return_format = "terra"
#' )
#'
#' # Hourly measurements use Sample.Measurement when data_field is omitted.
#' hourly <- process_aqs(
#'   path = "./data/hourly_88101_2020.csv",
#'   date = c("2020-01-01", "2020-01-31"),
#'   mode = "available-data",
#'   resolution_temporal = "hourly",
#'   return_format = "data.table"
#' )
#'
#' # Select PM2.5 summaries from an annual file containing all parameters.
#' # Any date in 2020 selects the full year's summaries.
#' annual <- process_aqs(
#'   path = "./data/annual_conc_by_monitor_2020.csv",
#'   date = "2020-07-01",
#'   mode = "available-data",
#'   resolution_temporal = "annual",
#'   parameter_code = 88101,
#'   data_field = c("Arithmetic.Mean", "X98th.Percentile"),
#'   return_format = "data.table"
#' )
#' }
#' @export
process_aqs <- function(
  path = NULL,
  date = c("2018-01-01", "2022-12-31"),
  mode = c("date-location", "available-data", "location"),
  data_field = "Arithmetic.Mean",
  return_format = c("terra", "sf", "data.table"),
  extent = NULL,
  resolution_temporal = c("daily", "hourly", "annual"),
  tz = c("local", "gmt"),
  parameter_code = NULL,
  ...
) {
  # ----------------------------------------------------------------------------
  # Check arguments.
  mode <- match.arg(mode)
  return_format <- match.arg(return_format)
  resolution_temporal <- match.arg(resolution_temporal)
  tz <- match.arg(tz)
  if (!is.null(parameter_code)) {
    checkmate::assert_integerish(
      parameter_code, lower = 1L, min.len = 1L, any.missing = FALSE
    )
  }
  # ----------------------------------------------------------------------------
  # Fill data field if missing.
  if (missing(data_field)) {
    data_field <- if (resolution_temporal == "hourly") {
      "Sample.Measurement"
    } else {
      "Arithmetic.Mean"
    }
  }
  # ----------------------------------------------------------------------------
  # Date column based on time zone selection.
  date_tz <- ifelse(tz == "local", "Date.Local", "Date.GMT")
  if (resolution_temporal == "daily" && tz == "gmt") {
    message(
      "GMT time zone not applicable for daily data; using `Date.Local`."
    )
    date_tz <- "Date.Local"
  }
  time_tz <- ifelse(tz == "local", "Time.Local", "Time.GMT")
  if (resolution_temporal == "annual") {
    date_tz <- "Year"
  }
  # ----------------------------------------------------------------------------
  # Columns to retain for each resolution and mode.
  chr_retain <- c("site_id", "Longitude", "Latitude", "Datum")
  if (mode == "available-data") {
    chr_retain <- unique(c(
      chr_retain,
      "time",
      data_field,
      "POC",
      if (resolution_temporal == "annual") "Method.Name" else "Method.Code",
      "Units.of.Measure",
      if (resolution_temporal == "hourly") {
        c("Date.Local", "Method.Type", "Qualifier", "MDL")
      } else {
        c(
          "Sample.Duration",
          "Observation.Count",
          "Event.Type",
          "Pollutant.Standard"
        )
      },
      if (resolution_temporal == "annual") {
        c(
          "Year", "Parameter.Code", "Parameter.Name", "Metric.Used",
          "Observation.Percent", "Completeness.Indicator", "Valid.Day.Count",
          "Required.Day.Count", "Certification.Indicator"
        )
      }
    ))
  }
  # ----------------------------------------------------------------------------
  # Read files from path if path is a directory.
  if (length(path) == 1 && dir.exists(path)) {
    path <- list.files(
      path = path,
      pattern = "*.csv$",
      full.names = TRUE
    )
  }
  stopifnot(length(path) > 0)
  # ----------------------------------------------------------------------------
  # Validate each CSV before combining files with different schemas.
  chr_required <- unique(c(
    "State.Code", "County.Code", "Site.Num", "Parameter.Code",
    setdiff(chr_retain, c("site_id", "time")),
    date_tz,
    if (resolution_temporal == "hourly") time_tz,
    if (resolution_temporal == "daily") "Sample.Duration"
  ))
  list_readcsv <- lapply(path, function(file) {
    data <- read.csv(file)
    chr_missing <- setdiff(chr_required, names(data))
    if (length(chr_missing) > 0L) {
      stop(sprintf(
        "%s is missing required %s AQS columns: %s",
        file, resolution_temporal, paste(chr_missing, collapse = ", ")
      ), call. = FALSE)
    }
    if (resolution_temporal == "annual") {
      checkmate::assert_integerish(data$Year, any.missing = FALSE)
      data$Year <- as.integer(data$Year)
    }
    data
  })
  # ----------------------------------------------------------------------------
  # Bind data.frames to single data.table.
  dt_sites <- data.table::rbindlist(list_readcsv, fill = TRUE)
  if (!is.null(parameter_code)) {
    dt_sites <- dt_sites[dt_sites$Parameter.Code %in% parameter_code, ]
  }
  # ----------------------------------------------------------------------------
  # Define unique site identifiers.
  dt_sites$site_id <- sprintf(
    "%02d%03d%04d%05d",
    as.integer(dt_sites$State.Code),
    as.integer(dt_sites$County.Code),
    as.integer(dt_sites$Site.Num),
    as.integer(dt_sites$Parameter.Code)
  )
  # ----------------------------------------------------------------------------
  # Clean/prepare dates and times.
  date_sequence <- as.Date(sequence_dates(date, hyphen = TRUE))
  time_sequence <- sprintf("%02d:00", 0:23)
  # ----------------------------------------------------------------------------
  # Select whole years for annual data; otherwise parse observation dates.
  if (resolution_temporal == "annual") {
    date_sequence <- unique(as.integer(format(date_sequence, "%Y")))
  } else {
    date_parse <- as.Date(rep(NA_character_, nrow(dt_sites)))
    date_raw <- as.character(dt_sites[[date_tz]])
    idx_slash <- grepl("/", date_raw, fixed = TRUE)
    idx_dash <- grepl("-", date_raw, fixed = TRUE)
    date_parse[idx_slash] <- as.Date(date_raw[idx_slash], format = "%m/%d/%Y")
    date_parse[idx_dash] <- as.Date(date_raw[idx_dash], format = "%Y-%m-%d")
    dt_sites[[date_tz]] <- date_parse
  }
  # ----------------------------------------------------------------------------
  # Keep 24 hour samples only when processing daily data.
  duration_keep <- rep(TRUE, nrow(dt_sites))
  if (resolution_temporal == "daily") {
    duration_keep <- startsWith(as.character(dt_sites$Sample.Duration), "24")
    if ("Observation.Count" %in% names(dt_sites)) {
      duration_keep <-
        duration_keep |
        (!is.na(dt_sites$Observation.Count) & dt_sites$Observation.Count == 24)
    }
  }
  dt_sites$duration_keep <- duration_keep
  # ----------------------------------------------------------------------------
  # Time column.
  chr_time <- if (resolution_temporal == "hourly") {
    as.character(paste0(dt_sites[[date_tz]], " ", dt_sites[[time_tz]]))
  } else {
    as.character(dt_sites[[date_tz]])
  }
  # ----------------------------------------------------------------------------
  # !!! Appply quality controls and filters. !!!
  dt_sites_filter <- dt_sites |>
    dplyr::as_tibble() |>
    dplyr::mutate(time = chr_time) |>
    dplyr::filter(.data[[date_tz]] %in% date_sequence, duration_keep)
  # ----------------------------------------------------------------------------
  # Column retention.
  if (mode != "available-data") {
    # --------------------------------------------------------------------------
    # IDs and lat/lon only.
    dt_sites_v <- unique(dt_sites_filter[, chr_retain])
  } else {
    # --------------------------------------------------------------------------
    # Retain distinct measurements and their quality-control metadata.
    dt_sites_v <- dt_sites_filter |>
      dplyr::select(dplyr::all_of(chr_retain)) |>
      dplyr::distinct()
    # --------------------------------------------------------------------------
    if (resolution_temporal == "daily") {
      # excluding site-time with multiple event types
      # sites_vdup will be "subtracted" from the original sites_v
      dt_sites_vdup <- dt_sites_v |>
        dplyr::group_by(.data[["site_id"]], .data[["time"]]) |>
        dplyr::filter(dplyr::n() > 1) |>
        dplyr::filter(!!dplyr::sym("Event.Type") == "Excluded") |>
        dplyr::ungroup()
      dt_sites_v <- dplyr::anti_join(
        dt_sites_v,
        dt_sites_vdup,
        by = c("site_id", "time", "Event.Type")
      )
    }
  }
  # ----------------------------------------------------------------------------
  # Ensure lon/lat column names.
  names(dt_sites_v)[2:3] <- c("lon", "lat")
  dt_sites_v <- data.table::as.data.table(dt_sites_v)
  # ----------------------------------------------------------------------------
  # Subset to CONUS.
  dt_sites_conus <- dt_sites_v[
    !grepl("^(02|15|72|78|6|80)", dt_sites_v$site_id),
  ]
  # --------------------------------------------------------------------------
  # Transform sites with NAD83 Datum to WGS84 for consistency.
  dt_sites_nad <- dt_sites_conus[dt_sites_conus$Datum == "NAD83", ]
  if (nrow(dt_sites_nad) > 0) {
    dt_sites_nad <- sf::st_as_sf(
      dt_sites_nad,
      remove = FALSE,
      coords = c("lon", "lat"),
      crs = "EPSG:4269"
    )
    dt_sites_nad <- sf::st_transform(dt_sites_nad, "EPSG:4326")
    dt_sites_nad$lon <- sf::st_coordinates(dt_sites_nad)[, 1]
    dt_sites_nad$lat <- sf::st_coordinates(dt_sites_nad)[, 2]
    dt_sites_nad <- sf::st_drop_geometry(dt_sites_nad)
    dt_sites_nad <- data.table::as.data.table(dt_sites_nad)
  }
  # --------------------------------------------------------------------------
  # Combine native and transformed WGS84 records.
  dt_sites_wgs <- dt_sites_conus[dt_sites_conus$Datum == "WGS84"]
  dt_sites_final <- data.table::rbindlist(
    list(dt_sites_wgs, dt_sites_nad),
    fill = TRUE
  )
  # --------------------------------------------------------------------------
  # Retain all but Datum columns.
  dt_sites_final <- dt_sites_final[,
    grep("Datum", names(dt_sites_final), invert = TRUE),
    with = FALSE
  ]
  # --------------------------------------------------------------------------
  # Date-location mode returns unique locations expanded with dates.
  if (mode == "date-location") {
    dl_sequence <- if (resolution_temporal == "hourly") {
      df_sequence <- expand.grid(date_sequence, time_sequence)
      paste0(df_sequence[, 1], " ", df_sequence[, 2])
    } else {
      date_sequence
    }
    dt_sites_final <- split(
      as.character(dl_sequence),
      as.character(dl_sequence)
    ) |>
      lapply(function(x) {
        fs_time <- dt_sites_final
        fs_time$time <- x
        return(fs_time)
      })
    dt_sites_final <- data.table::rbindlist(dt_sites_final, fill = TRUE)
  }
  # --------------------------------------------------------------------------
  # Available-data mode returns observed values within temporal range.
  if (mode == "available-data") {
    dt_sites_final <- unique(dt_sites_final)
  }
  # --------------------------------------------------------------------------
  # Switch format for return.
  vectsfdt_sites_return <- switch(
    return_format,
    terra = terra::vect(
      dt_sites_final,
      keepgeom = TRUE,
      crs = "EPSG:4326"
    ),
    sf = sf::st_as_sf(
      dt_sites_final,
      remove = FALSE,
      dim = "XY",
      coords = c("lon", "lat"),
      crs = "EPSG:4326"
    ),
    data.table = dt_sites_final
  )
  # --------------------------------------------------------------------------
  # Apply cropping extent for sf/terra returns.
  if (!is.null(extent)) {
    if (return_format == "data.table") {
      warning(
        "Extent is not applicable for data.table. Returning data.table...\n"
      )
      return(vectsfdt_sites_return)
    }
    vectsfdt_sites_return <- apply_extent(vectsfdt_sites_return, extent)
  }
  # --------------------------------------------------------------------------
  vectsfdt_sites_return
}
# nolint end
################################################################################
