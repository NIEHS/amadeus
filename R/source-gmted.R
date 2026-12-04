################################################################################
# {amadeus} functions for Global Multi-resolution Terrain Elevation Data
# (GMTED2010).
################################################################################

################################################################################
# {download} tier
################################################################################
#' Download elevation data
#' @description
#' The \code{download_gmted()} function accesses and downloads Global
#' Multi-resolution Terrain Elevation Data (GMTED2010) from U.S. Geological
#' Survey.
#' @note GMTED data does not require authentication.
#' @param statistic character vector. One or more of `"Breakline Emphasis"`,
#'   `"Systematic Subsample"`, `"Median Statistic"`, `"Minimum Statistic"`,
#'   `"Mean Statistic"`, `"Maximum Statistic"`, or
#'   `"Standard Deviation Statistic"`. Defaults to all seven statistics.
#' @param resolution character vector. One or more of `"7.5 arc-seconds"`,
#'   `"15 arc-seconds"`, or `"30 arc-seconds"`. Defaults to all three
#'   resolutions.
#' @param directory_to_save character(1). Directory to save data.
#' @param acknowledgement logical(1). Must be TRUE to proceed.
#' @param download logical(1). DEPRECATED. Downloads happen automatically.
#'   Set to FALSE to skip downloading and return the planned file list.
#' @param remove_command logical(1). Deprecated, ignored.
#' @param unzip logical(1). Unzip zip files (default TRUE).
#' @param remove_zip logical(1). Remove zip files after unzipping (default
#' FALSE).
#' @inheritParams download_run show_progress
#' @param hash logical(1). Return hash of downloaded files (default FALSE)
#' @param max_tries integer(1). Maximum retry attempts (default 20)
#' @inheritParams download_run rate_limit
#' @details
#' Every selected statistic is combined with every selected resolution.
#' Repeated selections are removed after matching, so each distinct
#' statistic-resolution combination is requested once. For example, two
#' statistics and three resolutions produce six archive requests. Omitting
#' both arguments requests all 21 combinations; specify both arguments to
#' request a single archive.
#'
#' Matching uses `match.arg(..., several.ok = TRUE)`: it is case-sensitive,
#' and unambiguous abbreviations are accepted. Unmatched or ambiguous entries
#' are discarded when at least one entry in that argument matches; an error
#' is raised when none match. Different abbreviations that resolve to the
#' same choice are treated as repeated selections.
#' @author Mitchell Manware, Insang Song
#' @seealso [process_gmted()], [calculate_gmted()]
#' @return
#' When `download = TRUE` and `hash = FALSE`, an invisible list containing
#' `success`, `failed`, and `skipped` file counts. If all requested archives
#' already exist and are nonempty, no files are downloaded; the returned list
#' contains `success = 0`, `failed = 0`, and `skipped` equal to the number of
#' requested files. The list always contains `failed_urls` and `failed_files`
#' character vectors, both `character(0)` when no downloads failed, including
#' when every file was skipped.
#'
#' When `download = FALSE`, an invisible list containing `urls`, `destfiles`,
#' and `n_files` is returned without downloading, regardless of `hash`.
#'
#' When `download = TRUE` and `hash = TRUE`, a character(1) combined MD5 hash
#' of the files in the `data_files` directory is returned instead of a list.
#' @importFrom Rdpack reprompt
#' @references
#' \insertRef{danielson_global_2011}{amadeus}
#' @examples
#' \dontrun{
#' download_gmted(
#'   statistic = "Breakline Emphasis",
#'   resolution = "7.5 arc-seconds",
#'   directory_to_save = tempdir(),
#'   acknowledgement = TRUE
#' )
#'
#' # Download four archives: each statistic at each resolution.
#' download_gmted(
#'   statistic = c("Mean Statistic", "Maximum Statistic"),
#'   resolution = c("15 arc-seconds", "30 arc-seconds"),
#'   directory_to_save = tempdir(),
#'   acknowledgement = TRUE
#' )
#' }
#' @inheritSection download_run Concurrent downloads
#' @export
download_gmted <- function(
  statistic = c(
    "Breakline Emphasis",
    "Systematic Subsample",
    "Median Statistic",
    "Minimum Statistic",
    "Mean Statistic",
    "Maximum Statistic",
    "Standard Deviation Statistic"
  ),
  resolution = c("7.5 arc-seconds", "15 arc-seconds", "30 arc-seconds"),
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
    dataset_name = "gmted",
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
  chr_statistic <- match.arg(statistic, several.ok = TRUE)
  chr_resolution <- match.arg(resolution, several.ok = TRUE)
  # ----------------------------------------------------------------------------
  # Generate zip and data file directories.
  chr_directories <- download_setup_dir(directory_to_save, zip = TRUE)
  chr_dir_to_download <- chr_directories[1]
  chr_dir_to_save <- chr_directories[2]
  # ----------------------------------------------------------------------------
  # Define URL base
  chr_base <- paste0(
    "https://edcintl.cr.usgs.gov/downloads/sciweb1/shared/topo",
    "/downloads/GMTED/Grid_ZipFiles/"
  )
  # ----------------------------------------------------------------------------
  # Define GMTED-specific statistic and resolution.
  vprocess_gmted_codes <- Vectorize(amadeus::process_gmted_codes)
  chr_statistic <- unique(
    vprocess_gmted_codes(
      chr_statistic,
      statistic = TRUE,
      invert = FALSE
    )
  )
  chr_resolution <- unique(
    vprocess_gmted_codes(
      chr_resolution,
      resolution = TRUE,
      invert = FALSE
    )
  )
  # ----------------------------------------------------------------------------
  # Generate download URLs and destination files.
  df_download <- expand.grid(
    base = chr_base,
    statistic = chr_statistic,
    resolution = chr_resolution,
    dir = chr_dir_to_download,
    stringsAsFactors = FALSE
  )
  df_download$file <- with(
    df_download,
    paste0(statistic, resolution, "_grd.zip")
  )
  df_download$url <- with(df_download, paste0(base, file))
  df_download$destfile <- with(
    df_download,
    paste0(dir, "gmted2010_", file)
  )
  # ----------------------------------------------------------------------------
  # Exit early if download = FALSE. !! INVESTIGATE FOR DEPRECATION. !!
  if (!isTRUE(download)) {
    return(invisible(download_preview(
      df_download$url,
      df_download$destfile
    )))
  }
  # ----------------------------------------------------------------------------
  # Run download.
  download_result <- download_run(
    urls = df_download$url,
    destfiles = df_download$destfile,
    token = NULL,
    show_progress = show_progress,
    max_tries = max_tries,
    rate_limit = rate_limit
  )
  # ----------------------------------------------------------------------------
  # Unzip downloaded .zip files and remove if requested.
  download_unzip(
    file_name = df_download$destfile,
    directory_to_unzip = chr_dir_to_save,
    unzip = unzip,
    remove = remove_zip
  )
  # ----------------------------------------------------------------------------
  # Return results or hash.
  download_return(download_result, hash, chr_dir_to_save)
}

################################################################################
# {process} tier
################################################################################
#' Process elevation data
#' @description
#' The \code{process_gmted()} function imports and cleans raw elevation data,
#' returning a single `SpatRaster` object.
#' @param variable character(2). Vector containing the GMTED statistic first and
#' the resolution second. (Example: variable = c("Breakline Emphasis",
#' "7.5 arc-seconds")).
#' * Statistic options: "Breakline Emphasis", "Systematic Subsample",
#'   "Median Statistic", "Minimum Statistic", "Mean Statistic",
#'   "Maximum Statistic", "Standard Deviation Statistic"
#' * Resolution options: "30 arc-seconds", "15 arc-seconds", "7.5 arc-seconds"
#' @param path character(1). Directory with downloaded GMTED  "*_grd"
#' folder containing .adf files.
#' @param extent NULL, numeric(4), or SpatExtent. Optional read window in the
#'   raster CRS, ordered as `c(xmin, xmax, ymin, ymax)`. If `NULL` (default),
#'   the entire raster is loaded.
#' @param ... Placeholders.
#' @author Mitchell Manware
#' @seealso [download_gmted()], [calculate_gmted()]
#' @note
#' The `SpatRaster` layer name is constructed from the selected statistic,
#' resolution, and release year (2010), for example `"elevation_be75_2010"`.
#' Generic archive filenames such as `"w001001.adf"` do not determine the
#' layer name.
#' @return a `SpatRaster` object
#' @importFrom terra rast
#' @importFrom terra varnames
#' @examples
#' ## NOTE: Example is wrapped in `\dontrun{}` as function requires a large
#' ##       amount of data which is not included in the package.
#' \dontrun{
#' gmted <- process_gmted(
#'   variable = c("Breakline Emphasis", "7.5 arc-seconds"),
#'   path = "./data/be75_grd"
#' )
#' }
#' @export
process_gmted <- function(
  variable = NULL,
  path = NULL,
  extent = NULL,
  ...
) {
  #### directory setup
  path <- download_sanitize_path(path)
  #### check for variable
  check_for_null_parameters(mget(ls()))
  #### check for length of variable
  if (!(length(variable) == 2)) {
    stop(
      paste0(
        "Please provide a vector with the statistic and resolution.\n"
      )
    )
  }
  #### identify statistic and resolution
  statistic <- variable[1]
  statistic_code <- amadeus::process_gmted_codes(
    statistic,
    statistic = TRUE,
    invert = FALSE
  )
  resolution <- variable[2]
  resolution_code <- amadeus::process_gmted_codes(
    resolution,
    resolution = TRUE,
    invert = FALSE
  )
  message(paste0(
    "Cleaning ",
    statistic,
    " data at ",
    resolution,
    " resolution.\n"
  ))
  #### identify file path
  paths <- list.files(
    path,
    full.names = TRUE,
    recursive = TRUE
  )

  #### select only the folder containing data
  data_paths <- unique(
    grep(
      paste0(
        statistic_code,
        resolution_code,
        "_grd",
        collapse = "|"
      ),
      paths,
      value = TRUE
    )
  )
  data_path <- data_paths[grep("(_grd$|w001001.adf)", data_paths)]
  #### import data
  data <- terra::rast(data_path, win = extent)
  #### derive the layer name from the selected field, not the archive filename
  names(data) <- paste0(
    "elevation_",
    statistic_code,
    resolution_code,
    "_2010"
  )
  #### varnames
  terra::varnames(data) <- paste0(
    "Elevation: ",
    statistic,
    " (",
    resolution,
    ")"
  )
  #### year
  terra::metags(data) <- "year=2010"
  #### set coordinate reference system
  return(data)
}

################################################################################
#' Process elevation statistic and resolution codes
#' @description
#' Identify the GMTED statistic and resolution based on the file path. Convert
#' statistic and resolution to/from full string to/from statistic and
#' resolution code.
#' @param string character(1). File path to GMTED data file.
#' @param statistic logical(1). Matches statistic to statistic code.
#' @param resolution logical(1). Matches resolution to resolution code.
#' @param invert logical(1). Default = FALSE. `invert = TRUE` assumes `string`
#' provides statistic or resolution code, and returns full length statistic
#' or resolution.
#' @keywords internal auxiliary
#' @return character
#' @export
process_gmted_codes <-
  function(
    string,
    statistic = FALSE,
    resolution = FALSE,
    invert = FALSE
  ) {
    statistics <- c(
      "Breakline Emphasis",
      "Systematic Subsample",
      "Median Statistic",
      "Minimum Statistic",
      "Mean Statistic",
      "Maximum Statistic",
      "Standard Deviation Statistic"
    )
    statistic_codes <- c("be", "ds", "md", "mi", "mn", "mx", "sd")
    statistic_codes <- cbind(statistics, statistic_codes)
    resolutions <- c("7.5 arc-seconds", "15 arc-seconds", "30 arc-seconds")
    resolution_codes <- c("75", "15", "30")
    resolution_codes <- cbind(resolutions, resolution_codes)
    if (statistic == TRUE && invert == FALSE) {
      code <- statistic_codes[statistic_codes[, 1] == string][2]
    } else if (statistic == TRUE && invert == TRUE) {
      code <- statistic_codes[statistic_codes[, 2] == string][1]
    }
    if (resolution == TRUE && invert == FALSE) {
      code <- resolution_codes[resolution_codes[, 1] == string][2]
    } else if (resolution == TRUE && invert == TRUE) {
      code <- resolution_codes[resolution_codes[, 2] == string][1]
    }
    return(code)
  }

################################################################################
# {calculate} tier
################################################################################
#' Calculate elevation covariates
#' @description
#' Extract timeless elevation covariates at point or polygon locations.
#' Results contain \code{locs_id} and the elevation variable, with geometry
#' when requested. No \code{time} column is generated.
#' Elevation variable column name follows the pattern
#' \code{<statistic><resolution>_<radius>}, retaining the statistic and
#' resolution codes from the processed raster. For example, \code{be75_0}
#' identifies breakline emphasis at 7.5 arc-seconds without a buffer, and
#' \code{ds30_1000} identifies systematic subsampling at 30 arc-seconds with
#' a 1,000 m buffer.
#' @param from SpatRaster(1). Output from \code{process_gmted()}.
#' @param locs data.frame, SpatVector, or sf. Extraction locations containing
#'   `locs_id`. Data frames require `lon` and `lat` columns in EPSG:4326.
#' @param locs_id character(1). Name of the location identifier column in
#' `locs`.
#' @param radius numeric(1). Non-negative buffer distance, default 0. Distances
#'   are in metres for longitude/latitude rasters and map units for projected
#'   rasters, after locations are transformed to the CRS of `from`.
#' @param fun character(1). Spatial summary operation, default `"mean"`.
#'   With weights, `"mean"` and `"sum"` use their weighted equivalents.
#'   Unweighted, unbuffered points return cell values directly.
#' @param geom FALSE or character(1). `FALSE` (default) returns a data.frame;
#'   `"sf"` or `"terra"` retains the prepared, optionally buffered geometry in
#'   the coordinate reference system of `from`.
#' @param weights `NULL`, `SpatRaster`, polygon `SpatVector`/`sf`, or file
#'   path. Optional weights raster for weighted extraction. If `NULL`
#'   (default), unweighted extraction is performed.
#' @param ... Placeholders
#' @details
#' Statistic codes are `be` (breakline emphasis), `ds` (systematic subsample),
#' `md` (median), `mi` (minimum), `mn` (mean), `mx` (maximum), and `sd`
#' (standard deviation). Resolution codes `75`, `15`, and `30` represent
#' 7.5, 15, and 30 arc-seconds, respectively. The final suffix is the buffer
#' radius in the units described above. These column names are retained for
#' data.frame, sf, and SpatVector outputs.
#'
#' The 2010 release year remains in the processed raster's layer name and
#' metadata. It is not an observation time and is not included in calculated
#' covariates. Results can be joined by the location identifier alone.
#' @author Mitchell Manware
#' @seealso [`process_gmted()`]
#' @return A data.frame containing the location identifier and a numeric
#'   elevation covariate, or an sf or SpatVector object when requested by
#'   `geom`. No time column is returned.
#' @importFrom terra vect
#' @importFrom terra as.data.frame
#' @importFrom terra time
#' @importFrom terra extract
#' @importFrom terra nlyr
#' @importFrom terra crs
#' @examples
#' ## NOTE: Example is wrapped in `\dontrun{}` as function requires a large
#' ##       amount of data which is not included in the package.
#' \dontrun{
#' loc <- data.frame(id = "001", lon = -78.90, lat = 35.97)
#' calculate_gmted(
#'   from = gmted, # derived from process_gmted() example
#'   locs = loc,
#'   locs_id = "id",
#'   radius = 0,
#'   fun = "mean",
#'   geom = FALSE
#' )
#' }
#' @export
calculate_gmted <- function(
  from,
  locs,
  locs_id = NULL,
  radius = 0,
  fun = "mean",
  weights = NULL,
  geom = FALSE,
  ...
) {
  amadeus::check_unsupported_by(..., .call = sys.call())
  #### prepare locations list
  sites_list <- amadeus::calc_prepare_locs(
    from = from,
    locs = locs,
    locs_id = locs_id,
    radius = radius,
    geom = geom
  )
  sites_e <- sites_list[[1]]
  sites_id <- sites_list[[2]]
  #### perform extraction
  sites_extracted <- amadeus::calc_worker(
    dataset = "gmted",
    from = from,
    locs_vector = sites_e,
    locs_df = sites_id,
    radius = radius,
    fun = fun,
    variable = 2,
    time = NULL,
    time_type = "timeless",
    weights = weights
  )
  #### retain the extracted statistic, resolution, and buffer radius
  variable_name <- names(sites_extracted)[ncol(sites_extracted)]
  sites_extracted[[variable_name]] <- as.numeric(sites_extracted[[
    variable_name
  ]])
  sites_return <- amadeus::calc_return_locs(
    covar = sites_extracted,
    POSIXt = FALSE,
    geom = geom,
    crs = terra::crs(from)
  )
  #### return data.frame
  return(sites_return)
}
################################################################################
