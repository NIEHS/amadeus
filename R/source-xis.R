################################################################################
# {amadeus} functions for XIS prediction maps.
################################################################################

#' Download XIS prediction maps
#' @description
#' The \code{download_xis()} function downloads the XIS daily environmental
#' exposure prediction maps from Zenodo. The data are supplied as a Parquet
#' table containing coordinates and predicted values.
#' @param directory_to_save character(1). Directory to save the downloaded
#'   Parquet file.
#' @param acknowledgement logical(1). Must be \code{TRUE} to proceed.
#' @param download logical(1). DEPRECATED. Downloads happen automatically.
#'   If \code{FALSE}, return the discovered URL and destination without
#'   downloading.
#' @param remove_command logical(1). Deprecated, ignored.
#' @param show_progress logical(1). Show download progress (default
#'   \code{TRUE}).
#' @param hash logical(1). Return a hash of downloaded files (default
#'   \code{FALSE}).
#' @param max_tries integer(1). Maximum retry attempts (default \code{20}).
#' @param rate_limit numeric(1). Minimum seconds between requests (default
#'   \code{2}).
#' @return An invisible [download_run()] summary, or a hash character when
#'   \code{hash = TRUE}. With \code{download = FALSE}, an invisible list
#'   containing the URL, destination, and file count.
#' @author Insang Song
#' @seealso \code{\link{process_xis}}, \code{\link{calculate_xis}}
#' @examples
#' \dontrun{
#' download_xis(
#'   directory_to_save = tempdir(),
#'   acknowledgement = TRUE
#' )
#' }
#' @export
download_xis <- function(
  directory_to_save = NULL,
  acknowledgement = FALSE,
  download = TRUE,
  remove_command = FALSE,
  show_progress = TRUE,
  hash = FALSE,
  max_tries = 20,
  rate_limit = 2
) {
  amadeus::download_permit(acknowledgement = acknowledgement)
  amadeus::check_for_null_parameters(mget(ls()))

  amadeus::download_setup_dir(directory_to_save)
  directory_to_save <- amadeus::download_sanitize_path(directory_to_save)

  if (!isTRUE(download)) {
    warning(
      "Setting download=FALSE is deprecated.",
      " Downloads now use httr2 by default.\n",
      "To skip downloading, the function will return",
      " after discovering files.\n",
      call. = FALSE
    )
  }
  if (!isFALSE(remove_command)) {
    warning(
      "Parameter 'remove_command' is deprecated and ignored.\n",
      call. = FALSE
    )
  }

  download_url <- paste0(
    "https://zenodo.org/records/17815670/files/",
    "prediction_maps.parquet"
  )
  download_name <- file.path(directory_to_save, "prediction_maps.parquet")

  if (!isTRUE(download)) {
    return(invisible(amadeus::download_preview(download_url, download_name)))
  }

  download_result <- amadeus::download_run(
    urls = download_url,
    destfiles = download_name,
    show_progress = show_progress,
    max_tries = max_tries,
    rate_limit = rate_limit
  )

  if (hash) {
    return(amadeus::download_hash(hash = TRUE, directory_to_save))
  }
  return(invisible(download_result))
}

#' Process XIS prediction maps
#' @description
#' The \code{process_xis()} function reads the XIS prediction-map Parquet
#' file, filters it by map and date, and converts its regular x-y coordinate
#' table to a multitemporal \code{SpatRaster}.
#' @param path character(1). Path to \code{prediction_maps.parquet} or the
#'   directory containing it.
#' @param variable character(1). One of \code{"pm"}, \code{"humid"}, or
#'   \code{"temp"}.
#' @param date character(1 or 2). Date or start and end dates in
#'   \code{"YYYY-MM-DD"} format.
#'   Only maps within the date range are returned.
#'   Default is \code{c("2019-01-01", "2019-01-31")}.
#' @param extent NULL, numeric(4), or SpatExtent. Optional extent in the XIS
#'   projected coordinate system, ordered as xmin, xmax, ymin, ymax.
#' @param ... Placeholders.
#' @return A SpatRaster object with temporal layers for
#'   each date in the requested range. Layer names are in the format
#'   \code{"us.<variable>_<YYYYMMDD>"}. The CRS is EPSG:2163 and
#'   \code{terra::time()} contains the corresponding dates.
#' @author Insang Song
#' @seealso \code{\link{download_xis}}, \code{\link{calculate_xis}}
#' @examples
#' \dontrun{
#' process_xis(
#'   path = "./data/xis",
#'   variable = "pm",
#'   date = c("2019-01-01", "2019-01-31")
#' )
#' }
#' @importFrom nanoparquet read_parquet
#' @importFrom terra rast
#' @importFrom terra time
#' @importFrom terra varnames
#' @export
process_xis <- function(
  path = NULL,
  variable = c("pm", "humid", "temp"),
  date = c("2019-01-01", "2019-01-31"),
  extent = NULL,
  ...
) {
  if (!is.character(path) || length(path) != 1L || is.na(path)) {
    stop("`path` must be a single file or directory path.")
  }
  parq_path <- if (dir.exists(path)) {
    list.files(
      path,
      pattern = "^prediction_maps\\.parquet$",
      full.names = TRUE
    )
  } else if (file.exists(path)) {
    path
  } else {
    character(0)
  }
  if (length(parq_path) != 1L) {
    stop("Could not find exactly one `prediction_maps.parquet` file.")
  }

  variable <- paste0("us.", match.arg(variable))
  if (!is.character(date) || !length(date) %in% c(1L, 2L)) {
    stop("`date` must be character(1 or 2) in YYYY-MM-DD format.")
  }
  if (length(date) == 1L) {
    date <- rep(date, 2L)
  }
  date <- as.Date(date)
  if (anyNA(date)) {
    stop("`date` must contain valid dates in YYYY-MM-DD format.")
  }
  date <- sort(date)

  parq_in <- nanoparquet::read_parquet(
    parq_path,
    col_select = c("map", "date", "x", "y", "prediction")
  )
  parq_in <- as.data.frame(parq_in)
  required_columns <- c("map", "date", "x", "y", "prediction")
  missing_columns <- setdiff(required_columns, names(parq_in))
  if (length(missing_columns) > 0L) {
    stop(sprintf(
      "XIS data are missing required column(s): %s.",
      paste(missing_columns, collapse = ", ")
    ))
  }

  parq_in$date <- as.Date(parq_in$date)
  parq_in <- parq_in[
    parq_in$map == variable &
      parq_in$date >= date[1] &
      parq_in$date <= date[2],
    ,
    drop = FALSE
  ]
  extent_target <- NULL
  if (!is.null(extent)) {
    extent_target <- as.vector(terra::ext(extent))
    if (length(extent_target) != 4L || any(!is.finite(extent_target))) {
      stop("`extent` must contain four finite values.")
    }
  }
  if (nrow(parq_in) == 0L) {
    stop("No XIS predictions matched `variable` and `date`.")
  }
  if (any(!is.finite(parq_in$x)) || any(!is.finite(parq_in$y))) {
    stop("XIS `x` and `y` coordinates must be finite.")
  }
  if (anyDuplicated(parq_in[c("date", "x", "y")])) {
    stop("XIS data contain duplicate coordinates within a date.")
  }

  date_target <- sort(unique(parq_in$date))

  ras_out <- lapply(
    date_target,
    function(d) {
      parq_in_d <- parq_in[parq_in$date == d, , drop = FALSE]
      rast_out <- suppressWarnings(terra::rast(
        parq_in_d[, c("x", "y", "prediction")],
        type = "xyz",
        crs = "EPSG:2163"
      ))
      names(rast_out) <- paste0(variable, "_", format(d, "%Y%m%d"))
      return(rast_out)
    }
  )
  ras_out <- do.call(c, ras_out)
  if (!is.null(extent_target)) {
    ras_out <- terra::crop(ras_out, terra::ext(extent_target))
  }
  terra::time(ras_out) <- date_target
  terra::varnames(ras_out) <- variable
  return(ras_out)
}

#' Calculate XIS covariates
#' @description
#' Extract multitemporal XIS prediction values at input locations. A nonzero
#' \code{radius} creates circular buffers around point locations and summarizes
#' intersecting raster cells with \code{fun}.
#' @param from SpatRaster. Output of \code{process_xis()}.
#' @param locs data.frame, sf, or SpatVector. Unique locations containing
#'   \code{locs_id}. A data.frame must contain \code{lon} and \code{lat}.
#' @param locs_id character(1). Name of the unique location identifier.
#' @param radius numeric(1). Circular buffer radius in metres. Use \code{0}
#'   (default) for point extraction.
#' @param fun character(1) or function. Function used to summarize raster cells
#'   within buffered or polygon locations. Default is \code{"mean"}.
#' @param weights NULL, SpatRaster, polygon SpatVector/sf, or file path.
#'   Optional weighting surface for buffered extraction.
#' @param .by_time NULL or character(1). Optional temporal grouping unit.
#' @param geom FALSE, \code{"sf"}, or \code{"terra"}. Return geometry in the
#'   requested form.
#' @param max_cells integer(1). Maximum cells read at once during exact
#'   extraction.
#' @param ... Placeholders.
#' @return A data.frame, sf object, or SpatVector containing one row per
#'   location and XIS time layer, with columns for the location identifier,
#'   time, and extracted value.
#' @author Insang Song
#' @seealso \code{\link{download_xis}}, \code{\link{process_xis}}
#' @examples
#' \dontrun{
#' calculate_xis(
#'   from = xis,
#'   locs = locations,
#'   locs_id = "site_id",
#'   radius = 1000
#' )
#' }
#' @importFrom terra crs
#' @export
calculate_xis <- function(
  from,
  locs,
  locs_id = "site_id",
  radius = 0,
  fun = "mean",
  weights = NULL,
  .by_time = NULL,
  geom = FALSE,
  max_cells = 1e8,
  ...
) {
  amadeus::check_unsupported_by(..., .call = sys.call())
  amadeus::check_by_time(.by_time)
  if (!inherits(from, "SpatRaster")) {
    stop("`from` must be a SpatRaster returned by `process_xis()`.")
  }
  if (!is.numeric(radius) || length(radius) != 1L || is.na(radius)) {
    stop("`radius` must be a single numeric value.")
  }
  if (radius < 0) {
    stop("`radius` must be greater than or equal to 0.")
  }

  sites_list <- amadeus::calc_prepare_locs(
    from = from,
    locs = locs,
    locs_id = locs_id,
    radius = radius,
    geom = geom
  )
  sites_extracted <- amadeus::calc_worker(
    dataset = "xis",
    from = from,
    locs_vector = sites_list[[1]],
    locs_df = sites_list[[2]],
    radius = radius,
    fun = fun,
    variable = 1,
    time = 2,
    time_type = "date",
    max_cells = max_cells,
    weights = weights
  )

  if (!is.null(.by_time)) {
    sites_extracted <- amadeus::calc_summarize_by(
      covar = sites_extracted,
      .by_time = .by_time,
      fun_summary = fun,
      locs_id = locs_id
    )
  }
  if ("time" %in% names(sites_extracted)) {
    sites_extracted$time <- as.POSIXct(sites_extracted$time, tz = "UTC")
  }

  return(amadeus::calc_return_locs(
    covar = sites_extracted,
    POSIXt = TRUE,
    geom = geom,
    crs = terra::crs(from)
  ))
}
