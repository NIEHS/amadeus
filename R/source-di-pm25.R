################################################################################
# Di et al. contiguous US 1 km ambient PM2.5.
################################################################################

#' Download Di and Schwartz ambient PM2.5
#'
#' List public files in the Harvard Dataverse release or download selected
#' prediction archives and the prediction grid.
#' @inheritParams download_childs
#' @return An invisible download preview with dataset-relative `files`, an
#'   invisible download summary, or a visible hash.
#' @author Insang Song
#' @seealso [process_di_pm25()], [calculate_di_pm25()],
#'   [Harvard Dataverse release](https://doi.org/10.7910/DVN/58C6HG).
#' @examples
#' \dontrun{
#' download_di_pm25(tempdir(), acknowledgement = TRUE)
#' }
#' @export
download_di_pm25 <- function(
  directory_to_save = NULL,
  acknowledgement = FALSE,
  files = NULL,
  download = FALSE,
  dataverse_token_file = "~/.dataversetoken",
  hash = FALSE,
  show_progress = TRUE,
  max_tries = 3L,
  rate_limit = 2
) {
  download_dataverse(
    "10.7910/DVN/58C6HG", directory_to_save, acknowledgement, files, download,
    dataverse_token_file, hash, show_progress, max_tries, rate_limit
  )
}

#' Process Di and Schwartz ambient PM2.5
#'
#' Join prediction tables to the regular prediction grid using a cell ID.
#' Supply one row per cell and time period, using the same temporal resolution
#' across the selected files. Missing predictions remain `NA`.
#' @param path character. Paths to CSV, delimited text, RDS, GeoTIFF, or ZIP files.
#'   Each ZIP must contain one prediction table.
#' @param grid character(1) or NULL. Path to a GeoPackage with cell geometries
#'   or a CSV with cell-centre coordinates. GeoTIFF files include their grid.
#' @param date character(1 or 2) or NULL. Optional inclusive date selection
#'   in YYYY-MM-DD format.
#' @param grid_id_col character(1). ID column in the grid.
#' @param prediction_id_col character(1). Corresponding ID column in the
#'   prediction tables.
#' @param date_col character(1). Prediction date column. Supports ISO dates
#'   and YYYYMMDD, YYYYDDD, YYYY-MM, YYYYMM, or YYYY codes. Monthly and annual dates
#'   use the first day of the period.
#' @param value_col character(1). Concentration column in the prediction tables.
#' @param lon_col,lat_col character(1). Grid CSV coordinate columns.
#' @param extent numeric(4), SpatExtent, or NULL. Optional extent in the grid
#'   CRS, ordered as xmin, xmax, ymin, ymax.
#' @return A dated PM2.5 SpatRaster.
#' @author Insang Song
#' @seealso [download_di_pm25()], [calculate_di_pm25()]
#' @examples
#' \dontrun{
#' process_di_pm25("predictions.zip", "grid.csv", date = "2005-01-01")
#' }
#' @export
process_di_pm25 <- function(
  path, grid = NULL, date = NULL, grid_id_col = "grid_id",
  prediction_id_col = "grid_id", date_col = "date", value_col = "pm25",
  lon_col = "longitude", lat_col = "latitude", extent = NULL
) {
  checkmate::assert_character(path, min.len = 1L, any.missing = FALSE)
  checkmate::assert_character(date, min.len = 1L, max.len = 2L, null.ok = TRUE)
  date_range <- sort(dataverse_dates(date))
  if (all(grepl("\\.tiff?$", path, ignore.case = TRUE))) {
    dates <- dataverse_dates(sub("\\.tiff?$", "", basename(path), ignore.case = TRUE))
    selected <- if (length(date_range)) {
      dates >= date_range[1L] & dates <= tail(date_range, 1L)
    } else {
      rep(TRUE, length(dates))
    }
    if (!any(selected) || anyDuplicated(dates[selected])) {
      stop("Select GeoTIFFs with distinct dates in the requested range.")
    }
    order_dates <- order(dates[selected])
    rasters <- lapply(path[selected][order_dates], function(file) {
      raster <- terra::rast(file)
      if (terra::nlyr(raster) != 1L) {
        stop("Expected one prediction layer in ", basename(file), ".")
      }
      if (!is.null(extent)) raster <- terra::crop(raster, terra::ext(extent))
      raster
    })
    raster <- do.call(c, rasters)
    dates <- dates[selected][order_dates]
    names(raster) <- paste0("di.pm25_", format(dates, "%Y%m%d"))
    terra::time(raster) <- dates
    return(raster)
  }
  checkmate::assert_string(grid, min.chars = 1L)
  if (grepl("\\.csv$", grid, ignore.case = TRUE)) {
    coords <- data.table::fread(grid)
    if (!all(c(grid_id_col, lon_col, lat_col) %in% names(coords))) {
      stop("The grid CSV must contain the specified ID and coordinate columns.")
    }
    ids <- coords[[grid_id_col]]
    xy <- cbind(coords[[lon_col]], coords[[lat_col]])
    crs <- "EPSG:4326"
  } else {
    geometry <- terra::vect(grid)
    if (!grid_id_col %in% names(geometry)) {
      stop("The grid must contain the specified ID column.")
    }
    ids <- as.data.frame(geometry)[[grid_id_col]]
    centres <- if (terra::geomtype(geometry) == "polygons") {
      terra::centroids(geometry)
    } else {
      geometry
    }
    xy <- terra::crds(centres)
    crs <- terra::crs(geometry)
  }
  if (anyNA(ids) || anyDuplicated(ids) ||
      !is.numeric(xy) || any(!is.finite(xy)) || anyDuplicated(xy, MARGIN = 1L)) {
    stop("Grid IDs and cell centres must be unique and valid.")
  }

  template <- terra::rast(data.frame(x = xy[, 1L], y = xy[, 2L], z = NA_real_),
                          type = "xyz", crs = crs)
  if (!is.null(extent)) {
    template <- terra::crop(template, terra::ext(extent))
  }
  cells <- terra::cellFromXY(template, xy)
  columns <- c(prediction_id_col, date_col, value_col)
  read_predictions <- function(file) {
    predictions <- read_dataverse_table(file)
    if (!all(columns %in% names(predictions)) ||
        !is.numeric(predictions[[value_col]])) {
      stop("Expected the specified ID, date, and numeric value columns in ",
           basename(file), ".")
    }
    dates <- as.character(predictions[[date_col]])
    dates <- sub("^([0-9]{4})$", "\\1-01-01", dates)
    dates <- sub("^([0-9]{4})([0-9]{2})$", "\\1-\\2-01", dates)
    dates <- sub("^([0-9]{4}-[0-9]{2})$", "\\1-01", dates)
    dates <- dataverse_dates(dates)
    selected <- if (length(date_range)) {
      dates >= date_range[1L] & dates <= tail(date_range, 1L)
    } else {
      rep(TRUE, length(dates))
    }
    index <- match(predictions[[prediction_id_col]][selected], ids)
    if (anyNA(index)) {
      stop("Di PM2.5 predictions contain IDs absent from the supplied grid.")
    }
    data.frame(cell = cells[index], date = dates[selected],
               value = predictions[[value_col]][selected])
  }
  predictions <- data.table::rbindlist(lapply(path, read_predictions))
  if (!nrow(predictions)) {
    stop("No Di PM2.5 predictions matched the requested dates.")
  }
  keep <- !is.na(predictions$cell)
  if (anyDuplicated(predictions[keep, c("cell", "date")])) {
    stop("Di PM2.5 predictions must have one value per cell and date.")
  }
  dates <- sort(unique(predictions$date))
  daily <- split(predictions[keep, ], factor(predictions$date[keep], levels = dates))
  result <- lapply(daily, function(day) {
    values <- rep(NA_real_, terra::ncell(template))
    values[day$cell] <- day$value
    terra::setValues(template, values)
  })
  raster <- do.call(c, unname(result))
  names(raster) <- paste0("di.pm25_", format(dates, "%Y%m%d"))
  terra::time(raster) <- dates
  raster
}

#' Calculate Di and Schwartz ambient PM2.5
#'
#' Extract PM2.5 at points, polygons, or circular buffers using the processed
#' 1 km prediction grid.
#' @param from SpatRaster. Output of [process_di_pm25()].
#' @inheritParams calculate_xis
#' @return A data.frame, sf, or SpatVector containing location IDs, time, and
#'   ambient PM2.5 in micrograms per cubic metre.
#' @author Insang Song
#' @seealso [process_di_pm25()], [calculate_covariates()]
#' @examples
#' \dontrun{
#' calculate_di_pm25(from, data.frame(site_id = "a", lon = -122, lat = 38))
#' }
#' @export
calculate_di_pm25 <- function(
  from, locs, locs_id = "site_id", radius = 0, fun = "mean",
  weights = NULL, .by_time = NULL, geom = FALSE, max_cells = 1e8, ...
) {
  check_unsupported_by(..., .call = sys.call())
  calculate_pm25_raster(
    "di_pm25", from, locs, locs_id, radius, fun, weights, .by_time, geom, max_cells
  )
}
