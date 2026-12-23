################################################################################
# Childs et al. (2022) daily 10 km wildfire smoke PM2.5.
################################################################################

#' Download Childs wildfire smoke PM2.5
#'
#' List the public files in the Harvard Dataverse release or download a
#' selection. For 10 km processing, select the daily prediction table and
#' the corresponding grid shapefile and its companion files.
#' @param directory_to_save character(1). Local destination directory.
#' @param acknowledgement logical(1). Must be `TRUE` to proceed.
#' @param files character or NULL. Exact dataset-relative paths from the
#'   preview's `files` field. Required for a download.
#' @param download logical(1). Download selected files when `TRUE`. The
#'   default (`FALSE`) only requests dataset metadata.
#' @param dataverse_token_file character(1). API token file. Defaults to
#'   `~/.dataversetoken`.
#' @param hash logical(1). Return the directory hash after downloading.
#' @param show_progress logical(1). Show download progress.
#' @param max_tries integer(1). Maximum attempts per request.
#' @param rate_limit numeric(1). Download request interval in seconds.
#' @return An invisible download preview with dataset-relative `files`, an
#'   invisible download summary, or a visible hash.
#' @author Insang Song
#' @seealso [process_childs()], [calculate_childs()],
#'   [Harvard Dataverse release](https://doi.org/10.7910/DVN/DJVMTV).
#' @examples
#' \dontrun{
#' download_childs(tempdir(), acknowledgement = TRUE)
#' }
#' @export
download_childs <- function(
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
    "10.7910/DVN/DJVMTV", directory_to_save, acknowledgement, files, download,
    dataverse_token_file, hash, show_progress, max_tries, rate_limit
  )
}

#' Process Childs 10 km wildfire smoke PM2.5
#'
#' Read the daily predictions and their 10 km cell polygons. The original
#' predictions are sparse. A missing cell-day within the published grid and
#' study period represents zero smoke PM2.5.
#' @param path character(1). Daily predictions CSV, RDS, or ZIP containing one
#'   prediction table.
#' @param grid character(1). Path to the corresponding 10 km grid shapefile.
#' @param date character(1 or 2). Date or inclusive date range in YYYY-MM-DD
#'   format, within 2006-01-01 through 2020-12-31.
#' @return A list with the grid, dated predictions, and requested dates for
#'   [calculate_childs()].
#' @author Insang Song
#' @seealso [download_childs()], [calculate_childs()]
#' @examples
#' \dontrun{
#' process_childs("predictions.csv", "10km_grid_wgs84.shp", "2020-09-12")
#' }
#' @export
process_childs <- function(path, grid, date) {
  checkmate::assert_character(date, min.len = 1L, max.len = 2L)
  dates <- sort(dataverse_dates(date))
  if (any(dates < as.Date("2006-01-01") | dates > as.Date("2020-12-31"))) {
    stop("Childs predictions cover 2006-01-01 through 2020-12-31.")
  }
  dates <- seq(dates[1L], tail(dates, 1L), by = "day")
  grid <- terra::vect(grid)
  ids <- as.character(grid$ID)
  if (terra::geomtype(grid) != "polygons" ||
      length(ids) != nrow(grid) || anyNA(ids) || anyDuplicated(ids)) {
    stop("The Childs polygon grid must have unique, non-missing ID values.")
  }
  grid <- terra::project(grid[, "ID"], "EPSG:4326")
  columns <- c("grid_id_10km", "date", "smokePM_pred")
  values <- read_dataverse_table(path, columns)
  if (!all(columns %in% names(values)) || !is.numeric(values$smokePM_pred)) {
    stop("Expected the Childs 10 km prediction columns and numeric PM2.5.")
  }
  day <- dataverse_dates(values$date)
  selected <- day %in% dates
  predictions <- data.frame(
    cell = match(as.character(values$grid_id_10km[selected]), ids),
    day = day[selected],
    value = values$smokePM_pred[selected]
  )
  if (anyNA(predictions$cell) || anyDuplicated(predictions[c("cell", "day")])) {
    stop("Childs predictions must match the 10 km grid once per cell and date.")
  }

  structure(list(grid = grid, predictions = predictions, dates = dates),
            class = "amadeus_childs")
}

#' Calculate Childs wildfire smoke PM2.5
#'
#' Extract daily values at locations. Return area-weighted means for
#' polygons and circular buffers.
#' @param from list. Output of [process_childs()].
#' @param locs data.frame, sf, or SpatVector. Locations. Data frames must
#'   contain `lon` and `lat`.
#' @param locs_id character(1). Site identifier column.
#' @param radius numeric(1). Buffer radius in metres. Defaults to zero.
#' @param .by_time character(1) or NULL. Optional temporal grouping for means.
#' @param geom FALSE, "sf", or "terra". Return geometry when requested.
#' @return A data.frame, sf, or SpatVector with the location ID, time, and
#'   smoke PM2.5 in micrograms per cubic metre. Locations outside the grid
#'   receive `NA`.
#' @author Insang Song
#' @seealso [process_childs()], [calculate_covariates()]
#' @examples
#' \dontrun{
#' calculate_childs(from, data.frame(site_id = "a", lon = -122, lat = 38))
#' }
#' @export
calculate_childs <- function(
  from, locs, locs_id = "site_id", radius = 0, .by_time = NULL, geom = FALSE
) {
  if (!inherits(from, "amadeus_childs")) {
    stop("`from` must be the output of `process_childs()`.")
  }
  checkmate::assert_number(radius, lower = 0, finite = TRUE)
  check_by_time(.by_time)
  sites <- calc_prepare_locs(from$grid, locs, locs_id, radius, geom)
  locations <- sites[[1L]]
  locations$site_row <- seq_len(nrow(locations))
  grid <- from$grid
  grid$cell_row <- seq_len(nrow(grid))
  if (terra::geomtype(locations) == "points") {
    joined <- terra::relate(locations, grid, "intersects", pairs = TRUE)
    joined <- joined[!duplicated(joined[, 1L]), , drop = FALSE]
    site <- joined[, 1L]
    cell <- joined[, 2L]
    area <- rep(1, length(site))
  } else {
    joined <- terra::intersect(locations[, "site_row"], grid[, "cell_row"])
    area <- terra::expanse(joined, unit = "m")
    selected <- is.finite(area) & area > 0
    site <- joined$site_row[selected]
    cell <- joined$cell_row[selected]
    area <- area[selected]
  }
  daily <- split(from$predictions, factor(from$predictions$day,
                                          levels = from$dates))
  out <- lapply(seq_along(from$dates), function(i) {
    pm <- numeric(nrow(grid))
    pm[daily[[i]]$cell] <- daily[[i]]$value
    usable <- !is.na(pm[cell])
    index <- site[usable]
    mean_pm <- rep(NA_real_, nrow(locations))
    if (length(index)) {
      sums <- rowsum(cbind(pm[cell[usable]] * area[usable], area[usable]), index)
      mean_pm[as.integer(rownames(sums))] <- sums[, 1L] / sums[, 2L]
    }
    result <- sites[[2L]]
    result$time <- rep(as.POSIXct(from$dates[i], tz = "UTC"), nrow(result))
    result[[paste0("smoke_pm25_", radius)]] <- mean_pm
    result
  })
  out <- as.data.frame(data.table::rbindlist(out))
  if (!is.null(.by_time)) {
    out <- calc_summarize_by(out, locs_id = locs_id, .by_time = .by_time)
    out$time <- as.POSIXct(out$time, tz = "UTC")
  }
  calc_return_locs(out, POSIXt = TRUE, geom = geom, crs = terra::crs(grid))
}
