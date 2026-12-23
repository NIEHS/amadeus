################################################################################
# Zhang et al. (2023) / Yang Liu lab daily ZCTA PM2.5.
################################################################################

#' Download Yang Liu lab wildfire smoke PM2.5
#'
#' Access the public 2007–2018 ZIP Code Tabulation Area (ZCTA) release on
#' Figshare. The archive contains one RDS per day and is about 6 GB.
#' @param directory_to_save character(1). Local destination directory.
#' @param acknowledgement logical(1). Must be `TRUE` to proceed.
#' @param download logical(1). Download the archive when `TRUE`. The default
#'   (`FALSE`) previews the published archive.
#' @param hash logical(1). Return the directory hash after downloading.
#' @param show_progress logical(1). Show download progress.
#' @param max_tries integer(1). Maximum attempts per request.
#' @param rate_limit numeric(1). Download request interval in seconds.
#' @return An invisible download preview or summary, or a visible hash.
#' @author Insang Song
#' @seealso [process_liu()], [calculate_liu()],
#'   [Figshare release](https://doi.org/10.6084/m9.figshare.25016510.v1).
#' @examples
#' \dontrun{
#' download_liu(tempdir(), acknowledgement = TRUE)
#' }
#' @export
download_liu <- function(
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
  url <- "https://ndownloader.figshare.com/files/44096090"
  filename <- "WF_ZIP_CODE_REPO.zip"
  directory_to_save <- path.expand(directory_to_save)
  if (!download) {
    return(invisible(download_preview(url, file.path(directory_to_save, filename))))
  }

  directory_to_save <- download_setup_dir(directory_to_save)
  result <- download_run(
    urls = url,
    destfiles = paste0(directory_to_save, filename),
    show_progress = show_progress,
    max_tries = max_tries,
    rate_limit = rate_limit
  )
  download_return(result, hash, directory_to_save)
}

#' Process Yang Liu lab wildfire smoke PM2.5
#'
#' Read the requested daily ZCTA predictions. The ZIP is indexed first so
#' only the requested daily members are extracted. Concentrations are in
#' micrograms per cubic metre.
#' @param path character(1). Path to the published ZIP, an extracted directory,
#'   or one daily `pred_YYYYDDD_zip.rds` file.
#' @param date character(1 or 2). Date or inclusive date range in YYYY-MM-DD
#'   format from 2007-01-01 through 2018-12-31.
#' @param variables character. Published columns to retain. The default is
#'   `"smoke.PM"`. Other options are `"total.PM"`, `"smoke.PM.pop.grid"`,
#'   `"total.PM.pop.grid"`, `"smoke.PM.pop.tract"`, `"total.PM.pop.tract"`,
#'   and `"smoke.PM.pop.tract.correct"`.
#' @param zcta character or integer vector, or NULL. Optional ZCTA identifiers
#'   to retain. Leading zeros are restored when needed.
#' @return A data.frame with `ZCTA5`, `time`, and the selected predictions.
#' @author Insang Song
#' @seealso [download_liu()], [calculate_liu()]
#' @examples
#' \dontrun{
#' process_liu("WF_ZIP_CODE_REPO.zip", "2018-11-08", zcta = "95969")
#' }
#' @export
process_liu <- function(path, date, variables = "smoke.PM", zcta = NULL) {
  checkmate::assert_string(path, min.chars = 1L)
  checkmate::assert_character(date, min.len = 1L, max.len = 2L, any.missing = FALSE)
  checkmate::assert_subset(variables, c(
    "total.PM", "smoke.PM", "total.PM.pop.grid", "smoke.PM.pop.grid",
    "total.PM.pop.tract", "smoke.PM.pop.tract", "smoke.PM.pop.tract.correct"
  ), empty.ok = FALSE)
  variables <- unique(variables)
  dates <- as.Date(date, format = "%Y-%m-%d")
  if (anyNA(dates) || any(format(dates, "%Y-%m-%d") != date) ||
      any(dates < as.Date("2007-01-01") |
                          dates > as.Date("2018-12-31"))) {
    stop("Select dates from 2007-01-01 through 2018-12-31.")
  }
  dates <- seq(min(dates), max(dates), by = "day")
  expected <- paste0("pred_", format(dates, "%Y%j"), "_zip.rds")

  zipped <- file.exists(path) && grepl("\\.zip$", path, ignore.case = TRUE)
  available <- if (zipped) {
    utils::unzip(path, list = TRUE)$Name
  } else if (dir.exists(path)) {
    list.files(path, recursive = TRUE, full.names = TRUE, pattern = "\\.rds$")
  } else {
    checkmate::assert_file_exists(path)
    path
  }
  available <- available[basename(available) %in% expected]
  if (anyDuplicated(basename(available))) {
    stop("Multiple Liu RDS files match the same date.")
  }
  position <- match(expected, basename(available))
  if (anyNA(position)) {
    stop("Missing Liu daily files for: ",
         paste(head(dates[is.na(position)], 5L), collapse = ", "), ".")
  }
  paths <- available[position]
  if (zipped) {
    extracted <- tempfile()
    dir.create(extracted)
    on.exit(unlink(extracted, recursive = TRUE), add = TRUE)
    utils::unzip(path, files = paths, exdir = extracted, junkpaths = TRUE)
    paths <- file.path(extracted, expected)
  }

  columns <- c("ZCTA5", variables)
  if (!is.null(zcta)) {
    zcta <- liu_zcta(zcta)
  }
  daily <- lapply(seq_along(paths), function(i) {
    values <- as.data.frame(readRDS(paths[i]))
    if (!all(columns %in% names(values)) ||
        !all(vapply(values[variables], is.numeric, logical(1)))) {
      stop("Unexpected Liu prediction columns in ", expected[i], ".")
    }
    values <- values[columns]
    values$ZCTA5 <- liu_zcta(values$ZCTA5)
    if (anyNA(values$ZCTA5) || anyDuplicated(values$ZCTA5)) {
      stop("Liu predictions must have one row per ZCTA and day.")
    }
    if (!is.null(zcta)) {
      values <- values[values$ZCTA5 %in% zcta, , drop = FALSE]
    }
    values$time <- rep(dates[i], nrow(values))
    values[c("ZCTA5", "time", variables)]
  })
  result <- as.data.frame(data.table::rbindlist(daily))
  attr(result, "liu_dates") <- dates
  result
}

#' Calculate Yang Liu lab ZCTA PM2.5 covariates
#'
#' Match locations to daily ZCTA predictions using a ZCTA column or a supplied
#' boundary layer. For polygon locations, calculate area-weighted means over
#' the parts that intersect ZCTAs with available predictions.
#' @param from data.frame. Output of [process_liu()].
#' @param locs data.frame, sf, or SpatVector. Locations with ZCTA identifiers,
#'   or points or polygons to match to `boundaries`. A point data frame uses
#'   `lon` and `lat`.
#' @param locs_id character(1). Location identifier column.
#' @param zcta_col character(1). ZCTA identifier column in `locs`.
#' @param boundaries character(1), sf, SpatVector, or NULL. ZCTA polygons
#'   used when `locs` lacks `zcta_col`. Supply boundaries appropriate for
#'   the released ZCTA codes.
#' @param boundary_id character(1). ZCTA identifier column in `boundaries`.
#' @param .by_time character(1) or NULL. Optional temporal grouping for means.
#' @param geom FALSE, "sf", or "terra". Return input geometry when requested.
#' @return A data.frame, sf, or SpatVector with one row per location and
#'   period. Unmatched predictions are `NA`.
#' @author Insang Song
#' @seealso [process_liu()], [calculate_covariates()]
#' @examples
#' \dontrun{
#' calculate_liu(from, data.frame(site_id = "a", ZCTA5 = "95969"))
#' }
#' @export
calculate_liu <- function(
  from, locs, locs_id = "site_id", zcta_col = "ZCTA5", boundaries = NULL,
  boundary_id = "ZCTA5", .by_time = NULL, geom = FALSE
) {
  dates <- attr(from, "liu_dates", exact = TRUE)
  if (is.null(dates)) {
    stop("`from` must be the output of `process_liu()`.")
  }
  check_by_time(.by_time)
  check_geom(geom)
  if (!locs_id %in% names(locs)) {
    stop("`locs` must contain the location identifier column.")
  }
  coordinates <- data.frame(as.data.frame(locs)[locs_id])
  crs <- "EPSG:4326"
  overlaps <- NULL
  if (zcta_col %in% names(locs)) {
    ids <- liu_zcta(as.data.frame(locs)[[zcta_col]])
    if (!identical(geom, FALSE)) {
      locations <- process_locs_vector(locs, crs, radius = 0)
      coordinates$geometry <- terra::as.data.frame(locations, geom = "WKT")$geometry
    }
  } else {
    if (is.null(boundaries)) {
      stop("Supply a ZCTA column in `locs` or give `boundaries`.")
    }
    if (!inherits(boundaries, "SpatVector")) {
      boundaries <- terra::vect(boundaries)
    }
    if (terra::geomtype(boundaries) != "polygons" ||
        !boundary_id %in% names(boundaries)) {
      stop("`boundaries` must be polygons with the specified ZCTA column.")
    }
    crs <- terra::crs(boundaries)
    sites <- calc_prepare_locs(boundaries, locs, locs_id, radius = 0, geom = geom)
    locations <- sites[[1L]]
    coordinates <- sites[[2L]]
    boundary_ids <- liu_zcta(as.data.frame(boundaries)[[boundary_id]])
    geometry_type <- terra::geomtype(locations)
    if (geometry_type == "points") {
      joined <- terra::relate(locations, boundaries, "intersects", pairs = TRUE)
      joined <- joined[!duplicated(joined[, 1L]), , drop = FALSE]
      ids <- rep(NA_character_, nrow(locations))
      ids[joined[, 1L]] <- boundary_ids[joined[, 2L]]
    } else if (geometry_type == "polygons") {
      locations$.liu_site <- seq_len(nrow(locations))
      boundaries$.liu_zcta <- boundary_ids
      joined <- terra::intersect(
        locations[, ".liu_site"], boundaries[, ".liu_zcta"]
      )
      overlaps <- data.frame(
        site = joined$.liu_site,
        zcta = joined$.liu_zcta,
        area = terra::expanse(joined, unit = "m")
      )
      overlaps <- overlaps[
        is.finite(overlaps$area) & overlaps$area > 0 & !is.na(overlaps$zcta), ,
        drop = FALSE
      ]
    } else {
      stop("ZCTA boundary matching requires point or polygon locations.")
    }
  }

  variables <- setdiff(names(from), c("ZCTA5", "time"))
  predictions <- split(from, factor(from$time, levels = dates))
  out <- lapply(seq_along(dates), function(i) {
    day <- predictions[[i]]
    if (is.null(overlaps)) {
      values <- day[match(ids, day$ZCTA5), variables, drop = FALSE]
    } else {
      zcta_values <- day[match(overlaps$zcta, day$ZCTA5), variables, drop = FALSE]
      values <- lapply(zcta_values, function(value) {
        present <- !is.na(value)
        means <- rep(NA_real_, nrow(coordinates))
        if (any(present)) {
          area <- overlaps$area[present]
          sums <- rowsum(
            cbind(value[present] * area, area), overlaps$site[present]
          )
          means[as.integer(rownames(sums))] <- sums[, 1L] / sums[, 2L]
        }
        means
      })
      values <- as.data.frame(values)
    }
    result <- coordinates
    result$time <- rep(as.POSIXct(dates[i], tz = "UTC"), nrow(result))
    cbind(result, values)
  })
  result <- as.data.frame(data.table::rbindlist(out))
  if (!is.null(.by_time)) {
    result <- calc_summarize_by(result, locs_id = locs_id, .by_time = .by_time)
    result$time <- as.POSIXct(result$time, tz = "UTC")
  }
  calc_return_locs(result, POSIXt = TRUE, geom = geom, crs = crs)
}

liu_zcta <- function(ids) {
  text <- as.character(ids)
  valid <- !is.na(text)
  if (any(!grepl("^[0-9]{1,5}$", text[valid]))) {
    stop("ZCTA codes must contain between one and five digits.")
  }
  text[valid] <- sprintf("%05d", as.integer(text[valid]))
  text
}
