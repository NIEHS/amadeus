################################################################################
# Tests for the sf/mirai calculation helpers using the bundled HRRR cells.

calc2_hrrr_fixture <- function() {
  withr::local_envvar(TZ = "UTC", .local_envir = parent.frame())
  from <- process_hrrr(
    date = "2018-01-01",
    variable = metadata_hrrr("TMP_2MAGL")$layer_name,
    forecast_hour = 0L,
    path = testthat::test_path("..", "testdata", "hrrr")
  )
  cells <- c(9L, 1L, 5L)
  locs <- sf::st_as_sf(
    data.frame(
      site_id = c("last", "first", "middle"),
      terra::xyFromCell(from, cells)
    ),
    coords = c("x", "y"), crs = terra::crs(from)
  )
  list(from = from, locs = locs, cells = cells)
}

################################################################################
# Prepare locations and retain their identifiers and geometry.
testthat::test_that(
  "calc_prepare_locs2(geom = FALSE/sf/terra): retains IDs and geometry",
  {
    fixture <- calc2_hrrr_fixture()
    fixture$locs$unused <- seq_len(nrow(fixture$locs))
    for (geom in list(FALSE, "sf", "terra")) {
      for (radius in c(0, 250)) {
        result <- calc_prepare_locs2(
          fixture$from, fixture$locs, "site_id", radius, geom
        )
        testthat::expect_length(result, 2L)
        testthat::expect_s3_class(result[[1]], "sf")
        testthat::expect_s3_class(result[[2]], "data.frame")
        testthat::expect_identical(result[[2]]$site_id, fixture$locs$site_id)
        testthat::expect_true(
          sf::st_crs(result[[1]]) == sf::st_crs(fixture$locs)
        )
        if (identical(geom, FALSE)) {
          testthat::expect_named(result[[2]], "site_id")
        } else {
          testthat::expect_named(result[[2]], c("site_id", "geometry"))
          restored <- sf::st_as_sfc(
            result[[2]]$geometry, crs = sf::st_crs(result[[1]])
          )
          testthat::expect_equal(
            sf::st_coordinates(restored),
            sf::st_coordinates(result[[1]]), tolerance = 1e-6
          )
        }
        if (radius == 0) {
          testthat::expect_identical(
            sf::st_geometry(result[[1]]), sf::st_geometry(fixture$locs)
          )
        } else {
          testthat::expect_equal(
            as.numeric(sf::st_area(result[[1]])),
            rep(pi * radius^2, nrow(fixture$locs)), tolerance = 1e-4
          )
        }
      }
    }
  }
)

testthat::test_that(
  "calc_prepare_locs2(locs = empty SpatVector): recovers the ID column",
  {
    fixture <- calc2_hrrr_fixture()
    locs <- terra::vect(fixture$locs)[0, ]
    for (geom in list(FALSE, "sf")) {
      result <- calc_prepare_locs2(fixture$from, locs, "site_id", 0, geom)
      testthat::expect_s3_class(result[[1]], "sf")
      testthat::expect_equal(nrow(result[[1]]), 0L)
      testthat::expect_equal(nrow(result[[2]]), 0L)
      testthat::expect_identical(result[[2]]$site_id, character())
      testthat::expect_true(sf::st_crs(result[[1]]) == sf::st_crs(fixture$locs))
      testthat::expect_named(
        result[[2]], if (identical(geom, FALSE)) "site_id" else
          c("site_id", "geometry")
      )
    }
  }
)

testthat::test_that(
  "calc_prepare_locs2(locs_id = missing): rejects unavailable identifiers",
  {
    fixture <- calc2_hrrr_fixture()
    testthat::expect_error(
      calc_prepare_locs2(fixture$from, fixture$locs, "missing", 0),
      regexp = "locs_id.*subset"
    )
    testthat::expect_error(
      calc_prepare_locs2(fixture$from, fixture$locs, "site_id", 0, "invalid"),
      regexp = "geom"
    )
  }
)

testthat::test_that(
  "calc_prepare_locs2(locs = dropped rows): rejects ambiguous ID recovery",
  {
    fixture <- calc2_hrrr_fixture()
    prepared <- fixture$locs[1, , drop = FALSE]
    prepared$site_id <- NULL
    # Normal sf/terra conversions preserve rows. Simulate a conversion losing
    # both identifiers and rows to test this defensive error explicitly.
    testthat::local_mocked_bindings(
      process_locs_sf = function(...) prepared,
      .package = "amadeus"
    )
    testthat::expect_error(
      calc_prepare_locs2(fixture$from, fixture$locs, "site_id", 0),
      regexp = "could not be reconstructed because row counts differ"
    )
  }
)

################################################################################
# Real file-backed raster reconstruction and validation.
testthat::test_that(
  "calc_unwrap(x = GRIB without time): preserves cleared time and metadata",
  {
    layer <- calc2_hrrr_fixture()$from
    terra::time(layer) <- NULL
    terra::depth(layer) <- 2
    names(layer) <- "temperature"
    restored <- calc_unwrap(unserialize(serialize(calc_wrap(layer), NULL)))
    testthat::expect_s4_class(restored, "SpatRaster")
    testthat::expect_equal(terra::values(restored), terra::values(layer))
    testthat::expect_identical(names(restored), "temperature")
    testthat::expect_false(terra::timeInfo(restored)$time)
    testthat::expect_identical(terra::units(restored), terra::units(layer))
    testthat::expect_equal(terra::depth(restored), terra::depth(layer))
  }
)

testthat::test_that(
  "calc_unwrap(x = changed source): rejects a different raster grid",
  {
    layer <- calc2_hrrr_fixture()$from
    path <- withr::local_tempfile(fileext = ".tif")
    source <- terra::writeRaster(layer, path)
    packed <- calc_wrap(source)
    replacement <- terra::rast(
      nrows = 6, ncols = 6,
      extent = terra::ext(layer), crs = terra::crs(layer)
    )
    terra::values(replacement) <- seq_len(terra::ncell(replacement))
    terra::writeRaster(replacement, path, overwrite = TRUE)
    testthat::expect_error(
      calc_unwrap(packed),
      regexp = "Worker raster geometry differs from the original layer"
    )
  }
)

testthat::test_that(
  "calc_wrap(x = multilayer raster): rejects an ambiguous band selection",
  {
    layer <- calc2_hrrr_fixture()$from
    testthat::expect_error(calc_wrap(c(layer, layer)), regexp = "TRUE")
    testthat::expect_null(calc_unwrap(calc_wrap(NULL)))
  }
)

################################################################################
# Extraction with real GRIB values, weights, and serialized worker inputs.
testthat::test_that(
  "calc_extract2(mirai = FALSE/TRUE): preserves weighted point values and IDs",
  {
    fixture <- calc2_hrrr_fixture()
    weights <- terra::rast(fixture$from)
    terra::values(weights) <- seq_len(terra::ncell(weights))
    expected <- terra::values(fixture$from)[fixture$cells, 1]
    for (weighted in c(FALSE, TRUE)) {
      for (packed in c(FALSE, TRUE)) {
        layer <- fixture$from
        weight_layer <- if (weighted) weights else NULL
        if (packed) {
          layer <- unserialize(serialize(calc_wrap(layer), NULL))
          weight_layer <- unserialize(serialize(calc_wrap(weight_layer), NULL))
        }
        # Calling with packed inputs also checks worker-only code in the main
        # R process, where coverage counters can record it.
        result <- calc_extract2(
          layer = layer, dataset = "hrrr",
          locs_vector = fixture$locs,
          locs_df = data.frame(site_id = fixture$locs$site_id),
          variable = c(1, 2), time = c(3, 4), time_type = "hour",
          radius = 0, level = 2, weights_prepared = weight_layer,
          fun_extract = if (weighted) "weighted_mean" else "mean",
          mirai = packed
        )
        testthat::expect_named(
          result, c("site_id", "time", "level", "tmp_2magl_0")
        )
        testthat::expect_identical(result$site_id, fixture$locs$site_id)
        # exactextractr may read GRIB values at single precision.
        testthat::expect_equal(result$tmp_2magl_0, expected, tolerance = 1e-6)
        testthat::expect_identical(result$level, rep("2MAGL", 3))
        testthat::expect_equal(
          as.POSIXct(result$time),
          rep(as.POSIXct("2018-01-01", tz = "UTC"), 3)
        )
      }
    }
  }
)

testthat::test_that(
  "calc_worker_mirai(weights = raster): computes polygon means and sums",
  {
    testthat::skip_if(mirai::daemons_set(), "An existing daemon pool is active")
    fixture <- calc2_hrrr_fixture()
    region <- terra::as.polygons(terra::ext(fixture$from))
    terra::crs(region) <- terra::crs(fixture$from)
    region$site_id <- "region"
    weights <- terra::rast(fixture$from)
    weight_values <- seq_len(terra::ncell(weights))
    terra::values(weights) <- weight_values
    values <- terra::values(fixture$from)[, 1]
    cases <- list(
      list(weights = NULL, fun = "mean", expected = mean(values)),
      list(weights = weights, fun = "mean",
           expected = stats::weighted.mean(values, weight_values)),
      list(weights = weights, fun = "sum",
           expected = sum(values * weight_values))
    )
    for (case in cases) {
      result <- calc_worker_mirai(
        dataset = "hrrr", from = fixture$from, locs = region,
        locs_id = "site_id", radius = 0, geom = "sf",
        variable = c(1, 2), time = c(3, 4), time_type = "hour", level = 2,
        fun = case$fun, weights = case$weights
      )
      testthat::expect_identical(result$site_id, "region")
      testthat::expect_equal(
        result$tmp_2magl_0, case$expected, tolerance = 1e-6
      )
      testthat::expect_match(result$geometry, "^POLYGON")
      testthat::expect_identical(result$level, "2MAGL")
    }
  }
)

testthat::test_that(
  "calc_worker_mirai(level = NULL): preserves layer, site, and time order",
  {
    testthat::skip_if(mirai::daemons_set(), "An existing daemon pool is active")
    fixture <- calc2_hrrr_fixture()
    values <- terra::values(fixture$from)[, 1]
    from <- c(fixture$from, fixture$from)
    terra::values(from) <- cbind(values, values + 10)
    names(from) <- c("temperature_20180101_0000", "temperature_20180101_0100")
    times <- as.POSIXct(
      c("2018-01-01 00:00:00", "2018-01-01 01:00:00"), tz = "UTC"
    )
    terra::time(from) <- times
    result <- calc_worker_mirai(
      dataset = "hrrr", from = from, locs = fixture$locs,
      locs_id = "site_id", radius = 0, geom = FALSE,
      variable = 1, time = c(2, 3), time_type = "hour"
    )
    testthat::expect_named(result, c("site_id", "time", "temperature_0"))
    testthat::expect_identical(result$site_id, rep(fixture$locs$site_id, 2))
    testthat::expect_equal(as.POSIXct(result$time), rep(times, each = 3))
    testthat::expect_equal(
      result$temperature_0,
      c(values[fixture$cells], values[fixture$cells] + 10)
    )
  }
)

testthat::test_that(
  "calc_worker_mirai(time_type = timeless): omits time and level columns",
  {
    testthat::skip_if(mirai::daemons_set(), "An existing daemon pool is active")
    fixture <- calc2_hrrr_fixture()
    names(fixture$from) <- "temperature"
    terra::time(fixture$from) <- NULL
    result <- calc_worker_mirai(
      dataset = "skip", from = fixture$from, locs = fixture$locs,
      locs_id = "site_id", radius = 0, geom = FALSE,
      variable = 1, time = NULL, time_type = "timeless"
    )
    testthat::expect_named(result, c("site_id", "temperature_0"))
    testthat::expect_identical(result$site_id, fixture$locs$site_id)
    testthat::expect_equal(
      result$temperature_0, terra::values(fixture$from)[fixture$cells, 1]
    )
  }
)

testthat::test_that(
  "calc_extract2(locs_vector = MULTIPOINT): repeats IDs for each cell",
  {
    fixture <- calc2_hrrr_fixture()
    locs <- sf::st_sf(
      site_id = c("A", "B"),
      geometry = sf::st_sfc(
        sf::st_multipoint(terra::xyFromCell(fixture$from, c(1, 2))),
        sf::st_multipoint(terra::xyFromCell(fixture$from, c(5, 9))),
        crs = sf::st_crs(fixture$locs)
      )
    )
    result <- calc_extract2(
      layer = fixture$from, dataset = "hrrr", locs_vector = locs,
      locs_df = data.frame(site_id = locs$site_id),
      variable = c(1, 2), time = c(3, 4), time_type = "hour", level = 2,
      radius = 0, weights_prepared = NULL, fun_extract = "mean", mirai = FALSE
    )
    testthat::expect_identical(result$site_id, c("A", "A", "B", "B"))
    testthat::expect_equal(
      result$tmp_2magl_0, terra::values(fixture$from)[c(1, 2, 5, 9), 1]
    )
  }
)

testthat::test_that(
  "calc_extract2(time = unreadable metadata): falls back to the layer name",
  {
    fixture <- calc2_hrrr_fixture()
    expected <- terra::values(fixture$from)[fixture$cells, 1]
    # A valid raster normally has readable time metadata. Keep real extraction
    # while simulating only the metadata accessor failure handled here.
    testthat::local_mocked_bindings(
      time = function(...) stop("Time metadata unavailable"),
      .package = "terra"
    )
    result <- calc_extract2(
      layer = fixture$from, dataset = "hrrr", locs_vector = fixture$locs,
      locs_df = data.frame(site_id = fixture$locs$site_id),
      variable = c(1, 2), time = c(3, 4), time_type = "hour", level = 2,
      radius = 0, weights_prepared = NULL, fun_extract = "mean", mirai = FALSE
    )
    testthat::expect_equal(result$tmp_2magl_0, expected)
    testthat::expect_equal(
      as.POSIXct(result$time), rep(as.POSIXct("2018-01-01", tz = "UTC"), 3)
    )
  }
)
