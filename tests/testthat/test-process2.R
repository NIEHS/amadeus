################################################################################
# Tests for spatial preparation, path resolution, and hourly raster stacking.

testthat::test_that(
  "is_date_proper(instr = dates/invalid text): validates date formatting",
  {
    for (date in list(
      "2018-01-01", as.Date("2018-01-01"),
      as.POSIXct("2018-01-01", tz = "UTC")
    )) {
      testthat::expect_null(is_date_proper(date))
    }
    # try() in the helper prints its caught parse error before the final error.
    utils::capture.output(
      testthat::expect_error(
        is_date_proper("not-a-date"), regexp = "instr does not conform"
      ),
      type = "message"
    )
  }
)

testthat::test_that(
  "process_locs_sf(locs = sf/SpatVector/data.frame): projects the same sites",
  {
    points <- fixture_points(n = 3L)
    points_sf <- sf::st_as_sf(points)
    expected <- sf::st_transform(points_sf, 3857)
    for (locs in list(
      points_sf, points, as.data.frame(points),
      data.table::as.data.table(as.data.frame(points))
    )) {
      result <- process_locs_sf(locs, "EPSG:3857", radius = 0)
      testthat::expect_s3_class(result, "sf")
      testthat::expect_identical(result$site_id, points_sf$site_id)
      testthat::expect_identical(sf::st_crs(result)$epsg, 3857L)
      testthat::expect_equal(
        sf::st_coordinates(result), sf::st_coordinates(expected)
      )
      testthat::expect_equal(result$lon, points_sf$lon)
      testthat::expect_equal(result$lat, points_sf$lat)
    }
  }
)

testthat::test_that(
  "process_locs_sf(locs = empty): retains an empty result in the target CRS",
  {
    points <- fixture_points(n = 2L)
    for (locs in list(
      sf::st_as_sf(points)[0, ], points[0, ], as.data.frame(points)[0, ]
    )) {
      # sf may warn while computing bounds for an empty coordinate table.
      result <- suppressWarnings(process_locs_sf(locs, "EPSG:3857", radius = 0))
      testthat::expect_s3_class(result, "sf")
      testthat::expect_equal(nrow(result), 0L)
      testthat::expect_identical(sf::st_crs(result)$epsg, 3857L)
    }
  }
)

testthat::test_that(
  "process_locs_sf(locs = invalid): rejects unsupported input and coordinates",
  {
    testthat::expect_error(
      process_locs_sf(list(lon = 0, lat = 0), "EPSG:3857", 0),
      regexp = "not a `sf`, `SpatVector`, or `data.frame`"
    )
    testthat::expect_error(
      process_locs_sf(data.frame(site_id = "missing"), "EPSG:3857", 0),
      regexp = "undefined columns"
    )
  }
)

testthat::test_that(
  "process_locs_vector(locs = empty sf): returns an empty projected vector",
  {
    locs <- sf::st_as_sf(fixture_points(n = 2L))[0, ]
    result <- process_locs_vector(locs, "EPSG:3857", radius = 0)
    testthat::expect_s4_class(result, "SpatVector")
    testthat::expect_equal(nrow(result), 0L)
    testthat::expect_true(sf::st_crs(terra::crs(result)) == sf::st_crs(3857))
  }
)

testthat::test_that(
  "process_locs_radius_sf(radius = 0/1000): keeps sites or buffers in metres",
  {
    points <- sf::st_transform(sf::st_as_sf(fixture_points(n = 2L)), 3857)
    s2 <- sf::sf_use_s2()
    testthat::expect_identical(process_locs_radius_sf(points, 0), points)
    result <- process_locs_radius_sf(points, 1000)
    testthat::expect_s3_class(result, "sf")
    testthat::expect_identical(result$site_id, points$site_id)
    testthat::expect_true(sf::st_crs(result) == sf::st_crs(points))
    testthat::expect_identical(
      as.character(sf::st_geometry_type(result)), rep("POLYGON", 2)
    )
    testthat::expect_equal(
      as.numeric(sf::st_area(result)), rep(pi * 1000^2, 2), tolerance = 1e-4
    )
    testthat::expect_equal(
      sf::st_coordinates(sf::st_centroid(sf::st_geometry(result))),
      sf::st_coordinates(points), tolerance = 1e-6
    )
    testthat::expect_identical(sf::sf_use_s2(), s2)
  }
)

################################################################################
# Resolve actual files from the bundled GRIB fixtures.
testthat::test_that(
  "resolve_paths(date = range): filters HRRR files and removes duplicate paths",
  {
    path <- testthat::test_path("..", "testdata", "hrrr")
    expected <- file.path(path, "hrrr.20180101.t00z.wrfsfcf00.grib2")
    result <- resolve_paths(
      date = c("2018-01-02", "2018-01-01"), path = c(path, path),
      pattern = "wrfsfcf00[.]grib2$", hyphen = FALSE
    )
    testthat::expect_identical(result, expected)
    testthat::expect_error(
      resolve_paths("2018-01-02", path, "[.]grib2$", hyphen = FALSE),
      regexp = "No files matched to dates and arguments"
    )
    testthat::expect_error(
      resolve_paths("2018-01-01", path, "[.]nc$", hyphen = FALSE),
      regexp = "No files matched to dates and arguments"
    )
  }
)

testthat::test_that(
  "resolve_paths(hyphen = TRUE): filters dates without recursion",
  {
    source <- testthat::test_path(
      "..", "testdata", "hrrr", "hrrr.20180101.t00z.wrfsfcf00.grib2"
    )
    path <- withr::local_tempdir()
    dir.create(file.path(path, "nested"))
    expected <- file.path(path, "sample-2018-01-01.grib2")
    file.copy(source, expected)
    file.copy(source, file.path(path, "sample-2018-01-02.grib2"))
    file.copy(source, file.path(path, "nested", "sample-2018-01-01.grib2"))
    testthat::expect_identical(
      resolve_paths("2018-01-01", path, "[.]grib2$"), expected
    )
  }
)

testthat::test_that(
  "info_resolve_paths(path = files/directories): expands unique files",
  {
    source <- testthat::test_path("..", "testdata", "hrrr")
    files <- file.path(source, c(
      "hrrr.20180101.t00z.wrfsfcf00.grib2",
      "hrrr.20180101.t00z.wrfsfcf01.grib2"
    ))
    result <- info_resolve_paths(
      c(files[2], source, files[2], file.path(source, "missing.grib2")),
      pattern = "[.]GRIB2$", source_name = "HRRR"
    )
    testthat::expect_identical(result, files[c(2, 1)])

    path <- withr::local_tempdir()
    dir.create(file.path(path, "nested"))
    nested <- file.path(path, "nested", basename(files[1]))
    file.copy(files[1], nested)
    testthat::expect_identical(
      info_resolve_paths(path, "[.]grib2$", "HRRR"), nested
    )
  }
)

testthat::test_that(
  "info_resolve_paths(path/pattern = invalid): reports invalid searches",
  {
    path <- testthat::test_path("..", "testdata", "hrrr")
    for (invalid in list(NULL, character(), NA_character_, 1)) {
      testthat::expect_error(
        info_resolve_paths(invalid, "[.]grib2$"),
        regexp = "path.*non-empty character vector"
      )
    }
    for (invalid in list(NULL, character(), c("a", "b"), "", 1)) {
      testthat::expect_error(
        info_resolve_paths(path, invalid),
        regexp = "pattern.*single non-empty character string"
      )
    }
    testthat::expect_error(
      info_resolve_paths(path, "[.]nc$", "netCDF"),
      regexp = "No netCDF files were found"
    )
  }
)

################################################################################
# Parse collection and time fields without requiring a remote dataset.
testthat::test_that(
  "process_collection(path = MERRA2/FWI): parses collections and dates",
  {
    merra <- testthat::test_path(
      "..", "testdata", "merra2", "inst1_2d_int_Nx",
      "MERRA2_400.inst1_2d_int_Nx.20180101.nc4"
    )
    testthat::expect_identical(
      process_collection(merra, source = "merra2", collection = TRUE),
      "inst1_2d_int_Nx"
    )
    testthat::expect_identical(
      process_collection(merra, source = "MERRA2", date = TRUE), "20180101"
    )
    # This helper parses filenames only; FWI does not need a downloaded file.
    fwi <- "FWI.MERRA2.CORRECTED.Daily.Default.20240811.nc"
    testthat::expect_identical(
      process_collection(fwi, source = "merra2", collection = TRUE),
      "globalfwi_merra2_corrected_daily"
    )
    testthat::expect_identical(
      process_collection(fwi, source = "MERRA2", date = TRUE), "20240811"
    )
    testthat::expect_identical(
      process_collection(fwi, source = "merra", datetime = TRUE), "20240811"
    )
  }
)

################################################################################
# Read real hourly files, including a window and deliberately reversed times.
testthat::test_that(
  "stack_hourly(paths = reversed GRIBs): selects and windows one field",
  {
    withr::local_envvar(TZ = "UTC")
    paths <- testthat::test_path("..", "testdata", "hrrr", c(
      "hrrr.20180101.t00z.wrfsfcf01.grib2",
      "hrrr.20180101.t00z.wrfsfcf00.grib2"
    ))
    originals <- lapply(paths, function(path) {
      terra::rast(path, md = FALSE)[[1]]
    })
    extent <- as.vector(terra::ext(originals[[1]]))
    extent[1] <- extent[1] + terra::res(originals[[1]])[1]
    extent[4] <- extent[4] - terra::res(originals[[1]])[2]
    info <- metadata_hrrr("TMP_2MAGL")
    result <- stack_hourly(
      paths = paths, extent = extent,
      variable = tolower(info$layer_name), short = info$short_name
    )
    testthat::expect_s4_class(result, "SpatRaster")
    testthat::expect_equal(dim(result), c(2L, 2L, 2L))
    testthat::expect_equal(as.vector(terra::ext(result)), extent)
    testthat::expect_identical(names(result), c(
      "TMP_2MAGL_20180101_0100", "TMP_2MAGL_20180101_0000"
    ))
    testthat::expect_equal(
      terra::time(result),
      as.POSIXct(c("2018-01-01 01:00:00", "2018-01-01 00:00:00"), tz = "UTC")
    )
    expected <- do.call(cbind, lapply(originals, function(layer) {
      terra::values(terra::crop(layer, terra::ext(extent)))[, 1]
    }))
    testthat::expect_equal(unname(terra::values(result)), expected)
  }
)
