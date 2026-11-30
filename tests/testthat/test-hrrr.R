################################################################################
##### unit and integration tests for NOAA HRRR functions

################################################################################
testthat::test_that(
  "calculate_hrrr(radius = 0/1000): retains short names when merging levels",
  {
    locs <- sf::st_as_sf(
      data.frame(site_id = "site", x = 0, y = 0),
      coords = c("x", "y"), crs = 3857
    )
    cases <- expand.grid(
      level = c("10MAGL", "80MAGL"),
      radius = c(0, 1000),
      stringsAsFactors = FALSE
    )
    columns <- c(
      "ugrd_10magl_0", "ugrd_80magl_0",
      "ugrd_10magl_1000", "ugrd_80magl_1000"
    )
    times <- as.POSIXct(
      c("2021-05-04 00:00:00", "2021-05-04 01:00:00"), tz = "UTC"
    )

    for (by_time in list(NULL, "day")) {
      results <- lapply(seq_len(nrow(cases)), function(i) {
        from <- terra::rast(
          nrows = 2, ncols = 2, nlyrs = 2,
          xmin = -2000, xmax = 2000, ymin = -2000, ymax = 2000,
          crs = "EPSG:3857"
        )
        values <- c(2, 6) + if (cases$level[i] == "80MAGL") 10 else 0
        terra::values(from) <- matrix(rep(values, each = 4), ncol = 2)
        names(from) <- paste0(
          "UGRD_", cases$level[i], "_20210504_", c("0000", "0100")
        )
        terra::time(from) <- times
        result <- calculate_hrrr(
          from, locs = locs, locs_id = "site_id", radius = cases$radius[i],
          .by_time = by_time
        )

        expected <- if (is.null(by_time)) values else mean(values)
        expected_times <- if (is.null(by_time)) times else times[1]
        testthat::expect_named(
          result, c("site_id", "time", "level", columns[i])
        )
        testthat::expect_equal(result[[columns[i]]], expected)
        testthat::expect_identical(result$time, expected_times)
        testthat::expect_identical(
          result$level, rep(cases$level[i], length(expected))
        )
        result[, setdiff(names(result), "level"), drop = FALSE]
      })

      merged <- Reduce(
        function(x, y) merge(x, y, by = c("site_id", "time")), results
      )
      testthat::expect_named(merged, c("site_id", "time", columns))
      testthat::expect_equal(nrow(merged), if (is.null(by_time)) 2L else 1L)
    }
  }
)

################################################################################
testthat::test_that(
  "process_hrrr(path = positional, accumulation = 1): preserves argument binding",
  {
    testthat::local_mocked_bindings(
      stack_hourly = function(paths, extent, variable, short) {
        list(paths = paths, extent = extent, variable = variable, short = short)
      },
      .package = "amadeus"
    )
    path <- withr::local_tempdir()
    files <- file.path(
      path,
      c(
        "hrrr.20210504.t00z.wrfsfcf00.grib2",
        "hrrr.20210504.t00z.wrfsfcf02.grib2"
      )
    )
    file.create(files)
    extent <- c(-100, -90, 30, 40)
    reference <- "SFC=Ground or water surface; Total precipitation [kg/(m^2)]"
    hourly <- "SFC=Ground or water surface; 01 hr Total precipitation [kg/(m^2)]"

    result <- process_hrrr("2021-05-04", reference, 0, path, extent)
    testthat::expect_identical(result$paths, files[1])
    testthat::expect_identical(result$extent, extent)
    testthat::expect_identical(result$variable, reference)
    testthat::expect_identical(result$short, "APCP_SFC")

    result <- process_hrrr(
      "2021-05-04", hourly, 2, path, extent, accumulation = 1
    )
    testthat::expect_identical(result$paths, files[2])
    testthat::expect_identical(result$extent, extent)
    testthat::expect_identical(result$variable, hourly)
    testthat::expect_identical(result$short, "APCP_SFC")
  }
)

################################################################################
testthat::test_that("download_hrrr(download = FALSE): warns about deprecation", {
  testthat::local_mocked_bindings(
    download_run = function(...) stop("Unexpected download in preview mode"),
    .package = "amadeus"
  )
  directory_to_save <- withr::local_tempdir()
  testthat::expect_warning(
    suppressMessages(
      download_hrrr(
        date = "2021-05-04",
        product = "2d surface",
        cycle_runtime = 0L,
        forecast_hour = 0L,
        directory_to_save = directory_to_save,
        acknowledgement = TRUE,
        download = FALSE
      )
    ),
    regexp = "download=FALSE is deprecated"
  )
})

testthat::test_that("download_hrrr (expected errors)", {
  # input year instead of date
  testthat::expect_error(
    download_hrrr(
      date = "2021",
      product = "2d surface",
      sector = "conus",
      cycle_runtime = 0:4L,
      forecast_hour = 1:5L,
      acknowledgement = TRUE,
      directory_to_save = testthat::test_path("..", "testdata/", "")
    ),
    regexp = "chr_dates.*exactly 10 characters"
  )
  # invalid cycle runtime (out of bounds)
  testthat::expect_error(
    download_hrrr(
      date = "2021-05-04",
      product = "2d surface",
      sector = "conus",
      cycle_runtime = 25L,
      forecast_hour = 1:5L,
      acknowledgement = TRUE,
      directory_to_save = testthat::test_path("..", "testdata/", "")
    ),
    regexp = "cycle_runtime.*<= 23"
  )
  # invalid cycle runtime (character)
  testthat::expect_error(
    download_hrrr(
      date = "2021-05-04",
      product = "2d surface",
      sector = "conus",
      cycle_runtime = "four",
      forecast_hour = 1:5L,
      acknowledgement = TRUE,
      directory_to_save = testthat::test_path("..", "testdata/", "")
    ),
    regexp = "cycle_runtime.*type 'integerish'"
  )

  # invalid forecast hour (out of bounds)
  testthat::expect_error(
    download_hrrr(
      date = "2021-05-04",
      product = "2d surface",
      sector = "conus",
      cycle_runtime = 4L,
      forecast_hour = 500L,
      acknowledgement = TRUE,
      directory_to_save = testthat::test_path("..", "testdata/", "")
    ),
    regexp = "forecast_hour.*<= 48"
  )

  # invalid forecast hour (character)
  testthat::expect_error(
    download_hrrr(
      date = "2021-05-04",
      product = "2d surface",
      sector = "conus",
      cycle_runtime = 4L,
      forecast_hour = "five",
      acknowledgement = TRUE,
      directory_to_save = testthat::test_path("..", "testdata/", "")
    ),
    regexp = "forecast_hour.*type 'integerish'"
  )

  # unknown product
  testthat::expect_error(
    download_hrrr(
      date = "2021-05-04",
      product = "4d spacetime",
      sector = "conus",
      cycle_runtime = 4L,
      forecast_hour = 5L,
      acknowledgement = TRUE,
      directory_to_save = testthat::test_path("..", "testdata/", "")
    ),
    regexp = "chr_product.*element of set"
  )

  # unknown sector
  testthat::expect_error(
    download_hrrr(
      date = "2021-05-04",
      product = "2d surface",
      sector = "europe",
      cycle_runtime = 4L,
      forecast_hour = 5L,
      acknowledgement = TRUE,
      directory_to_save = testthat::test_path("..", "testdata/", "")
    ),
    regexp = "chr_sector.*element of set"
  )
})

testthat::test_that("download_hrrr mock download with hash", {
  testthat::local_mocked_bindings(
    download_run_method = function(...) invisible(NULL),
    download_hash = function(hash, dir) if (isTRUE(hash)) "fakehash" else NULL,
    .package = "amadeus"
  )
  withr::with_tempdir({
    result <- suppressWarnings(
      suppressMessages(
        download_hrrr(
          date = "2021-05-04",
          product = "2d surface",
          sector = "conus",
          cycle_runtime = 0L,
          forecast_hour = 1L,
          directory_to_save = ".",
          acknowledgement = TRUE,
          hash = TRUE
        )
      )
    )
    testthat::expect_equal(result, "fakehash")
  })
})
