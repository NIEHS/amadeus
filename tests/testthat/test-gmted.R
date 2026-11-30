################################################################################
##### unit and integration tests for USGS GMTED functions

################################################################################
##### download_gmted
testthat::test_that(
  "download_gmted(statistic = vector, resolution = vector): downloads all pairs",
  {
    directory_to_save <- withr::local_tempdir()
    statistic <- c("Mean Statistic", "Maximum Statistic")
    resolution <- c("7.5 arc-seconds", "15 arc-seconds", "30 arc-seconds")
    files <- c(
      "mn75_grd.zip", "mx75_grd.zip", "mn15_grd.zip",
      "mx15_grd.zip", "mn30_grd.zip", "mx30_grd.zip"
    )
    preview <- suppressWarnings(suppressMessages(download_gmted(
      statistic = statistic,
      resolution = resolution,
      directory_to_save = directory_to_save,
      acknowledgement = TRUE,
      download = FALSE
    )))
    testthat::expect_equal(preview$n_files, 6L)
    testthat::expect_identical(
      preview$urls,
      paste0(
        "https://edcintl.cr.usgs.gov/downloads/sciweb1/shared/topo/",
        "downloads/GMTED/Grid_ZipFiles/", files
      )
    )
    testthat::expect_identical(
      preview$destfiles,
      file.path(directory_to_save, "zip_files", paste0("gmted2010_", files))
    )

    testthat::local_mocked_bindings(
      download_run = function(urls, destfiles, ...) {
        testthat::expect_identical(urls, preview$urls)
        testthat::expect_identical(destfiles, preview$destfiles)
        list(success = length(urls), failed = 0L, skipped = 0L)
      },
      download_unzip = function(file_name, ...) {
        testthat::expect_identical(file_name, preview$destfiles)
      },
      .package = "amadeus"
    )
    result <- download_gmted(
      statistic = statistic,
      resolution = resolution,
      directory_to_save = directory_to_save,
      acknowledgement = TRUE
    )
    testthat::expect_identical(result$success, 6L)
  }
)

testthat::test_that(
  "download_gmted(statistic = repeated, resolution = repeated): deduplicates",
  {
    result <- suppressWarnings(suppressMessages(download_gmted(
      statistic = c(
        "Mean Statistic", "Mean", "Maximum Statistic", "Mean Statistic"
      ),
      resolution = c("30 arc-seconds", "30", "15", "15 arc-seconds"),
      directory_to_save = withr::local_tempdir(),
      acknowledgement = TRUE,
      download = FALSE
    )))
    files <- c("mn30_grd.zip", "mx30_grd.zip", "mn15_grd.zip", "mx15_grd.zip")

    testthat::expect_identical(result$n_files, 4L)
    testthat::expect_identical(basename(result$urls), files)
    testthat::expect_identical(
      basename(result$destfiles), paste0("gmted2010_", files)
    )
  }
)

testthat::test_that(
  "download_gmted(statistic/resolution = omitted): selects all omitted values",
  {
    directory_to_save <- withr::local_tempdir()
    preview <- function(...) {
      suppressWarnings(suppressMessages(download_gmted(
        ...,
        directory_to_save = directory_to_save,
        acknowledgement = TRUE,
        download = FALSE
      )))
    }
    statistics <- c("be", "ds", "md", "mi", "mn", "mx", "sd")
    expected <- list(
      both = c(
        paste0(statistics, "75_grd.zip"),
        paste0(statistics, "15_grd.zip"),
        paste0(statistics, "30_grd.zip")
      ),
      statistic = paste0(statistics, "15_grd.zip"),
      resolution = c("mn75_grd.zip", "mn15_grd.zip", "mn30_grd.zip")
    )
    results <- list(
      both = preview(),
      statistic = preview(resolution = "15 arc-seconds"),
      resolution = preview(statistic = "Mean Statistic")
    )

    for (name in names(results)) {
      result <- results[[name]]
      files <- expected[[name]]
      testthat::expect_identical(result$n_files, length(files))
      testthat::expect_identical(basename(result$urls), files)
      testthat::expect_identical(
        basename(result$destfiles), paste0("gmted2010_", files)
      )
    }
  }
)

testthat::test_that(
  "download_gmted(statistic/resolution = abbreviated): retains matching values",
  {
    cases <- list(
      list(
        statistic = c("Mean", "Maxi"),
        resolution = c("7.5", "30"),
        files = c(
          "mn75_grd.zip", "mx75_grd.zip", "mn30_grd.zip", "mx30_grd.zip"
        )
      ),
      list(
        statistic = c("Mean", "invalid", "M", "maximum statistic"),
        resolution = c("15", "invalid", "15 ARC-SECONDS"),
        files = "mn15_grd.zip"
      )
    )

    for (case in cases) {
      result <- suppressWarnings(suppressMessages(download_gmted(
        statistic = case$statistic,
        resolution = case$resolution,
        directory_to_save = withr::local_tempdir(),
        acknowledgement = TRUE,
        download = FALSE
      )))
      testthat::expect_identical(result$n_files, length(case$files))
      testthat::expect_identical(basename(result$urls), case$files)
      testthat::expect_identical(
        basename(result$destfiles), paste0("gmted2010_", case$files)
      )
    }
  }
)

testthat::test_that(
  "download_gmted(statistic/resolution = invalid): errors when none match",
  {
    cases <- list(
      list(statistic = c("invalid", "unknown")),
      list(statistic = "M"),
      list(statistic = c("mean statistic", "maximum statistic")),
      list(resolution = c("invalid", "unknown")),
      list(resolution = "15 ARC-SECONDS")
    )

    for (case in cases) {
      testthat::expect_error(
        suppressWarnings(do.call(download_gmted, c(
          case,
          list(
            directory_to_save = withr::local_tempdir(),
            acknowledgement = TRUE,
            download = FALSE
          )
        ))),
        regexp = "'arg' should be"
      )
    }
  }
)

testthat::test_that("download_gmted with download_data function", {
  withr::local_package("httr2")
  # ----------------------------------------------------------------------------
  directory_to_save <- paste0(tempdir(), "/gmted_download_test/")
  # ----------------------------------------------------------------------------
  # Test that download_data creates proper structure with download = FALSE
  testthat::expect_warning(
    download_data(
      dataset_name = "gmted",
      statistic = "Breakline Emphasis",
      resolution = "7.5 arc-seconds",
      directory_to_save = directory_to_save,
      acknowledgement = TRUE,
      unzip = FALSE,
      remove_zip = FALSE,
      download = FALSE # Don't actually download
    ),
    "download=FALSE is deprecated"
  )
  # ----------------------------------------------------------------------------
  # Check directory was created
  testthat::expect_true(
    dir.exists(directory_to_save)
  )
  # ----------------------------------------------------------------------------
  # Clean up
  unlink(directory_to_save, recursive = TRUE)
})


testthat::test_that("download_gmted remove_command deprecation warning", {
  withr::with_tempdir({
    testthat::expect_warning(
      download_gmted(
        statistic = "Breakline Emphasis",
        resolution = "7.5 arc-seconds",
        directory_to_save = ".",
        acknowledgement = TRUE,
        download = FALSE,
        remove_command = TRUE
      ),
      regexp = "remove_command.*deprecated"
    )
  })
})

testthat::test_that("download_gmted mock download with hash", {
  testthat::local_mocked_bindings(
    download_run_method = function(...) invisible(NULL),
    download_unzip = function(...) invisible(NULL),
    download_remove_zips = function(...) invisible(NULL),
    download_hash = function(hash, dir) if (isTRUE(hash)) "fakehash" else NULL,
    .package = "amadeus"
  )
  withr::with_tempdir({
    result <- suppressWarnings(
      suppressMessages(
        download_gmted(
          statistic = "Breakline Emphasis",
          resolution = "7.5 arc-seconds",
          directory_to_save = ".",
          acknowledgement = TRUE,
          download = TRUE,
          unzip = FALSE,
          hash = TRUE
        )
      )
    )
    testthat::expect_equal(result, "fakehash")
  })
})

################################################################################
##### process_gmted
testthat::test_that(
  "process_gmted(path = w001001.adf grid): names layers from selected fields",
  {
    path <- withr::local_tempdir()
    cases <- data.frame(
      statistic = c("Breakline Emphasis", "Systematic Subsample"),
      resolution = c("30 arc-seconds", "7.5 arc-seconds"),
      code = c("be30", "ds75")
    )
    for (i in seq_len(nrow(cases))) {
      grid_name <- paste0(cases$code[i], "_grd")
      grid_path <- file.path(path, grid_name)
      dir.create(grid_path)
      fixture <- testthat::test_path("..", "testdata", "gmted", grid_name)
      # Use the archive's generic filename without the fixture's band label.
      stopifnot(file.copy(
        file.path(fixture, grid_name), file.path(grid_path, "w001001.adf")
      ))
      stopifnot(file.copy(
        file.path(fixture, paste0(grid_name, ".prj")),
        file.path(grid_path, "w001001.prj")
      ))
      raw <- terra::rast(file.path(grid_path, "w001001.adf"))
      testthat::expect_identical(names(raw), "w001001")
      raw_values <- terra::values(raw)

      processed <- process_gmted(
        variable = c(cases$statistic[i], cases$resolution[i]),
        path = grid_path
      )
      testthat::expect_identical(
        names(processed), paste0("elevation_", cases$code[i], "_2010")
      )
      testthat::expect_equal(unname(terra::values(processed)), unname(raw_values))
      cell <- which(!is.na(raw_values[, 1L]))[1L]
      locs <- sf::st_as_sf(
        data.frame(site_id = "site", terra::xyFromCell(raw, cell)),
        coords = c("x", "y"), crs = terra::crs(raw)
      )
      result <- calculate_gmted(processed, locs = locs, locs_id = "site_id")
      column <- paste0(cases$code[i], "_0")
      testthat::expect_named(result, c("site_id", column))
      testthat::expect_equal(result[[column]], as.numeric(raw_values[cell, 1L]))
    }
  }
)

testthat::test_that("process_gmted (no errors)", {
  withr::local_package("terra")
  statistics <- c(
    "Breakline Emphasis",
    "Systematic Subsample"
  )
  resolutions <- c(
    "7.5 arc-seconds",
    "15 arc-seconds",
    "30 arc-seconds"
  )
  # expect function
  testthat::expect_true(
    is.function(process_gmted)
  )
  for (s in seq_along(statistics)) {
    statistic <- statistics[s]
    for (r in seq_along(resolutions)) {
      resolution <- resolutions[r]
      gmted <-
        process_gmted(
          variable = c(statistic, resolution),
          path = testthat::test_path(
            "..",
            "testdata",
            "gmted",
            paste0(
              process_gmted_codes(
                statistic,
                statistic = TRUE,
                invert = FALSE
              ),
              process_gmted_codes(
                resolution,
                resolution = TRUE,
                invert = FALSE
              ),
              "_grd"
            )
          )
        )
      # expect output is a SpatRaster
      testthat::expect_true(
        class(gmted)[1] == "SpatRaster"
      )
      # expect values
      testthat::expect_true(
        terra::hasValues(gmted)
      )
      # expect non-null coordinate reference system
      testthat::expect_false(
        is.null(terra::crs(gmted))
      )
      # expect lon and lat dimensions to be > 1
      testthat::expect_false(
        any(c(0, 1) %in% dim(gmted)[1:2])
      )
    }
  }
  # test with cropping extent
  testthat::expect_no_error(
    gmted_ext <-
      process_gmted(
        variable = c("Breakline Emphasis", "7.5 arc-seconds"),
        path = testthat::test_path(
          "..",
          "testdata",
          "gmted",
          "be75_grd"
        ),
        ext = terra::ext(gmted)
      )
  )
})

testthat::test_that("process_gmted (expected errors)", {
  # expect errors due to non-vector variable
  testthat::expect_error(
    gmted <-
      process_gmted(
        variable <- "Breakline Emphasis; 7.5 arc-seconds",
        path = testthat::test_path(
          "..",
          "testdata",
          "gmted"
        )
      )
  )
})

testthat::test_that("process_gmted_codes (auxiliary)", {
  teststring <- "mx"
  testthat::expect_no_error(
    statorig <- process_gmted_codes(
      teststring,
      statistic = TRUE,
      resolution = FALSE,
      invert = TRUE
    )
  )
  testthat::expect_equal(statorig, "Maximum Statistic")

  teststring <- "75"
  testthat::expect_no_error(
    resoorig <- process_gmted_codes(
      teststring,
      statistic = FALSE,
      resolution = TRUE,
      invert = TRUE
    )
  )
  testthat::expect_equal(resoorig, "7.5 arc-seconds")
})

################################################################################
##### calculate_gmted
testthat::test_that(
  "calculate_gmted(radius = 0/1000): preserves timeless field names",
  {
    locs <- sf::st_as_sf(
      data.frame(site_id = "site", x = 0, y = 0),
      coords = c("x", "y"), crs = 3857
    )
    cases <- expand.grid(
      code = c("be75", "ds75", "be30", "ds30"),
      radius = c(0, 1000),
      stringsAsFactors = FALSE
    )
    columns <- c(
      "be75_0", "ds75_0", "be30_0", "ds30_0",
      "be75_1000", "ds75_1000", "be30_1000", "ds30_1000"
    )
    results <- lapply(seq_len(nrow(cases)), function(i) {
      from <- terra::rast(
        nrows = 1, ncols = 1,
        xmin = -2000, xmax = 2000, ymin = -2000, ymax = 2000,
        crs = "EPSG:3857"
      )
      terra::values(from) <- i
      names(from) <- paste0("elevation_", cases$code[i], "_2010")
      terra::time(from) <- as.Date("2010-01-01")
      result <- calculate_gmted(
        from, locs = locs, locs_id = "site_id", radius = cases$radius[i]
      )
      testthat::expect_named(result, c("site_id", columns[i]))
      testthat::expect_equal(result[[columns[i]]], as.numeric(i))
      result
    })

    merged <- Reduce(
      function(x, y) merge(x, y, by = "site_id"), results
    )
    testthat::expect_named(merged, c("site_id", columns))
    testthat::expect_equal(nrow(merged), 1L)
    testthat::expect_equal(
      unname(unlist(merged[columns])), as.numeric(seq_len(nrow(cases)))
    )
  }
)

testthat::test_that("calculate_gmted", {
  withr::local_package("terra")
  statistics <- c(
    "Breakline Emphasis",
    "Systematic Subsample"
  )
  resolutions <- c(
    "7.5 arc-seconds",
    "15 arc-seconds",
    "30 arc-seconds"
  )
  radii <- c(0, 1000)
  ncp <- data.frame(lon = -78.8277, lat = 35.95013)
  ncp$site_id <- "3799900018810101"
  # expect function
  testthat::expect_true(
    is.function(calculate_gmted)
  )
  for (s in seq_along(statistics)) {
    statistic <- statistics[s]
    for (r in seq_along(resolutions)) {
      resolution <- resolutions[r]
      for (a in seq_along(radii)) {
        gmted <-
          process_gmted(
            variable = c(statistic, resolution),
            path = testthat::test_path(
              "..",
              "testdata",
              "gmted"
            )
          )
        gmted_covariate <-
          calculate_gmted(
            from = gmted,
            locs = ncp,
            locs_id = "site_id",
            radius = radii[a],
            fun = "mean"
          )
        testthat::expect_named(
          gmted_covariate,
          c(
            "site_id",
            paste0(c("be", "ds")[s], c("75", "15", "30")[r], "_", radii[a])
          )
        )
        # set column names
        gmted_covariate <- calc_setcolumns(
          from = gmted_covariate,
          lag = 0,
          dataset = "gmted",
          locs_id = "site_id"
        )
        # expect output is data.frame
        testthat::expect_true(
          class(gmted_covariate) == "data.frame"
        )
        # expect 2 columns
        testthat::expect_equal(ncol(gmted_covariate), 2L)
        # expect numeric value
        testthat::expect_type(gmted_covariate[[2L]], "double")
      }
    }
  }
  testthat::expect_no_error(
    gmted <- process_gmted(
      variable = c("Breakline Emphasis", "7.5 arc-seconds"),
      testthat::test_path(
        "..",
        "testdata",
        "gmted",
        "be75_grd"
      )
    )
  )
  testthat::expect_no_error(
    gmted_terra <- calculate_gmted(
      gmted,
      ncp,
      "site_id",
      geom = "terra"
    )
  )
  testthat::expect_equal(
    ncol(gmted_terra),
    2
  )
  testthat::expect_true(
    "SpatVector" %in% class(gmted_terra)
  )
  testthat::expect_named(
    as.data.frame(gmted_terra), c("site_id", "be75_0")
  )

  testthat::expect_no_error(
    gmted_sf <- calculate_gmted(
      gmted,
      ncp,
      "site_id",
      geom = "sf"
    )
  )
  testthat::expect_equal(
    ncol(gmted_sf),
    3
  )
  testthat::expect_true(
    "sf" %in% class(gmted_sf)
  )
  testthat::expect_named(
    sf::st_drop_geometry(gmted_sf), c("site_id", "be75_0")
  )

  testthat::expect_error(
    calculate_gmted(
      gmted,
      ncp,
      "site_id",
      geom = TRUE
    )
  )
})

################################################################################
##### download_gmted hash=FALSE and file-already-exists branches

testthat::test_that("download_gmted mock download hash=FALSE", {
  testthat::local_mocked_bindings(
    download_run_method = function(...) list(success = 1, failed = 0),
    download_unzip = function(...) invisible(NULL),
    download_remove_zips = function(...) invisible(NULL),
    download_hash = function(hash, dir) if (isTRUE(hash)) "fakehash" else NULL,
    .package = "amadeus"
  )
  withr::with_tempdir({
    result <- suppressWarnings(
      suppressMessages(
        download_gmted(
          statistic = "Breakline Emphasis",
          resolution = "7.5 arc-seconds",
          directory_to_save = ".",
          acknowledgement = TRUE,
          download = TRUE,
          unzip = FALSE,
          hash = FALSE
        )
      )
    )
    testthat::expect_type(result, "list")
  })
})

testthat::test_that("download_gmted file already exists path", {
  testthat::local_mocked_bindings(
    check_destfile = function(...) FALSE,
    download_unzip = function(...) invisible(NULL),
    download_remove_zips = function(...) invisible(NULL),
    download_hash = function(hash, dir) if (isTRUE(hash)) "fakehash" else NULL,
    .package = "amadeus"
  )
  withr::with_tempdir({
    msgs <- character(0)
    withCallingHandlers(
      suppressWarnings(
        download_gmted(
          statistic = "Breakline Emphasis",
          resolution = "7.5 arc-seconds",
          directory_to_save = ".",
          acknowledgement = TRUE,
          download = TRUE,
          unzip = FALSE,
          hash = FALSE
        )
      ),
      message = function(m) {
        msgs <<- c(msgs, conditionMessage(m))
        invokeRestart("muffleMessage")
      }
    )
    testthat::expect_true(any(grepl("already exist", msgs)))
  })
})
