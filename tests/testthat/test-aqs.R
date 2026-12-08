################################################################################
##### unit and integration tests for U.S. EPA AQS functions

################################################################################
##### download_aqs
testthat::test_that("download_aqs returns proper URL list", {
  withr::with_tempdir({
    year_start <- 2018
    year_end <- 2022
    # --------------------------------------------------------------------------
    # Suppress deprecation warning for download=FALSE
    result <- suppressWarnings(
      download_aqs(
        year = c(year_start, year_end),
        directory_to_save = ".",
        acknowledgement = TRUE,
        download = FALSE
      )
    )
    # --------------------------------------------------------------------------
    # Check return structure
    testthat::expect_type(result, "list")
    testthat::expect_named(result, c("urls", "destfiles", "n_files"))
    testthat::expect_equal(length(result$urls), length(result$destfiles))
    testthat::expect_equal(result$n_files, length(result$urls))
    # --------------------------------------------------------------------------
    # Check URLs are valid format
    testthat::expect_true(all(grepl("^https?://", result$urls)))
    # --------------------------------------------------------------------------
    # Check destfiles have proper extension
    testthat::expect_true(all(grepl("\\.zip$", result$destfiles)))
    # --------------------------------------------------------------------------
    # Check expected number of files (5 years)
    testthat::expect_equal(result$n_files, 5)
  })
})

testthat::test_that("download_aqs (single year)", {
  withr::with_tempdir({
    year <- 2018
    # --------------------------------------------------------------------------
    # Suppress deprecation warning
    result <- suppressWarnings(
      download_aqs(
        year = year,
        directory_to_save = ".",
        acknowledgement = TRUE,
        download = FALSE
      )
    )
    # --------------------------------------------------------------------------
    # Check return structure
    testthat::expect_type(result, "list")
    testthat::expect_named(result, c("urls", "destfiles", "n_files"))
    # --------------------------------------------------------------------------
    # Check single year returns single file
    testthat::expect_equal(result$n_files, 1)
    # --------------------------------------------------------------------------
    # Check URL is valid
    testthat::expect_true(grepl("^https?://", result$urls))
    testthat::expect_true(grepl("2018", result$urls))
    testthat::expect_true(grepl("\\.zip$", result$destfiles))
  })
})

testthat::test_that("download_aqs validates URLs", {
  skip_on_cran()
  skip_if_offline()
  # ----------------------------------------------------------------------------
  withr::with_tempdir({
    # Get URLs for a recent year
    result <- suppressWarnings(
      download_aqs(
        year = 2022,
        directory_to_save = ".",
        acknowledgement = TRUE,
        download = FALSE
      )
    )
    # --------------------------------------------------------------------------
    # Check first URL is accessible
    testthat::expect_true(amadeus:::check_url_status(result$urls[1]))
  })
})

testthat::test_that("download_aqs creates proper directory structure", {
  withr::with_tempdir({
    suppressWarnings(
      download_aqs(
        year = 2020,
        directory_to_save = ".",
        acknowledgement = TRUE,
        download = FALSE
      )
    )
    # --------------------------------------------------------------------------
    # Check directories were created
    testthat::expect_true(dir.exists("zip_files"))
    testthat::expect_true(dir.exists("data_files"))
  })
})

testthat::test_that("download_normalize_aqs_unzip flattens nested AQS output", {
  withr::with_tempdir({
    data_dir <- file.path(".", "data_files")
    nested_dir <- file.path(data_dir, "daily_88101_2022")
    dir.create(nested_dir, recursive = TRUE, showWarnings = FALSE)
    nested_csv <- file.path(nested_dir, "daily_88101_2022.csv")
    writeLines("x,y\n1,2", nested_csv)
    # --------------------------------------------------------------------------
    amadeus:::download_normalize_aqs_unzip(
      directory_to_unzip = data_dir,
      resolution_temporal = "daily",
      parameter_code = 88101,
      year = 2022
    )
    # --------------------------------------------------------------------------
    testthat::expect_false(dir.exists(nested_dir))
    testthat::expect_true(
      file.exists(file.path(data_dir, "daily_88101_2022.csv"))
    )
  })
})

testthat::test_that("download_normalize_aqs_unzip no-ops when nested dir is absent", {
  withr::with_tempdir({
    data_dir <- file.path(".", "data_files")
    dir.create(data_dir, recursive = TRUE, showWarnings = FALSE)
    # --------------------------------------------------------------------------
    testthat::expect_invisible(
      amadeus:::download_normalize_aqs_unzip(
        directory_to_unzip = data_dir,
        resolution_temporal = "daily",
        parameter_code = 88101,
        year = 2022
      )
    )
    testthat::expect_false(
      dir.exists(file.path(data_dir, "daily_88101_2022"))
    )
  })
})

testthat::test_that("download_normalize_aqs_unzip no-ops without nested files", {
  withr::with_tempdir({
    data_dir <- file.path(".", "data_files")
    dir.create(data_dir, recursive = TRUE, showWarnings = FALSE)
    nested_dir <- file.path(data_dir, "daily_88101_2022")
    dir.create(
      file.path(nested_dir, "subdir"),
      recursive = TRUE,
      showWarnings = FALSE
    )
    # --------------------------------------------------------------------------
    testthat::expect_invisible(
      amadeus:::download_normalize_aqs_unzip(
        directory_to_unzip = data_dir,
        resolution_temporal = "daily",
        parameter_code = 88101,
        year = 2022
      )
    )
    # --------------------------------------------------------------------------
    testthat::expect_true(dir.exists(nested_dir))
    testthat::expect_true(dir.exists(file.path(nested_dir, "subdir")))
  })
})

testthat::test_that("download_normalize_aqs_unzip skips existing target files", {
  withr::with_tempdir({
    data_dir <- file.path(".", "data_files")
    nested_dir <- file.path(data_dir, "daily_88101_2022")
    dir.create(nested_dir, recursive = TRUE, showWarnings = FALSE)
    target_csv <- file.path(data_dir, "daily_88101_2022.csv")
    nested_csv <- file.path(nested_dir, "daily_88101_2022.csv")
    writeLines("existing", target_csv)
    writeLines("nested", nested_csv)
    # --------------------------------------------------------------------------
    testthat::expect_invisible(
      amadeus:::download_normalize_aqs_unzip(
        directory_to_unzip = data_dir,
        resolution_temporal = "daily",
        parameter_code = 88101,
        year = 2022
      )
    )
    # --------------------------------------------------------------------------
    testthat::expect_true(file.exists(target_csv))
    testthat::expect_false(file.exists(nested_csv))
    testthat::expect_false(dir.exists(nested_dir))
    testthat::expect_equal(readLines(target_csv), "existing")
  })
})

testthat::test_that("download_aqs handles parameter_code correctly", {
  withr::with_tempdir({
    # Test with specific parameter code
    result <- suppressWarnings(
      download_aqs(
        year = 2020,
        parameter_code = 88502, # Different parameter
        directory_to_save = ".",
        acknowledgement = TRUE,
        download = FALSE
      )
    )
    # --------------------------------------------------------------------------
    # Check parameter code is in URLs
    testthat::expect_true(any(grepl("88502", result$urls)))
  })
})

testthat::test_that("download_aqs handles temporal resolution", {
  withr::with_tempdir({
    # Test with hourly data
    result <- suppressWarnings(
      download_aqs(
        year = 2020,
        resolution_temporal = "hourly",
        directory_to_save = ".",
        acknowledgement = TRUE,
        download = FALSE
      )
    )
    # --------------------------------------------------------------------------
    testthat::expect_type(result, "list")
    testthat::expect_true(result$n_files > 0)
  })
})

testthat::test_that("download_aqs validates year range", {
  withr::with_tempdir({
    # Test that invalid years are rejected
    testthat::expect_error(
      download_aqs(
        year = c(1900, 1901),
        directory_to_save = ".",
        acknowledgement = TRUE
      ),
      "year"
    )
  })
})

testthat::test_that("download_aqs (LIVE - small download)", {
  skip_on_cran()
  skip_if_offline()
  # ----------------------------------------------------------------------------
  withr::with_tempdir({
    # Download one recent year
    result <- download_aqs(
      year = 2022,
      directory_to_save = ".",
      acknowledgement = TRUE,
      download = TRUE,
      unzip = FALSE
    )
    # --------------------------------------------------------------------------
    # Check files were downloaded
    zip_files <- list.files("zip_files", pattern = "\\.zip$")
    testthat::expect_true(length(zip_files) > 0)
    # --------------------------------------------------------------------------
    # Check file sizes are reasonable
    zip_paths <- list.files("zip_files", pattern = "\\.zip$", full.names = TRUE)
    testthat::expect_true(all(file.size(zip_paths) > 1000))
  })
})

################################################################################
##### process_aqs
testthat::test_that("process_aqs", {
  withr::local_package("terra")
  withr::local_package("data.table")
  withr::local_package("sf")
  withr::local_package("dplyr")
  withr::local_options(list(sf_use_s2 = FALSE))

  aqssub <- testthat::test_path(
    "..",
    "testdata",
    "aqs",
    "aqs_daily_88101_triangle.csv"
  )
  testd <- withr::local_tempdir()
  testthat::expect_true(file.copy(aqssub, testd))

  # main test
  testthat::expect_no_error(
    aqsft <- process_aqs(
      path = aqssub,
      date = c("2022-02-04", "2022-02-28"),
      mode = "date-location",
      return_format = "terra"
    )
  )
  testthat::expect_no_error(
    aqsst <- process_aqs(
      path = aqssub,
      date = c("2022-02-04", "2022-02-28"),
      mode = "available-data",
      return_format = "terra"
    )
  )
  testthat::expect_no_error(
    aqslt <- process_aqs(
      path = aqssub,
      date = c("2022-02-04", "2022-02-28"),
      mode = "location",
      return_format = "terra"
    )
  )

  # expect
  testthat::expect_s4_class(aqsft, "SpatVector")
  testthat::expect_s4_class(aqsst, "SpatVector")
  testthat::expect_s4_class(aqslt, "SpatVector")

  testthat::expect_no_error(
    aqsfs <- process_aqs(
      path = aqssub,
      date = c("2022-02-04", "2022-02-28"),
      mode = "date-location",
      return_format = "sf"
    )
  )
  testthat::expect_no_error(
    aqsss <- process_aqs(
      path = aqssub,
      date = c("2022-02-04", "2022-02-28"),
      mode = "available-data",
      return_format = "sf"
    )
  )
  testthat::expect_no_error(
    aqsls <- process_aqs(
      path = aqssub,
      date = c("2022-02-04", "2022-02-28"),
      mode = "location",
      return_format = "sf"
    )
  )
  testthat::expect_s3_class(aqsfs, "sf")
  testthat::expect_s3_class(aqsss, "sf")
  testthat::expect_s3_class(aqsls, "sf")

  testthat::expect_no_error(
    aqsfd <- process_aqs(
      path = aqssub,
      date = c("2022-02-04", "2022-02-28"),
      mode = "date-location",
      return_format = "data.table"
    )
  )
  testthat::expect_no_error(
    aqssd <- process_aqs(
      path = aqssub,
      date = c("2022-02-04", "2022-02-28"),
      mode = "available-data",
      return_format = "data.table"
    )
  )
  testthat::expect_no_error(
    aqssdd <- process_aqs(
      path = aqssub,
      date = c("2022-02-04", "2022-02-28"),
      mode = "available-data",
      data_field = "Arithmetic.Mean",
      return_format = "data.table"
    )
  )
  testthat::expect_no_error(
    aqsld <- process_aqs(
      path = aqssub,
      date = c("2022-02-04", "2022-02-28"),
      mode = "location",
      return_format = "data.table"
    )
  )
  testthat::expect_no_error(
    aqsldd <- process_aqs(
      path = aqssub,
      date = c("2022-02-04", "2022-02-28"),
      mode = "location",
      data_field = "Arithmetic.Mean",
      return_format = "data.table"
    )
  )
  testthat::expect_no_error(
    aqslddsd <- process_aqs(
      path = aqssub,
      date = "2022-02-04",
      mode = "location",
      data_field = "Arithmetic.Mean",
      return_format = "data.table"
    )
  )
  testthat::expect_s3_class(aqsfd, "data.table")
  testthat::expect_s3_class(aqssd, "data.table")
  testthat::expect_s3_class(aqssdd, "data.table")
  testthat::expect_s3_class(aqsld, "data.table")
  testthat::expect_s3_class(aqsldd, "data.table")
  testthat::expect_s3_class(aqslddsd, "data.table")

  testthat::expect_no_error(
    aqssf <- process_aqs(
      path = testd,
      date = c("2022-02-04", "2022-02-28"),
      mode = "location",
      return_format = "sf"
    )
  )

  tempd <- withr::local_tempdir()
  testthat::expect_error(
    process_aqs(
      path = tempd,
      date = c("2022-02-04", "2022-02-28"),
      return_format = "sf"
    )
  )

  # expect
  testthat::expect_s3_class(aqssf, "sf")

  # error cases
  testthat::expect_error(
    process_aqs(testthat::test_path("../testdata", "modis"))
  )
  testthat::expect_error(
    process_aqs(path = 1L)
  )
  testthat::expect_error(
    process_aqs(path = aqssub, date = c("January", "Januar")),
    "date"
  )
  testthat::expect_error(
    process_aqs(
      path = aqssub,
      date = c("2021-08-15", "2021-08-16", "2021-08-17")
    )
  )
  testthat::expect_error(
    process_aqs(path = aqssub, date = NULL)
  )
  testthat::expect_no_error(
    process_aqs(
      path = aqssub,
      date = c("2022-02-04", "2022-02-28"),
      mode = "available-data",
      return_format = "sf",
      extent = c(-79, -78, 33, 36)
    )
  )
  testthat::expect_no_error(
    process_aqs(
      path = aqssub,
      date = c("2022-02-04", "2022-02-28"),
      mode = "available-data",
      return_format = "sf",
      extent = c(-79, -78, 33, 36)
    )
  )
  testthat::expect_warning(
    process_aqs(
      path = aqssub,
      date = c("2022-02-04", "2022-02-28"),
      mode = "available-data",
      return_format = "data.table",
      extent = c(-79, -78, 33, 36)
    ),
    "Extent is not applicable for data.table. Returning data.table..."
  )

  # Time zone tests.
  testthat::expect_no_error(
    dt_aqs_local <- process_aqs(
      path = aqssub,
      date = c("2022-02-04", "2022-02-28"),
      mode = "available-data",
      return_format = "sf",
      tz = "local"
    )
  )
  # ensure character time which contains date and hour
  testthat::expect_true(is.character(dt_aqs_local$time))
  testthat::expect_equal(unique(nchar(dt_aqs_local$time)), 10)
  testthat::expect_message(
    dt_aqs_gmt <- process_aqs(
      path = aqssub,
      date = c("2022-02-04", "2022-02-28"),
      mode = "available-data",
      return_format = "sf",
      tz = "gmt"
    )
  )
  # ensure character time which contains date and hour
  testthat::expect_true(is.character(dt_aqs_gmt$time))
  testthat::expect_equal(unique(nchar(dt_aqs_gmt$time)), 10)

  # Expect same  dates for local and GMT when resolution = "daily"
  testthat::expect_all_true(dt_aqs_local$time == dt_aqs_gmt$time)
})

testthat::test_that("process_aqs handles mixed AQS date and duration formats", {
  withr::local_package("data.table")
  withr::local_package("sf")
  withr::local_package("dplyr")
  withr::with_tempdir({
    aqs_path <- file.path(".", "aqs_mixed_formats.csv")
    mixed_aqs <- data.frame(
      State.Code = c(37, 37),
      County.Code = c(63, 63),
      Site.Num = c(15, 15),
      Parameter.Code = c(88101, 42602),
      POC = c(1, 1),
      Latitude = c(36.032955, 35.7796),
      Longitude = c(-78.904037, -78.6382),
      Datum = c("WGS84", "WGS84"),
      Parameter.Name = c("PM2.5 - Local Conditions", "Nitrogen dioxide (NO2)"),
      Sample.Duration = c("1 HOUR", "24 HOUR"),
      Pollutant.Standard = c("", ""),
      Date.Local = c("1/2/2022", "2022-01-03"),
      Units.of.Measure = c("Micrograms/cubic meter (LC)", "Parts per billion"),
      Event.Type = c("None", "None"),
      Observation.Count = c(24, 1),
      Observation.Percent = c(100, 100),
      Arithmetic.Mean = c(10.5, 12.1),
      X1st.Max.Value = c(23, 13),
      X1st.Max.Hour = c(23, 15),
      AQI = c(NA, NA),
      Method.Code = c(170, 600),
      Method.Name = c("Method A", "Method B"),
      Local.Site.Name = c("Durham Armory", "Raleigh Site"),
      Address = c("801 STADIUM DRIVE", "123 MAIN ST"),
      State.Name = c("North Carolina", "North Carolina"),
      County.Name = c("Durham", "Wake"),
      City.Name = c("Durham", "Raleigh"),
      CBSA.Name = c("Durham-Chapel Hill, NC", "Raleigh-Cary, NC"),
      Date.of.Last.Change = c("2022-09-26", "2022-09-26")
    )
    utils::write.csv(mixed_aqs, aqs_path, row.names = FALSE)

    aqs_processed <- process_aqs(
      path = aqs_path,
      date = c("2022-01-01", "2022-01-03"),
      mode = "available-data",
      return_format = "data.table"
    )

    testthat::expect_equal(nrow(aqs_processed), 2)
    testthat::expect_true(all(
      aqs_processed$time %in% c("2022-01-02", "2022-01-03")
    ))
  })
})

testthat::test_that("process_aqs handles WGS84-only input", {
  withr::local_package("terra")
  withr::local_package("data.table")
  withr::local_package("sf")
  withr::local_package("dplyr")
  withr::local_options(list(sf_use_s2 = FALSE))

  withr::with_tempdir({
    aqs_wgs84 <- data.frame(
      State.Code = c(37, 37),
      County.Code = c(63, 63),
      Site.Num = c(1, 2),
      Parameter.Code = c(88101, 88101),
      Date.Local = c("2022-02-10", "2022-02-11"),
      Sample.Duration = c("24-HR BLK AVG", "24-HR BLK AVG"),
      POC = c(1, 1),
      Longitude = c(-78.9040, -78.8803),
      Latitude = c(36.0330, 36.1702),
      Datum = c("WGS84", "WGS84")
    )
    csv_path <- file.path(".", "aqs_wgs84_only.csv")
    utils::write.csv(aqs_wgs84, csv_path, row.names = FALSE)

    testthat::expect_no_error(
      out_sf <- process_aqs(
        path = csv_path,
        date = c("2022-02-01", "2022-02-28"),
        mode = "location",
        return_format = "sf"
      )
    )
    testthat::expect_s3_class(out_sf, "sf")
    testthat::expect_equal(nrow(out_sf), 2)
  })
})

testthat::test_that("process_aqs(resolution_temporal = 'hourly')", {
  withr::local_package("terra")
  withr::local_package("data.table")
  withr::local_package("sf")
  withr::local_package("dplyr")

  testthat::expect_no_error(
    dt_aqs1 <- process_aqs(
      path = testthat::test_path(
        "..",
        "testdata",
        "aqs",
        "hourly_88101_2020.csv"
      ),
      date = c("2020-01-01", "2020-12-31"),
      mode = "available-data",
      resolution_temporal = "hourly",
      data_field = "Sample.Measurement"
    )
  )
  # ensure character time which contains date and hour
  testthat::expect_true(is.character(dt_aqs1$time))
  testthat::expect_equal(unique(nchar(dt_aqs1$time)), 16)
  # ensure all rows are retained when mode = "available-data"
  testthat::expect_equal(nrow(dt_aqs1), 100L)

  # Omitting data_field uses Sample.Measurement for hourly data.
  testthat::expect_equal(
    as.data.frame(process_aqs(
      path = testthat::test_path(
        "..", "testdata", "aqs", "hourly_88101_2020.csv"
      ),
      date = c("2020-01-01", "2020-12-31"),
      mode = "available-data",
      resolution_temporal = "hourly"
    )),
    as.data.frame(dt_aqs1)
  )

  testthat::expect_no_error(
    dt_aqs2 <- process_aqs(
      path = testthat::test_path(
        "..",
        "testdata",
        "aqs",
        "hourly_88101_2020.csv"
      ),
      date = c("2020-01-01", "2020-12-31"),
      mode = "location",
      resolution_temporal = "hourly",
      data_field = "Sample.Measurement"
    )
  )
  # ensure only one row for one included site is retained for mode = "location"
  testthat::expect_equal(nrow(dt_aqs2), 1L)

  testthat::expect_no_error(
    dt_aqs3 <- process_aqs(
      path = testthat::test_path(
        "..",
        "testdata",
        "aqs",
        "hourly_88101_2020.csv"
      ),
      date = c("2020-01-16", "2020-01-18"),
      mode = "date-location",
      resolution_temporal = "hourly",
      data_field = "Sample.Measurement"
    )
  )
  # date-location and "hourly" expands dates * times * sites
  testthat::expect_equal(nrow(dt_aqs3), 72L)
})

testthat::test_that("process_aqs('hourly', tz = 'local')", {
  withr::local_package("terra")
  withr::local_package("data.table")
  withr::local_package("sf")
  withr::local_package("dplyr")

  # No error when tz = "gmt"
  testthat::expect_no_error(
    dt_aqs_gmt <- process_aqs(
      path = testthat::test_path(
        "..",
        "testdata",
        "aqs",
        "hourly_88101_2020.csv"
      ),
      date = c("2020-01-01", "2020-12-31"),
      mode = "available-data",
      resolution_temporal = "hourly",
      data_field = "Sample.Measurement",
      tz = "gmt"
    )
  )
  # ensure character time which contains date and hour
  testthat::expect_true(is.character(dt_aqs_gmt$time))
  testthat::expect_equal(unique(nchar(dt_aqs_gmt$time)), 16)

  # No error when tz = "local"
  testthat::expect_no_error(
    dt_aqs_local <- process_aqs(
      path = testthat::test_path(
        "..",
        "testdata",
        "aqs",
        "hourly_88101_2020.csv"
      ),
      date = c("2020-01-01", "2020-12-31"),
      mode = "available-data",
      resolution_temporal = "hourly",
      data_field = "Sample.Measurement",
      tz = "local"
    )
  )
  # ensure character time which contains date and hour
  testthat::expect_true(is.character(dt_aqs_local$time))
  testthat::expect_equal(unique(nchar(dt_aqs_local$time)), 16)

  # Expect differences between local and GMT times.
  testthat::expect_all_false(dt_aqs_local$time == dt_aqs_gmt$time)
})

testthat::test_that(
  "process_aqs(resolution_temporal='annual'): processes annual summaries",
  {
    # Original 2018/2020 annual records for site 37-067-0022 from ../test/.
    aqs_path <- testthat::test_path(
      "..", "testdata", "aqs", "annual", "annual_conc_by_monitor_sample.csv"
    )
    annual <- process_aqs(
      path = aqs_path,
      date = "2020-07-01",
      mode = "available-data",
      resolution_temporal = "annual",
      parameter_code = 88101,
      tz = "gmt",
      return_format = "data.table"
    )
    testthat::expect_s3_class(annual, "data.table")
    testthat::expect_equal(nrow(annual), 3L)
    testthat::expect_identical(annual$time, rep("2020", 3))
    testthat::expect_identical(annual$Year, rep(2020L, 3))
    testthat::expect_identical(annual$Parameter.Code, rep(88101L, 3))
    testthat::expect_equal(
      annual$Arithmetic.Mean, c(6.414706, 7.822107, 7.822107)
    )
    testthat::expect_equal(annual$POC, c(1L, 3L, 3L))
    testthat::expect_equal(
      annual$Sample.Duration, c("24 HOUR", "1 HOUR", "1 HOUR")
    )
    testthat::expect_equal(
      annual$Event.Type,
      c("No Events", "Events Included", "Concurred Events Excluded")
    )
    testthat::expect_equal(
      annual$Metric.Used,
      c("Quarterly Means of Daily Means", "Observed Values", "Observed Values")
    )
    testthat::expect_type(annual$Method.Name, "character")
    testthat::expect_identical(annual$Completeness.Indicator, rep("Y", 3))

    locations <- process_aqs(
      path = aqs_path,
      date = c("2018-06-01", "2020-07-01"),
      mode = "location",
      resolution_temporal = "annual",
      return_format = "sf"
    )
    testthat::expect_s3_class(locations, "sf")
    testthat::expect_equal(nrow(locations), 2L)

    yearly <- process_aqs(
      path = aqs_path,
      date = c("2018-06-01", "2020-07-01"),
      mode = "date-location",
      resolution_temporal = "annual",
      return_format = "terra"
    )
    testthat::expect_s4_class(yearly, "SpatVector")
    testthat::expect_equal(nrow(yearly), 6L)
    testthat::expect_setequal(yearly$time, c("2018", "2019", "2020"))
  }
)

testthat::test_that(
  paste0(
    "process_aqs(resolution_temporal='annual', data_field=c('Arithmetic.Mean', ",
    "'X98th.Percentile')): reads yearly files and preserves summary fields"
  ),
  {
    raw <- utils::read.csv(testthat::test_path(
      "..", "testdata", "aqs", "annual", "annual_conc_by_monitor_sample.csv"
    ))
    annual_dir <- withr::local_tempdir()
    for (year in unique(raw$Year)) {
      utils::write.csv(
        raw[raw$Year == year, ],
        file.path(annual_dir, paste0("annual_", year, ".csv")),
        row.names = FALSE
      )
    }
    args <- list(
      path = annual_dir,
      date = c("2020-07-01", "2018-06-01"),
      mode = "available-data",
      resolution_temporal = "annual",
      parameter_code = c(88101, 44201),
      data_field = c("Arithmetic.Mean", "X98th.Percentile"),
      return_format = "data.table"
    )
    annual <- do.call(process_aqs, args)
    testthat::expect_s3_class(annual, "data.table")
    testthat::expect_equal(nrow(annual), 8L)
    testthat::expect_setequal(annual$time, c("2018", "2020"))
    fields <- c(
      "Year", "Parameter.Code", "POC", "Event.Type", "Arithmetic.Mean",
      "X98th.Percentile", "Observation.Percent", "Valid.Day.Count",
      "Required.Day.Count", "Certification.Indicator"
    )
    expected <- data.table::as.data.table(raw[, fields])
    actual <- annual[, fields, with = FALSE]
    keys <- c("Year", "Parameter.Code", "POC", "Event.Type")
    data.table::setorderv(expected, keys)
    data.table::setorderv(actual, keys)
    testthat::expect_equal(actual, expected)

    files <- list.files(annual_dir, full.names = TRUE)
    args$path <- c(files, files[1])
    testthat::expect_equal(do.call(process_aqs, args), annual)
  }
)

testthat::test_that(
  "process_aqs(resolution_temporal='annual'): rejects incompatible inputs",
  {
    annual_path <- testthat::test_path(
      "..", "testdata", "aqs", "annual", "annual_conc_by_monitor_sample.csv"
    )
    daily_path <- testthat::test_path(
      "..", "testdata", "aqs", "aqs_daily_88101_triangle.csv"
    )
    testthat::expect_error(
      process_aqs(
        path = c(annual_path, daily_path), resolution_temporal = "annual",
        mode = "location", return_format = "data.table"
      ),
      "aqs_daily_88101_triangle[.]csv is missing required annual AQS columns: Year"
    )
    testthat::expect_error(
      process_aqs(
        path = annual_path, resolution_temporal = "annual",
        mode = "available-data", data_field = "Sample.Measurement"
      ),
      "missing required annual AQS columns: Sample[.]Measurement"
    )
    for (code in list(0, 88101.5, NA_integer_, numeric(0), "PM2.5")) {
      testthat::expect_error(
        process_aqs(
          path = annual_path, resolution_temporal = "annual",
          parameter_code = code
        ),
        "parameter_code"
      )
    }

    raw <- utils::read.csv(annual_path)
    invalid_path <- file.path(withr::local_tempdir(), "invalid_year.csv")
    for (year in c(2020.5, NA_real_)) {
      raw$Year[1] <- year
      utils::write.csv(raw, invalid_path, row.names = FALSE)
      testthat::expect_error(
        process_aqs(path = invalid_path, resolution_temporal = "annual"),
        "Year"
      )
    }
  }
)

testthat::test_that(
  "process_aqs(resolution_temporal='annual', extent=...): subsets spatial results",
  {
    # These original records include NAD83 and an incomplete annual summary.
    paths <- c(
      testthat::test_path(
        "..", "testdata", "aqs", "annual", "annual_conc_by_monitor_sample.csv"
      ),
      testthat::test_path(
        "..", "testdata", "aqs", "annual", "spatial",
        "annual_conc_by_monitor_2018.csv"
      )
    )
    args <- list(
      path = paths, date = "2018-07-01", mode = "available-data",
      resolution_temporal = "annual", return_format = "data.table"
    )
    annual <- do.call(process_aqs, args)
    testthat::expect_equal(nrow(annual), 6L)
    incomplete <- annual[annual$Completeness.Indicator == "N", ]
    testthat::expect_equal(nrow(incomplete), 1L)
    testthat::expect_equal(incomplete$Arithmetic.Mean, 7.669048)
    nad83 <- annual[annual$site_id == "01003001044201", ]
    testthat::expect_equal(nrow(nad83), 1L)
    testthat::expect_equal(nad83$lon, -87.880258, tolerance = 1e-5)
    testthat::expect_equal(nad83$lat, 30.497478, tolerance = 1e-5)

    args$extent <- c(-81, -80, 36, 37)
    testthat::expect_warning(
      uncropped <- do.call(process_aqs, args),
      "Extent is not applicable for data.table"
    )
    testthat::expect_equal(uncropped, annual)
    for (format in c("sf", "terra")) {
      args$return_format <- format
      cropped <- do.call(process_aqs, args)
      if (format == "sf") {
        testthat::expect_s3_class(cropped, "sf")
        testthat::expect_equal(sf::st_crs(cropped)$epsg, 4326L)
      } else {
        testthat::expect_s4_class(cropped, "SpatVector")
        testthat::expect_equal(sf::st_crs(terra::crs(cropped))$epsg, 4326L)
      }
      testthat::expect_equal(nrow(cropped), 5L)
      testthat::expect_setequal(
        cropped$site_id, c("37067002244201", "37067002288101")
      )
      testthat::expect_equal(sum(cropped$Completeness.Indicator == "N"), 1L)
    }
  }
)

testthat::test_that(
  "process_aqs(resolution_temporal='annual'): returns empty unmatched selections",
  {
    aqs_path <- testthat::test_path(
      "..", "testdata", "aqs", "annual", "annual_conc_by_monitor_sample.csv"
    )
    for (mode in c("available-data", "location", "date-location")) {
      for (selection in list(
        list(date = "2019-07-01"),
        list(date = "2020-07-01", parameter_code = 42602)
      )) {
        empty <- do.call(process_aqs, c(
          list(
            path = aqs_path, mode = mode, resolution_temporal = "annual",
            return_format = "data.table"
          ),
          selection
        ))
        testthat::expect_s3_class(empty, "data.table")
        testthat::expect_equal(nrow(empty), 0L)
        testthat::expect_type(empty$site_id, "character")
        if (mode != "location") {
          testthat::expect_identical(empty$time, character(0))
        }
      }
    }
  }
)

testthat::test_that("download_aqs remove_command deprecation warning", {
  testthat::local_mocked_bindings(
    check_url_status = function(...) TRUE,
    .package = "amadeus"
  )
  withr::with_tempdir({
    testthat::expect_warning(
      download_aqs(
        year = 2022,
        directory_to_save = ".",
        acknowledgement = TRUE,
        download = FALSE,
        remove_command = TRUE
      ),
      regexp = "remove_command.*deprecated"
    )
  })
})

testthat::test_that("download_aqs all files exist branch", {
  testthat::local_mocked_bindings(
    check_url_status = function(...) TRUE,
    check_destfile = function(...) FALSE,
    download_unzip = function(...) invisible(NULL),
    download_remove_zips = function(...) invisible(NULL),
    download_hash = function(hash, dir) if (isTRUE(hash)) "fakehash" else NULL,
    .package = "amadeus"
  )
  withr::with_tempdir({
    result <- suppressWarnings(
      suppressMessages(
        download_aqs(
          year = 2022,
          directory_to_save = ".",
          acknowledgement = TRUE,
          download = TRUE,
          unzip = FALSE
        )
      )
    )
    testthat::expect_type(result, "list")
    testthat::expect_equal(result$success, 0)
    testthat::expect_equal(result$skipped, 1)
  })
})

testthat::test_that("download_aqs hash = TRUE path", {
  testthat::local_mocked_bindings(
    check_url_status = function(...) TRUE,
    check_destfile = function(...) FALSE,
    download_unzip = function(...) invisible(NULL),
    download_remove_zips = function(...) invisible(NULL),
    download_hash = function(hash, dir) if (isTRUE(hash)) "fakehash" else NULL,
    .package = "amadeus"
  )
  withr::with_tempdir({
    result <- suppressWarnings(
      suppressMessages(
        download_aqs(
          year = 2022,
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

testthat::test_that("download_aqs -> process_aqs integration (basic)", {
  skip_on_cran()
  skip_if_offline()
  # ----------------------------------------------------------------------------
  withr::with_tempdir({
    # Download one recent year
    result <- download_aqs(
      year = 2022,
      directory_to_save = ".",
      acknowledgement = TRUE,
      download = TRUE,
      unzip = TRUE
    )
    # --------------------------------------------------------------------------
    # Check that download succeeded
    data_dir <- "./data_files"
    testthat::expect_true(dir.exists(data_dir))
    # --------------------------------------------------------------------------
    csv_files <- list.files(
      data_dir,
      pattern = "\\.csv$",
      recursive = TRUE,
      full.names = TRUE
    )
    testthat::expect_true(
      length(csv_files) > 0,
      info = "At least one CSV file should be downloaded"
    )
    # --------------------------------------------------------------------------
    # Verify files have content
    if (length(csv_files) > 0) {
      file_sizes <- file.size(csv_files)
      testthat::expect_true(
        all(file_sizes > 100),
        info = "Downloaded CSV files should have content"
      )
    }
    # --------------------------------------------------------------------------
    testthat::expect_false(
      dir.exists(file.path(data_dir, "daily_88101_2022"))
    )
    testthat::expect_true(
      file.exists(file.path(data_dir, "daily_88101_2022.csv"))
    )
  })
})

################################################################################
##### download_aqs download_run_method branch (files need downloading)

testthat::test_that("download_aqs mock download with download_run_method", {
  testthat::local_mocked_bindings(
    check_url_status = function(...) TRUE,
    download_run_method = function(...) list(success = 1, failed = 0),
    download_unzip = function(...) invisible(NULL),
    download_remove_zips = function(...) invisible(NULL),
    download_hash = function(hash, dir) if (isTRUE(hash)) "fakehash" else NULL,
    .package = "amadeus"
  )
  withr::with_tempdir({
    result <- suppressWarnings(
      suppressMessages(
        download_aqs(
          year = c(2018, 2018),
          resolution_temporal = "daily",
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

testthat::test_that("download_aqs all files exist path", {
  testthat::local_mocked_bindings(
    check_destfile = function(...) FALSE,
    download_hash = function(hash, dir) if (isTRUE(hash)) "fakehash" else NULL,
    .package = "amadeus"
  )
  withr::with_tempdir({
    msgs <- character(0)
    withCallingHandlers(
      suppressWarnings(
        download_aqs(
          year = c(2018, 2018),
          resolution_temporal = "daily",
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
