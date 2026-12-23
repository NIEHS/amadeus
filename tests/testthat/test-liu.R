testthat::test_that(
  "download_data(dataset_name='liu',download=FALSE): previews the Figshare ZIP",
  {
    path <- file.path(withr::local_tempdir(), "preview")
    preview <- amadeus::download_data("liu", path, acknowledgement = TRUE)
    testthat::expect_identical(
      preview$urls, "https://ndownloader.figshare.com/files/44096090"
    )
    testthat::expect_identical(basename(preview$destfiles), "WF_ZIP_CODE_REPO.zip")
    testthat::expect_false(dir.exists(path))
  }
)

testthat::test_that(
  "calculate_covariates(covariate='liu'): matches daily ZCTA codes with leading zeros",
  {
    path <- withr::local_tempdir()
    names <- c("pred_2007001_zip.rds", "pred_2007002_zip.rds")
    saveRDS(data.frame(ZCTA5 = c(1001L, 1002L), smoke.PM = c(2, 0),
                       total.PM = c(8, 7)), file.path(path, names[1]))
    saveRDS(data.frame(ZCTA5 = 1001L, smoke.PM = 4, total.PM = 12),
            file.path(path, names[2]))
    zip <- file.path(path, "fixture.zip")
    withr::with_dir(path, utils::zip(zip, names, flags = "-q"))

    from <- amadeus::process_covariates(
      "liu", zip, date = c("2007-01-01", "2007-01-02"),
      variables = c("smoke.PM", "total.PM")
    )
    testthat::expect_equal(from$ZCTA5, c("01001", "01002", "01001"))
    locs <- data.frame(site_id = c("with", "some", "outside"),
                       ZCTA5 = c("01001", "01002", "99999"))
    result <- amadeus::calculate_covariates("liu", from, locs)
    testthat::expect_equal(result$smoke.PM, c(2, 0, NA, 4, NA, NA))
    testthat::expect_equal(result$total.PM, c(8, 7, NA, 12, NA, NA))

    boundaries <- terra::vect(
      "POLYGON ((0 0, 1 0, 1 1, 0 1, 0 0))", crs = "EPSG:4326"
    )
    boundaries$ZCTA5 <- 1001L
    monthly <- amadeus::calculate_liu(
      from, data.frame(site_id = "within", lon = 0.5, lat = 0.5),
      boundaries = boundaries, .by_time = "month", geom = "sf"
    )
    testthat::expect_s3_class(monthly, "sf")
    testthat::expect_equal(monthly$smoke.PM, 3)
    testthat::expect_equal(monthly$total.PM, 10)
  }
)

testthat::test_that(
  "calculate_liu(locs=polygons): weights available ZCTA predictions by intersection area",
  {
    path <- file.path(withr::local_tempdir(), "pred_2007001_zip.rds")
    saveRDS(data.frame(ZCTA5 = c(1001L, 1002L), smoke.PM = c(2, 6)), path)
    from <- amadeus::process_liu(path, "2007-01-01")
    boundaries <- terra::vect(
      c("POLYGON ((0 0, 1000 0, 1000 1000, 0 1000, 0 0))",
        "POLYGON ((1000 0, 2000 0, 2000 1000, 1000 1000, 1000 0))",
        "POLYGON ((2000 0, 3000 0, 3000 1000, 2000 1000, 2000 0))"),
      crs = "EPSG:5070"
    )
    boundaries$ZCTA5 <- c("01001", "01002", "01003")
    tracts <- terra::vect(
      c("POLYGON ((500 0, 3000 0, 3000 1000, 500 1000, 500 0))",
        "POLYGON ((4000 0, 5000 0, 5000 1000, 4000 1000, 4000 0))"),
      crs = "EPSG:5070"
    )
    tracts$site_id <- c("covered", "outside")
    result <- amadeus::calculate_liu(from, tracts, boundaries = boundaries, geom = "sf")
    testthat::expect_s3_class(result, "sf")
    testthat::expect_equal(result$smoke.PM, c((2 * 500 + 6 * 1000) / 1500, NA),
                           tolerance = 1e-4)
  }
)
