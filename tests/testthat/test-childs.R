testthat::test_that(
  "download_data(dataset_name='childs',download=FALSE): previews original files",
  {
    token_file <- withr::local_tempfile(lines = "fixture-token")
    directory <- file.path(withr::local_tempdir(), "unused")
    testthat::local_mocked_bindings(
      resp_body_json = function(response) {
        list(data = list(latestVersion = list(files = list(
          list(restricted = FALSE, directoryLabel = "10km_grid",
               dataFile = list(id = 23L, filename = "predictions.tab",
                               originalFileName = "predictions.csv")),
          list(restricted = TRUE,
               dataFile = list(id = 24L, filename = "restricted.csv"))
        ))))
      },
      req_perform = function(request) {
        testthat::expect_match(request$url, "DJVMTV", fixed = TRUE)
        testthat::expect_true("X-Dataverse-key" %in% names(request$headers))
        NULL
      },
      .package = "httr2"
    )
    preview <- amadeus::download_data(
      "childs", directory, acknowledgement = TRUE,
      dataverse_token_file = token_file
    )
    testthat::expect_identical(preview$n_files, 1L)
    testthat::expect_identical(preview$files, "10km_grid/predictions.csv")
    testthat::expect_identical(
      preview$urls,
      "https://dataverse.harvard.edu/api/access/datafile/23?format=original"
    )
    testthat::expect_identical(
      preview$destfiles, file.path(directory, "10km_grid", "predictions.csv")
    )
    testthat::expect_false(dir.exists(directory))
  }
)

testthat::test_that(
  "calculate_covariates(covariate='childs'): fills absent smoke days inside the grid",
  {
    directory <- withr::local_tempdir()
    grid <- terra::vect(
      c("POLYGON ((0 0, 1 0, 1 1, 0 1, 0 0))",
        "POLYGON ((1 0, 2 0, 2 1, 1 1, 1 0))"),
      crs = "EPSG:4326"
    )
    grid$ID <- c(100L, 102L)
    grid_file <- file.path(directory, "10km_grid_wgs84.shp")
    terra::writeVector(grid, grid_file)
    path <- file.path(directory, "predictions.csv")
    data.table::fwrite(
      data.frame(grid_id_10km = 100L, date = "2020-09-01", smokePM_pred = 12),
      path
    )

    from <- amadeus::process_covariates(
      "childs", path, grid = grid_file, date = c("2020-09-01", "2020-09-02")
    )
    locs <- data.frame(site_id = c("smoke", "clear", "outside"),
                       lon = c(0.5, 1.5, 3), lat = 0.5)
    result <- amadeus::calculate_covariates("childs", from, locs)
    testthat::expect_equal(result$smoke_pm25_0, c(12, 0, NA, 0, 0, NA))

    polygon <- terra::vect(
      "POLYGON ((0 0, 2 0, 2 1, 0 1, 0 0))", crs = "EPSG:4326"
    )
    polygon$site_id <- "both"
    monthly <- amadeus::calculate_childs(
      from, polygon, .by_time = "month", geom = "sf"
    )
    testthat::expect_s3_class(monthly, "sf")
    testthat::expect_equal(monthly$smoke_pm25_0, 3, tolerance = 0.001)
  }
)
