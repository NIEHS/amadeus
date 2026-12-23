testthat::test_that(
  "process_di_pm25(path=GeoTIFF): orders dated raster layers",
  {
    directory <- withr::local_tempdir()
    raster <- terra::rast(nrows = 2, ncols = 2, xmin = -79, xmax = -77,
                          ymin = 35, ymax = 37, crs = "EPSG:4326")
    terra::values(raster) <- 1:4
    files <- file.path(directory, c("20161102.tif", "20161101.tif"))
    terra::writeRaster(raster + 1, files[1])
    terra::writeRaster(raster, files[2])
    result <- amadeus::process_di_pm25(files)
    testthat::expect_equal(terra::time(result), as.Date(c("2016-11-01", "2016-11-02")))
    testthat::expect_equal(as.numeric(terra::values(result)[1, ]), c(1, 2))
  }
)

testthat::test_that(
  "download_di_pm25(download=TRUE,files=grid): selects the requested archive path",
  {
    token_file <- withr::local_tempfile(lines = "fixture-token")
    directory <- withr::local_tempdir()
    testthat::local_mocked_bindings(
      resp_body_json = function(response) {
        list(data = list(latestVersion = list(files = list(
          list(directoryLabel = "grid",
               dataFile = list(id = 21L, filename = "cells.gpkg")),
          list(dataFile = list(id = 22L, filename = "prediction.zip"))
        ))))
      },
      req_perform = function(request) {
        testthat::expect_match(request$url, "58C6HG", fixed = TRUE)
        NULL
      },
      .package = "httr2"
    )
    testthat::local_mocked_bindings(
      download_run = function(urls, destfiles, ...) {
        testthat::expect_identical(
          urls, "https://dataverse.harvard.edu/api/access/datafile/21?format=original"
        )
        testthat::expect_identical(
          destfiles, file.path(normalizePath(directory), "grid/cells.gpkg")
        )
        list(success = 1)
      },
      .package = "amadeus"
    )
    result <- amadeus::download_di_pm25(
      directory, acknowledgement = TRUE, files = "grid/cells.gpkg",
      download = TRUE, dataverse_token_file = token_file
    )
    testthat::expect_equal(result$success, 1)
  }
)

testthat::test_that(
  "calculate_covariates(covariate='di_pm25'): extracts daily ambient predictions",
  {
    directory <- withr::local_tempdir()
    grid <- file.path(directory, "grid.csv")
    path <- file.path(directory, "prediction.rds")
    cells <- expand.grid(longitude = c(-78, -77.99), latitude = c(36, 36.01))
    cells$grid_id <- c(12L, 33L, 19L, 25L)
    data.table::fwrite(cells, grid)
    saveRDS(data.frame(grid_id = c(12L, 33L, 12L),
                       date = c(20060101L, 20060101L, 20060102L),
                       pm25 = c(8, 14, 10)), path)

    raster <- amadeus::process_covariates("di_pm25", path, grid = grid)
    testthat::expect_s4_class(raster, "SpatRaster")
    testthat::expect_equal(
      terra::time(raster), as.Date(c("2006-01-01", "2006-01-02"))
    )
    locations <- data.frame(site_id = c("a", "b"), lon = c(-78, -77.99), lat = 36)
    result <- amadeus::calculate_covariates("di_pm25", raster, locations)
    testthat::expect_equal(result$di.pm25_0, c(8, 14, 10, NA))

    gpkg <- file.path(directory, "grid.gpkg")
    centres <- terra::vect(cells, geom = c("longitude", "latitude"),
                           crs = "EPSG:4326")
    terra::writeVector(centres, gpkg)
    one_day <- amadeus::process_di_pm25(path, gpkg, date = "2006-01-02")
    testthat::expect_equal(terra::time(one_day), as.Date("2006-01-02"))
  }
)
