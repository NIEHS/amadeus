testthat::test_that(
  "download_data(dataset_name='acag',year=2000): selects NetCDFs from the S3 catalog",
  {
    keys <- c(
      "V6NA01/CNNSO4/Monthly/V6NA01.CNNPM25.SO4.200002-200002.nc",
      "V6NA01/CNNSO4/Monthly/V6NA01.CNNPM25.SO4.200101-200101.nc",
      "V6NA01/CNNSO4/Monthly/V6NA01.CNNPM25.SO4.200001-200001.nc"
    )
    testthat::local_mocked_bindings(
      req_perform = function(request) {
        testthat::expect_match(request$url, "satpmdata.s3", fixed = TRUE)
        testthat::expect_match(request$url, "CNNSO4", fixed = TRUE)
        NULL
      },
      resp_body_xml = function(response) {
        xml2::read_xml(paste0(
          '<ListBucketResult xmlns="http://s3.amazonaws.com/doc/2006-03-01/">',
          paste0("<Contents><Key>", keys, "</Key></Contents>", collapse = ""),
          "</ListBucketResult>"
        ))
      },
      .package = "httr2"
    )
    preview <- amadeus::download_data(
      "acag", withr::local_tempdir(), acknowledgement = TRUE,
      year = 2000, resolution_temporal = "monthly"
    )
    testthat::expect_equal(basename(preview$destfiles), basename(keys[c(3, 1)]))
    testthat::expect_equal(preview$n_files, 2L)
  }
)

testthat::test_that(
  "calculate_covariates(covariate='acag'): extracts component values by period",
  {
    testthat::skip_if_not_installed("ncdf4")
    path <- withr::local_tempdir()
    raster <- terra::rast(nrow = 2, ncol = 2, xmin = -79, xmax = -77,
                          ymin = 34, ymax = 36, crs = "EPSG:4326")
    terra::values(raster) <- 1:4
    first <- file.path(path, "V6NA01.CNNPM25.SO4.200001-200001.nc")
    next_month <- file.path(path, "V6NA01.CNNPM25.SO4.200002-200002.nc")
    archive <- file.path(path, "V5NA04.02.HybridSO4-SO4.NorthAmerica.2000-2000-APR.nc")
    terra::writeCDF(raster, first, varname = "SO4")
    terra::writeCDF(raster + 10, next_month, varname = "SO4")
    terra::writeCDF(raster, archive, varname = "SO4")
    from <- amadeus::process_covariates("acag", c(next_month, first))
    testthat::expect_equal(terra::time(from), as.Date(c("2000-01-01", "2000-02-01")))
    results <- amadeus::calculate_covariates(
      "acag", from, data.frame(site_id = "a", lon = -78.5, lat = 35.5)
    )
    testthat::expect_equal(results$so4_0, c(1, 11))
    testthat::expect_equal(
      terra::time(amadeus::process_acag(archive)), as.Date("2000-04-01")
    )
  }
)
