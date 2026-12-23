testthat::test_that(
  "download_acag(download=FALSE,year=2000): lists published ACAG NetCDFs",
  {
    skip_if_no_live_tests()
    testthat::skip_if_offline("satpmdata.s3.us-east-1.amazonaws.com")
    preview <- amadeus::download_acag(
      year = 2000, directory_to_save = withr::local_tempdir(),
      acknowledgement = TRUE
    )
    testthat::expect_identical(
      basename(preview$destfiles), "V6NA01.CNNPM25.SO4.200001-200012.nc"
    )
  }
)
