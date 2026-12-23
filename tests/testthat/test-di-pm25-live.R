testthat::test_that(
  "download_di_pm25(download=FALSE): lists public files without downloading them",
  {
    skip_if_no_live_tests()
    testthat::skip_if_offline("dataverse.harvard.edu")
    testthat::skip_if(!file.exists(path.expand("~/.dataversetoken")))
    preview <- amadeus::download_di_pm25(
      withr::local_tempdir(), acknowledgement = TRUE, download = FALSE
    )
    testthat::expect_gt(preview$n_files, 0L)
    testthat::expect_match(preview$urls[1L], "/api/access/datafile/")
  }
)
