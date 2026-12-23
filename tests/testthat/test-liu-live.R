testthat::test_that(
  "download_liu(download=FALSE): references the public Figshare archive",
  {
    skip_if_no_live_tests()
    testthat::skip_if_offline("api.figshare.com")
    preview <- amadeus::download_liu(withr::local_tempdir(), acknowledgement = TRUE)
    metadata <- httr2::request("https://api.figshare.com/v2/articles/25016510/versions/1") |>
      httr2::req_perform() |>
      httr2::resp_body_json()
    testthat::expect_identical(metadata$files[[1L]]$download_url, preview$urls)
    testthat::expect_identical(metadata$files[[1L]]$name, basename(preview$destfiles))
  }
)
