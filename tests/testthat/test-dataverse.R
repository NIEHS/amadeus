testthat::test_that(
  "download_dataverse(download=FALSE): reports a metadata redirect without creating files",
  {
    token_file <- withr::local_tempfile(lines = "fixture-token")
    destination <- file.path(withr::local_tempdir(), "unused")
    testthat::local_mocked_bindings(
      req_perform = function(request) {
        testthat::expect_match(request$url, "10.7910", fixed = TRUE)
        testthat::expect_false(request$options$followlocation)
        NULL
      },
      resp_body_json = function(response) stop("Unexpected content type"),
      resp_status = function(response) 301L,
      .package = "httr2"
    )
    testthat::expect_error(
      amadeus:::download_dataverse(
        doi = "10.7910/DVN/TEST", directory_to_save = destination,
        acknowledgement = TRUE, files = NULL, download = FALSE,
        dataverse_token_file = token_file, hash = FALSE,
        show_progress = FALSE, max_tries = 1L, rate_limit = 2
      ),
      "did not return JSON metadata.*HTTP 301"
    )
    testthat::expect_false(dir.exists(destination))
  }
)

testthat::test_that(
  "download_dataverse(download=TRUE,files=NULL): requires selecting files before connecting",
  {
    testthat::expect_error(
      amadeus:::download_dataverse(
        doi = "10.7910/DVN/TEST", directory_to_save = tempdir(),
        acknowledgement = TRUE, files = NULL, download = TRUE,
        dataverse_token_file = tempfile(), hash = FALSE,
        show_progress = FALSE, max_tries = 1L, rate_limit = 2
      ),
      "Use the preview to select"
    )
  }
)
