################################################################################
# {amadeus} helpers to read packaged metadata catalogs.
################################################################################

################################################################################
#' Read packaged metadata catalogs
#' @description
#' Read all `.json` files in the installed `extdata/schema` directory. Return
#' a named list containing the complete parsed catalog and a product lookup
#' table for each file.
#' @details
#' Each call reads all matching JSON files. Catalogs are expected to have been
#' validated against the shared schema before inclusion in the package; this
#' function does not perform schema validation. Product identifiers, references,
#' URLs, and descriptive values are retained as stored in each catalog. The
#' returned metadata can include products whose download or processing routes
#' are not yet implemented by the package.
#'
#' In the data frame, absent or JSON-null optional character fields become
#' `NA_character_`. Dates remain character strings and CRS values remain schema
#' identifiers. Authentication requirements are resolved by matching each
#' product's `data_source` reference to a `data_sources$id` entry and reading
#' its `requires_authentication` value. A missing source match or missing
#' authentication value produces logical `NA`.
#'
#' File extensions are derived from `format_details$filename_pattern` and
#' include the leading period. An absent pattern or a pattern without an
#' extension produces `NA_character_`.
#' @return
#' A list named by catalog filenames with the `.json` suffix removed, in
#' [base::list.files()] order. Each entry contains:
#' \describe{
#'   \item{list}{The complete parsed JSON catalog, including all sections
#'     present in the file.}
#'   \item{df}{A data frame with one row per product, in catalog order.}
#' }
#'
#' Each `df` entry has the following columns. All columns are character except
#' the logical `requires_token` column.
#' \describe{
#'   \item{name}{Product name from the schema.}
#'   \item{doi}{Product Digital Object Identifier, when provided.}
#'   \item{crs}{Product coordinate reference system identifier.}
#'   \item{temporal_coverage_start}{Earliest date recorded for the product.}
#'   \item{access_url}{Product access URL, which may identify a catalog page
#'     or a download directory.}
#'   \item{product_version}{Product version recorded in the schema.}
#'   \item{requires_token}{Whether the product's data source requires
#'     authentication.}
#'   \item{extension}{File extension derived from the filename pattern.}
#'   \item{id}{Product identifier used by schema references.}
#'   \item{data_source}{Reference to a record in `data_sources`.}
#'   \item{grid_definition}{Reference to a record in `grid_definitions`.}
#'   \item{temporal_resolution}{Temporal resolution category.}
#'   \item{temporal_resolution_iso}{ISO 8601 duration describing temporal
#'     resolution, when applicable.}
#'   \item{temporal_alignment}{Position of timestamps within their observation
#'     or aggregation intervals, when specified.}
#'   \item{day_boundary_convention}{Convention used to define daily periods.}
#'   \item{filename_pattern}{Product filename pattern from `format_details`.}
#' }
#' @seealso [.onLoad()], [jsonlite::read_json()]
#' @examples
#' metadata <- amadeus:::read_metadata()
#' names(metadata)
#'
#' catalog <- metadata[[1L]]
#' names(catalog$list)
#' head(catalog$df[c("name", "temporal_resolution", "requires_token")])
#' @keywords internal
read_metadata <- function() {
  # ----------------------------------------------------------------------------
  # Find packaged JSON catalogs.
  chr_jsons <- list.files(
    system.file("extdata", "schema", package = "amadeus", mustWork = TRUE),
    pattern = "\\.json$"
  )
  # ----------------------------------------------------------------------------
  # Preserve absent optional character fields as missing values.
  chr_or_na <- function(x) if (is.null(x)) NA_character_ else x
  # ----------------------------------------------------------------------------
  # Read each catalog and derive its product lookup table.
  list_metadata <- lapply(
    chr_jsons,
    function(x) {
      # ------------------------------------------------------------------------
      # Read the complete JSON catalog.
      list_x <- jsonlite::read_json(
        system.file(
          "extdata",
          "schema",
          x,
          package = "amadeus",
          mustWork = TRUE
        )
      )
      # ------------------------------------------------------------------------
      # Resolve authentication requirements.
      lgl_auth <- stats::setNames(
        vapply(
          list_x$data_sources,
          function(r) {
            if (is.null(r$requires_authentication)) {
              NA
            } else {
              r$requires_authentication
            }
          },
          logical(1)
        ),
        vapply(list_x$data_sources, function(v) v$id, character(1))
      )
      # ------------------------------------------------------------------------
      # Extract metadata for each product; store as data.frame.
      df_x <- do.call(
        rbind,
        lapply(
          list_x$products,
          function(p) {
            chr_pattern <- chr_or_na(p$format_details$filename_pattern)
            chr_extension <- tools::file_ext(chr_pattern)
            data.frame(
              name = p$name,
              doi = chr_or_na(p$doi),
              crs = chr_or_na(p$crs),
              temporal_coverage_start = chr_or_na(p$temporal_coverage_start),
              access_url = chr_or_na(p$access_url),
              product_version = chr_or_na(p$product_version),
              requires_token = unname(lgl_auth[p$data_source]),
              extension = if (is.na(chr_extension) || !nzchar(chr_extension)) {
                NA_character_
              } else {
                paste0(".", chr_extension)
              },
              id = p$id,
              data_source = p$data_source,
              grid_definition = chr_or_na(p$grid_definition),
              temporal_resolution = chr_or_na(p$temporal_resolution),
              temporal_resolution_iso = chr_or_na(p$temporal_resolution_iso),
              temporal_alignment = chr_or_na(p$temporal_alignment),
              day_boundary_convention = chr_or_na(p$day_boundary_convention),
              filename_pattern = chr_pattern,
              stringsAsFactors = FALSE
            )
          }
        )
      )
      list(list = list_x, df = df_x)
    }
  )
  # ----------------------------------------------------------------------------
  # Name entries by catalog filename without the .json suffix.
  names(list_metadata) <- gsub("\\.json$", "", chr_jsons)
  # ----------------------------------------------------------------------------
  list_metadata
}

################################################################################
