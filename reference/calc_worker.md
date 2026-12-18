# Perform covariate extraction

Extract covariate values from `SpatRaster` object passed from
`process_*()`.

## Usage

``` r
calc_worker(
  dataset,
  from,
  locs_vector,
  locs_df,
  fun = "mean",
  variable = 1,
  time,
  time_type = c("date", "hour", "year", "yearmonth", "timeless"),
  radius,
  level = NULL,
  max_cells = 1e+08,
  weights = NULL,
  ...
)
```

## Arguments

- dataset:

  character(1). Dataset name.

- from:

  SpatRaster(1). Cleaned `SpatRaster` object.

- locs_vector:

  SpatVector(1). Cleaned `SpatVector` object passed from
  [`calc_prepare_locs()`](https://niehs.github.io/amadeus/reference/calc_prepare_locs.md).
  Contains location point/polygon values.

- locs_df:

  data.frame(1). Cleaned `data.frame` object passed from
  [`calc_prepare_locs()`](https://niehs.github.io/amadeus/reference/calc_prepare_locs.md).
  Contains location identifiers, with one row per feature in
  `locs_vector`, in the same order.

- fun:

  character(1). Summary operation for polygon or weighted point
  extraction, passed to
  [`exactextractr::exact_extract()`](https://isciences.gitlab.io/exactextractr/reference/exact_extract.html).
  Defaults to `"mean"`; with weights, `"mean"` and `"sum"` use their
  weighted equivalents. Unweighted points return cell values directly.

- variable:

  integer. Position within the layer name containing the variable
  name/code.

- time:

  integer. Position within the layer name containing the time value(s).

- time_type:

  character(1). Type of time observation. One of "date", "hour", "year",
  "yearmonth", "timeless".

- radius:

  integer(1). Buffer distance (m). Passed from
  [`calc_prepare_locs()`](https://niehs.github.io/amadeus/reference/calc_prepare_locs.md).
  Used in column naming.

- level:

  integer. Position within the layer name containing the vertical
  pressure level value (if applicable). Default = `NULL`.

- max_cells:

  integer(1). Maximum number of cells to be read at once. Higher values
  will expedite processing, but will increase memory usage. Maximum
  possible value is `2^31 - 1`. See
  [`exactextractr::exact_extract`](https://isciences.gitlab.io/exactextractr/reference/exact_extract.html)
  for details.

- weights:

  NULL, SpatRaster, polygon SpatVector/sf, or file path. Optional
  weighting surface used for weighted extraction.

- ...:

  Placeholders.

## Value

a `data.frame` object

## Details

Unweighted point extraction uses terra feature IDs to match each
extracted value to its original location metadata. Multipoint features
can therefore produce multiple rows with the same identifier. Metadata
are matched afresh for each raster layer; output rows retain
raster-layer and extraction order.

## See also

[`calc_prepare_locs()`](https://niehs.github.io/amadeus/reference/calc_prepare_locs.md),
[`calc_return_locs()`](https://niehs.github.io/amadeus/reference/calc_return_locs.md),
[`exactextractr::exact_extract()`](https://isciences.gitlab.io/exactextractr/reference/exact_extract.html)

## Author

amadeus contributors

## Examples

``` r
from <- terra::rast(
  nrows = 1, ncols = 1, xmin = 0, xmax = 1, ymin = 0, ymax = 1,
  crs = "EPSG:4326"
)
terra::values(from) <- 10
names(from) <- "temperature"
sites <- calc_prepare_locs(
  from, data.frame(site_id = "A", lon = 0.5, lat = 0.5),
  locs_id = "site_id", radius = 0
)
#> Detected `data.frame` extraction locations...
calc_worker(
  dataset = "skip", from = from,
  locs_vector = sites[[1]], locs_df = sites[[2]],
  time = NULL, time_type = "timeless", radius = 0
)
#> Returning extracted covariates.
#>   site_id temperature_0
#> 1       A            10
```
