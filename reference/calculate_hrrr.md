# Calculate covariates from processed HRRR layers

Extract a processed HRRR field at points or summarize it over polygons,
optionally apply weights, and optionally aggregate the resulting time
series.

## Usage

``` r
calculate_hrrr(
  from,
  locs,
  locs_id = NULL,
  radius = 0,
  fun = "mean",
  weights = NULL,
  geom = FALSE,
  .by_time = NULL,
  ...
)
```

## Arguments

- from:

  SpatRaster. A single HRRR field across one or more time steps, as
  returned by
  [`process_hrrr()`](https://niehs.github.io/amadeus/reference/process_hrrr.md).
  Layer names must follow `"<variable>_<level>_YYYYMMDD_HHMM"`, such as
  `"TMP_2MAGL_20180101_0000"`.

- locs:

  sf, SpatVector, or data.frame. Point, multipoint, or polygon locations
  containing `locs_id`. Data frames must contain `lon` and `lat` in
  longitude and latitude degrees (EPSG:4326). Spatial inputs use their
  existing CRS and are transformed to the CRS of `from`.

- locs_id:

  character(1). Required name of the location identifier column. The
  default `NULL` must be replaced with a column present in `locs`.

- radius:

  numeric(1). Non-negative buffer distance, default 0. Buffering uses
  [`terra::buffer()`](https://rspatial.github.io/terra/reference/buffer.html)
  after projection to the CRS of `from`: distances are in map units for
  projected data and metres for longitude/latitude data.

- fun:

  character(1). Spatial summary operation for polygon or weighted
  extraction, default `"mean"`. With weights, `"mean"` and `"sum"` use
  their weighted equivalents. Unweighted, unbuffered points return cell
  values directly. This argument does not control temporal summaries.

- weights:

  NULL, SpatRaster, polygon SpatVector or sf, or character(1). Optional
  weights or a path to them, prepared against the first layer of `from`
  by
  [`calc_prepare_weights()`](https://niehs.github.io/amadeus/reference/calc_prepare_weights.md).
  Defaults to `NULL`.

- geom:

  FALSE or character(1). `FALSE` (default) returns a data.frame; `"sf"`
  or `"terra"` returns spatial output with the prepared, optionally
  buffered geometry in the CRS of `from`.

- .by_time:

  NULL or character(1). Optional temporal summary unit: `"minute"`,
  `"hour"`, `"day"`, `"week"`, `"month"`, `"quarter"`, or `"year"`;
  plural forms are also accepted. Defaults to `NULL`, retaining
  individual layer results. Summaries use the mean with missing values
  removed, grouped by location identifier, time bucket, and level.

- ...:

  Additional arguments to the internal `calc_worker_mirai()`, such as
  `max_cells` for exact extraction. The legacy `.by` argument is
  rejected.

## Value

A data.frame, sf, or SpatVector according to `geom`, containing the
location identifier, POSIXct `time`, a `level` code such as `"2MAGL"`,
and a covariate column named `"<lowercase short_name>_<radius>"`.

## Details

Unweighted points use
[`terra::extract()`](https://rspatial.github.io/terra/reference/extract.html)
with `method = "simple"`. Multipoint results repeat the parent feature's
identifier for each extracted point. Polygons and weighted points use
[`exactextractr::exact_extract()`](https://isciences.gitlab.io/exactextractr/reference/exact_extract.html).
Spatial extraction uses the decoded values and units in `from`.

Extraction runs sequentially unless a mirai daemon pool is already
active. With daemons, raster source and band metadata are packed for
each worker and prepared locations are shared through
[`mori::share()`](https://mori.r-lib.org/reference/share.html). Workers
must run on the same host, have access to the raster files, and load the
same amadeus code and dependencies. The caller creates, initializes, and
stops the pool.

Output names retain both variable and level, followed by the buffer
radius, for example `"tmp_2magl_0"` or `"ugrd_10magl_1000"`. These names
are retained when `.by_time` is used. Temporal aggregation always uses a
mean, including for precipitation and when `fun = "sum"` is used for
spatial extraction.

## See also

[`process_hrrr()`](https://niehs.github.io/amadeus/reference/process_hrrr.md),
[`metadata_hrrr()`](https://niehs.github.io/amadeus/reference/metadata_hrrr.md),
[`calc_prepare_weights()`](https://niehs.github.io/amadeus/reference/calc_prepare_weights.md),
[`mirai::daemons()`](https://mirai.r-lib.org/reference/daemons.html),
[`mirai::everywhere()`](https://mirai.r-lib.org/reference/everywhere.html)

## Author

Mitchell Manware

## Examples

``` r
# A small synthetic raster using the processed HRRR naming convention.
from <- terra::rast(
  nrows = 2, ncols = 2, xmin = -80, xmax = -78, ymin = 34, ymax = 36,
  crs = "EPSG:4326"
)
terra::values(from) <- 1:4
names(from) <- "TMP_2MAGL_20180101_0000"
terra::time(from) <- as.POSIXct("2018-01-01", tz = "UTC")
locs <- data.frame(site_id = "A", lon = -79.5, lat = 35.5)
amadeus:::calculate_hrrr(from, locs, locs_id = "site_id")
#> Running in sequence.
#> Calculating TMP_2MAGL covariates at 2MAGL for 2018-01-01...
#>   site_id       time level tmp_2magl_0
#> 1       A 2018-01-01 2MAGL           1
```
