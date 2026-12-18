# Process local HRRR GRIB2 files

Select one catalogued HRRR field and forecast lead from local GRIB2
files and combine the matching layers into a SpatRaster with time
metadata.

## Usage

``` r
process_hrrr(
  date = c("2021-05-04", "2021-05-04"),
  variable = NULL,
  forecast_hour = 0,
  path = NULL,
  extent = NULL,
  daily_agg = FALSE,
  fun = "mean",
  accumulation = NULL,
  ...
)
```

## Arguments

- date:

  character(1 or 2). One model initialization date or inclusive range
  endpoints in `"YYYY-MM-DD"` format. Endpoints may be supplied in
  either order. These dates filter filenames; forecast valid times can
  fall outside the initialization-date range.

- variable:

  character(1). Required full reference layer name from
  [`metadata_hrrr()`](https://niehs.github.io/amadeus/reference/metadata_hrrr.md)'s
  `layer_name` column. For example, use
  `metadata_hrrr("TMP_2MAGL")$layer_name`. The default `NULL` must be
  replaced with a catalogue label; short names and variable codes are
  not accepted directly.

- forecast_hour:

  numeric(1). Whole-number forecast lead from 0 through 48, inclusive.
  Defaults to 0. Only filenames with this lead are selected.

- path:

  character. Directory or directories containing files named by
  [`download_hrrr()`](https://niehs.github.io/amadeus/reference/download_hrrr.md),
  such as `"hrrr.20180101.t00z.wrfsfcf00.grib2"`. Supply the sector
  directory, for example `"data/hrrr/conus"`. Searches are not
  recursive, and individual file paths are not accepted.

- extent:

  NULL, numeric(4), or SpatExtent. Optional read window in the files'
  coordinate reference system, ordered as `c(xmin, xmax, ymin, ymax)`.
  The default `NULL` reads the full extent.

- daily_agg:

  logical(1). Reserved argument, currently ignored. The function retains
  the source time steps even when `TRUE`.

- fun:

  character(1). Reserved argument, currently ignored. No temporal
  aggregation is performed here.

- accumulation:

  numeric(1) or NULL. Whole-hour precipitation accumulation duration
  from 1 through 48, passed to
  [`metadata_hrrr()`](https://niehs.github.io/amadeus/reference/metadata_hrrr.md).
  Use the same value when obtaining `variable` from the catalogue. This
  describes the APCP interval independently of `forecast_hour`; `NULL`
  uses the unprefixed reference label.

- ...:

  Reserved arguments. Currently unused.

## Value

A SpatRaster with the source CRS, decoded values and units, POSIXct time
metadata, and layer names of the form `"<short_name>_YYYYMMDD_HHMM"`,
for example `"TMP_2MAGL_20180101_0000"`.

## Details

Filename selection includes all matching initialization cycles and the
`prs`, `nat`, `sfc`, and `subh` product codes at the requested lead. Use
directories containing the intended product and sector to avoid mixing
overlapping fields. An error is raised when no matching paths are found.

Files are read with `terra::rast(..., md = FALSE)`. Within each file,
`variable` is matched as a literal, case-insensitive substring of the
raster layer labels. Those labels must be compatible with the catalogue
entry; see
[`metadata_hrrr()`](https://niehs.github.io/amadeus/reference/metadata_hrrr.md)
for GDAL label and unit differences.

Layers retain file and band order. The function does not sort by valid
time, remove duplicate times, reproject, or convert measurement units.
Raster times are converted to POSIXct and used to form layer names,
without setting an explicit time zone during formatting. Temporal
summaries can be requested through `.by_time` in
[`calculate_hrrr()`](https://niehs.github.io/amadeus/reference/calculate_hrrr.md).

## See also

[`metadata_hrrr()`](https://niehs.github.io/amadeus/reference/metadata_hrrr.md),
[`download_hrrr()`](https://niehs.github.io/amadeus/reference/download_hrrr.md),
[`calculate_hrrr()`](https://niehs.github.io/amadeus/reference/calculate_hrrr.md),
[`resolve_paths()`](https://niehs.github.io/amadeus/reference/resolve_paths.md)

## Author

Mitchell Manware

## Examples

``` r
if (FALSE) { # \dontrun{
temperature <- metadata_hrrr("TMP_2MAGL")
hrrr <- amadeus:::process_hrrr(
  date = "2018-01-01",
  variable = temperature$layer_name,
  forecast_hour = 0,
  path = "data/hrrr/conus"
)

precipitation <- metadata_hrrr("APCP_SFC", accumulation = 1)
hrrr_precipitation <- amadeus:::process_hrrr(
  date = "2018-01-01",
  variable = precipitation$layer_name,
  forecast_hour = 1,
  accumulation = 1,
  path = "data/hrrr/conus"
)
} # }
```
