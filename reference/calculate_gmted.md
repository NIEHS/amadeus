# Calculate elevation covariates

Extract timeless elevation covariates at point or polygon locations.
Results contain `locs_id` and the elevation variable, with geometry when
requested. No `time` column is generated. Elevation variable column name
follows the pattern `<statistic><resolution>_<radius>`, retaining the
statistic and resolution codes from the processed raster. For example,
`be75_0` identifies breakline emphasis at 7.5 arc-seconds without a
buffer, and `ds30_1000` identifies systematic subsampling at 30
arc-seconds with a 1,000 m buffer.

## Usage

``` r
calculate_gmted(
  from,
  locs,
  locs_id = NULL,
  radius = 0,
  fun = "mean",
  weights = NULL,
  geom = FALSE,
  ...
)
```

## Arguments

- from:

  SpatRaster(1). Output from
  [`process_gmted()`](https://niehs.github.io/amadeus/reference/process_gmted.md).

- locs:

  data.frame, SpatVector, or sf. Extraction locations containing
  `locs_id`. Data frames require `lon` and `lat` columns in EPSG:4326.

- locs_id:

  character(1). Name of the location identifier column in `locs`.

- radius:

  numeric(1). Non-negative buffer distance, default 0. Distances are in
  metres for longitude/latitude rasters and map units for projected
  rasters, after locations are transformed to the CRS of `from`.

- fun:

  character(1). Spatial summary operation, default `"mean"`. With
  weights, `"mean"` and `"sum"` use their weighted equivalents.
  Unweighted, unbuffered points return cell values directly.

- weights:

  `NULL`, `SpatRaster`, polygon `SpatVector`/`sf`, or file path.
  Optional weights raster for weighted extraction. If `NULL` (default),
  unweighted extraction is performed.

- geom:

  FALSE or character(1). `FALSE` (default) returns a data.frame; `"sf"`
  or `"terra"` retains the prepared, optionally buffered geometry in the
  coordinate reference system of `from`.

- ...:

  Placeholders

## Value

A data.frame containing the location identifier and a numeric elevation
covariate, or an sf or SpatVector object when requested by `geom`. No
time column is returned.

## Details

Statistic codes are `be` (breakline emphasis), `ds` (systematic
subsample), `md` (median), `mi` (minimum), `mn` (mean), `mx` (maximum),
and `sd` (standard deviation). Resolution codes `75`, `15`, and `30`
represent 7.5, 15, and 30 arc-seconds, respectively. The final suffix is
the buffer radius in the units described above. These column names are
retained for data.frame, sf, and SpatVector outputs.

The 2010 release year remains in the processed raster's layer name and
metadata. It is not an observation time and is not included in
calculated covariates. Results can be joined by the location identifier
alone.

## See also

[`process_gmted()`](https://niehs.github.io/amadeus/reference/process_gmted.md)

## Author

Mitchell Manware

## Examples

``` r
## NOTE: Example is wrapped in `\dontrun{}` as function requires a large
##       amount of data which is not included in the package.
if (FALSE) { # \dontrun{
loc <- data.frame(id = "001", lon = -78.90, lat = 35.97)
calculate_gmted(
  from = gmted, # derived from process_gmted() example
  locs = loc,
  locs_id = "id",
  radius = 0,
  fun = "mean",
  geom = FALSE
)
} # }
```
