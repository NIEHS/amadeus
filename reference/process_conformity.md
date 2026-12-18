# Check location columns and convert to a SpatVector

Require longitude, latitude, and optionally time columns before
converting supported location inputs to a `SpatVector`.

## Usage

``` r
process_conformity(locs = NULL, check_time = FALSE, locs_epsg = "EPSG:4326")
```

## Arguments

- locs:

  sf, SpatVector, or data.frame. Locations containing `lon` and `lat`
  columns, plus `time` when `check_time = TRUE`. These columns are
  required even when the input already has a spatial geometry.

- check_time:

  logical(1). Require a column named `time`. Defaults to `FALSE`; time
  values are not parsed or validated.

- locs_epsg:

  character(1). Coordinate reference system assigned when converting a
  data frame. Defaults to `"EPSG:4326"`. Existing spatial inputs retain
  their coordinate reference system.

## Value

A `SpatVector` for supported inputs. Missing required columns raise an
error.

## See also

[`process_locs_vector()`](https://niehs.github.io/amadeus/reference/process_locs_vector.md),
[`terra::vect()`](https://rspatial.github.io/terra/reference/vect.html)

## Author

Insang Song

## Examples

``` r
process_conformity(data.frame(lon = -78.8, lat = 35.9))
#> class       : SpatVector
#> geometry    : points
#> dimensions  : 1, 2  (geometries, attributes)
#> extent      : -78.8, -78.8, 35.9, 35.9  (xmin, xmax, ymin, ymax)
#> coord. ref. : lon/lat WGS 84 (EPSG:4326)
#> names       :   lon   lat
#> type        : <num> <num>
#> values      : -78.8  35.9
```
