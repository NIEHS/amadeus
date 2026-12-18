# Prepare extraction locations as a SpatVector

Convert supported locations to a `SpatVector`, project them to the
requested coordinate reference system, and apply an optional buffer.

## Usage

``` r
process_locs_vector(locs, crs, radius)
```

## Arguments

- locs:

  SpatVector, sf, or data.frame. Extraction locations. Data frames,
  including data.table objects, must contain `lon` and `lat` columns in
  longitude and latitude degrees (EPSG:4326). Spatial inputs use their
  existing coordinate reference system.

- crs:

  character(1). Target coordinate reference system accepted by
  [`terra::project()`](https://rspatial.github.io/terra/reference/project.html),
  such as an EPSG code or WKT string.

- radius:

  numeric(1). Non-negative buffer distance passed to
  [`process_locs_radius()`](https://niehs.github.io/amadeus/reference/process_locs_radius.md)
  after projection. Zero retains unbuffered geometry. Positive distances
  are in meters for longitude/latitude coordinates and in the target CRS
  map units for projected coordinates.

## Value

A `SpatVector` in the requested CRS, buffered when `radius > 0`. A
message identifies the input type; unsupported types or data frames
missing coordinate columns raise an error.

## See also

[`process_locs_radius()`](https://niehs.github.io/amadeus/reference/process_locs_radius.md),
[`terra::vect()`](https://rspatial.github.io/terra/reference/vect.html),
[`terra::project()`](https://rspatial.github.io/terra/reference/project.html)

## Author

amadeus contributors

## Examples

``` r
process_locs_vector(
  data.frame(site_id = "A", lon = -78.8, lat = 35.9),
  crs = "EPSG:4326", radius = 0
)
#> Detected `data.frame` extraction locations...
#> class       : SpatVector
#> geometry    : points
#> dimensions  : 1, 3  (geometries, attributes)
#> extent      : -78.8, -78.8, 35.9, 35.9  (xmin, xmax, ymin, ymax)
#> coord. ref. : lon/lat WGS 84 (EPSG:4326)
#> names       : site_id   lon   lat
#> type        :   <chr> <num> <num>
#> values      :       A -78.8  35.9
```
