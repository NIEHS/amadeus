# Buffer extraction locations

Return locations unchanged for a zero radius, or buffer their geometry
with
[`terra::buffer()`](https://rspatial.github.io/terra/reference/buffer.html)
for a positive radius.

## Usage

``` r
process_locs_radius(locs, radius)
```

## Arguments

- locs:

  SpatVector. Extraction locations with a defined CRS.

- radius:

  numeric(1). Non-negative buffer distance. Units are meters for
  longitude/latitude coordinates and map units for projected
  coordinates.

## Value

A `SpatVector`: the original locations when `radius = 0`, or their
buffers when `radius > 0`.

## Details

Positive buffers use `quadsegs = 180L` to approximate curved boundaries.
Input type and radius validation are left to the caller.

## See also

[`process_locs_vector()`](https://niehs.github.io/amadeus/reference/process_locs_vector.md),
[`terra::buffer()`](https://rspatial.github.io/terra/reference/buffer.html)

## Author

amadeus contributors

## Examples

``` r
sites <- terra::vect(
  data.frame(lon = -78.8, lat = 35.9),
  geom = c("lon", "lat"), crs = "EPSG:4326"
)
process_locs_radius(sites, radius = 1000)
#> class       : SpatVector
#> geometry    : polygons
#> dimensions  : 1, 0  (geometries, attributes)
#> extent      : -78.81108, -78.78892, 35.89099, 35.90901  (xmin, xmax, ymin, ymax)
#> coord. ref. : lon/lat WGS 84 (EPSG:4326)
```
