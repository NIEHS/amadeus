# Select spatial features within an extent

Apply an extent through spatial subsetting, converting data-frame inputs
to a `SpatVector` before selection.

## Usage

``` r
apply_extent(data, extent, geom)
```

## Arguments

- data:

  sf, SpatVector, or data.frame. Spatial features to select.

- extent:

  numeric(4) or SpatExtent. Bounds ordered as
  `c(xmin, xmax, ymin, ymax)` in the same CRS as `data`. For data-frame
  inputs, bounds and coordinates are interpreted as EPSG:4326.

- geom:

  character(1) or character(2). Geometry column for WKT data, or
  coordinate columns such as `c("lon", "lat")`. Passed to
  [`terra::vect()`](https://rspatial.github.io/terra/reference/vect.html)
  only for data-frame inputs; it can be omitted for spatial inputs.

## Value

An sf object for sf inputs, or a `SpatVector` for SpatVector and
data-frame inputs, containing the selected features.

## Details

The extent is assigned the input CRS for sf inputs. No coordinate
transformation is performed. Selection uses `data[extent, ]` and follows
the spatial subsetting behavior of the input class.

## See also

[`terra::ext()`](https://rspatial.github.io/terra/reference/ext.html),
[`terra::vect()`](https://rspatial.github.io/terra/reference/vect.html),
[`sf::st_filter()`](https://r-spatial.github.io/sf/reference/st_join.html)

## Author

amadeus contributors

## Examples

``` r
apply_extent(
  data.frame(lon = c(-78.8, -90), lat = c(35.9, 40)),
  extent = c(-80, -77, 34, 37),
  geom = c("lon", "lat")
)
#> class       : SpatVector
#> geometry    : points
#> dimensions  : 1, 0  (geometries, attributes)
#> extent      : -78.8, -78.8, 35.9, 35.9  (xmin, xmax, ymin, ymax)
#> coord. ref. : lon/lat WGS 84 (EPSG:4326)
```
