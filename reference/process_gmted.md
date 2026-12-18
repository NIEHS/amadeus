# Process elevation data

The `process_gmted()` function imports and cleans raw elevation data,
returning a single `SpatRaster` object.

## Usage

``` r
process_gmted(variable = NULL, path = NULL, extent = NULL, ...)
```

## Arguments

- variable:

  character(2). Vector containing the GMTED statistic first and the
  resolution second. (Example: variable = c("Breakline Emphasis", "7.5
  arc-seconds")).

  - Statistic options: "Breakline Emphasis", "Systematic Subsample",
    "Median Statistic", "Minimum Statistic", "Mean Statistic", "Maximum
    Statistic", "Standard Deviation Statistic"

  - Resolution options: "30 arc-seconds", "15 arc-seconds", "7.5
    arc-seconds"

- path:

  character(1). Directory with downloaded GMTED "\*\_grd" folder
  containing .adf files.

- extent:

  NULL, numeric(4), or SpatExtent. Optional read window in the raster
  CRS, ordered as `c(xmin, xmax, ymin, ymax)`. If `NULL` (default), the
  entire raster is loaded.

- ...:

  Placeholders.

## Value

a `SpatRaster` object

## Note

The `SpatRaster` layer name is constructed from the selected statistic,
resolution, and release year (2010), for example
`"elevation_be75_2010"`. Generic archive filenames such as
`"w001001.adf"` do not determine the layer name.

## See also

[`download_gmted()`](https://niehs.github.io/amadeus/reference/download_gmted.md),
[`calculate_gmted()`](https://niehs.github.io/amadeus/reference/calculate_gmted.md)

## Author

Mitchell Manware

## Examples

``` r
## NOTE: Example is wrapped in `\dontrun{}` as function requires a large
##       amount of data which is not included in the package.
if (FALSE) { # \dontrun{
gmted <- process_gmted(
  variable = c("Breakline Emphasis", "7.5 arc-seconds"),
  path = "./data/be75_grd"
)
} # }
```
