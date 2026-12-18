# Parse netCDF day codes from layer names

Convert numeric day codes in layer names, such as
`"precipitation_amount_day=43101"`, to dates relative to an origin.

## Usage

``` r
process_parse_ncdf_day_codes(
  layer_names,
  source = "gridmet",
  origin = "1900-01-01"
)
```

## Arguments

- layer_names:

  character. Names ending in an equals sign followed by a non-negative
  integer day code. Bare numeric strings are also accepted.

- source:

  character(1). Source label used in parsing errors. Defaults to
  `"gridmet"`.

- origin:

  character(1) or Date(1). Origin for numeric day codes, passed to
  [`base::as.Date()`](https://rdrr.io/r/base/as.Date.html). Defaults to
  `"1900-01-01"`.

## Value

A Date vector in the same order as `layer_names`. An error is raised if
any name cannot be parsed as a non-negative integer day code.

## See also

[`process_gridmet()`](https://niehs.github.io/amadeus/reference/process_gridmet.md),
[`base::as.Date()`](https://rdrr.io/r/base/as.Date.html)

## Author

amadeus contributors

## Examples

``` r
process_parse_ncdf_day_codes(
  c("precipitation_amount_day=43101", "precipitation_amount_day=43102")
)
#> [1] "2018-01-03" "2018-01-04"
```
