# Resolve gridMET and TerraClimate variable codes

Match variable codes or descriptive names against the source-specific
lookup table for download and processing functions.

## Usage

``` r
process_variable_codes(variables, source = c("gridmet", "terraclimate"))
```

## Arguments

- variables:

  character. A vector of variable codes or a vector of descriptive
  names. Matching is case-insensitive; names and codes should not be
  mixed in the same call.

- source:

  character(1). Supply either `"gridmet"` or `"terraclimate"`.

## Value

A character vector of variable codes. Code inputs use the lookup table's
capitalization; codes resolved from descriptive names are converted to
lowercase.

## Details

For gridMET, the code aliases `"spei"` and `"eddi"` select `"spei30d"`
and `"eddi30d"`, respectively. Unknown variables raise an error. Input
order and repeated selections are preserved.

## See also

[`process_gridmet_codes()`](https://niehs.github.io/amadeus/reference/process_gridmet_codes.md),
[`process_terraclimate_codes()`](https://niehs.github.io/amadeus/reference/process_terraclimate_codes.md)

## Author

amadeus contributors

## Examples

``` r
process_variable_codes(c("pr", "tmmx"), source = "gridmet")
#> [1] "pr"   "tmmx"
process_variable_codes("Precipitation", source = "terraclimate")
#> [1] "ppt"
```
