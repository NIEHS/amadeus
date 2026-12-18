# Extract the first and last date elements

Select the first and last elements of a date vector or list, preserving
their input order.

## Usage

``` r
fl_dates(dates)
```

## Arguments

- dates:

  A non-empty vector or list of dates, typically a character vector
  returned by
  [`sequence_dates()`](https://niehs.github.io/amadeus/reference/sequence_dates.md).

## Value

A two-element vector or list, as produced by concatenating the first and
last subsets of `dates`. Character input returns a character vector;
list input returns a list. No character coercion is performed.

## Details

Dates are neither sorted nor validated. A single element is repeated so
that the result contains two elements. Input names are retained.

## See also

[`sequence_dates()`](https://niehs.github.io/amadeus/reference/sequence_dates.md)

## Examples

``` r
fl_dates(c("2024-01-01", "2024-01-02", "2024-01-03"))
#> [1] "2024-01-01" "2024-01-03"
fl_dates("2024-01-01")
#> [1] "2024-01-01" "2024-01-01"
```
