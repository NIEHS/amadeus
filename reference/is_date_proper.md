# Check whether date input can be formatted

Attempt to format date input with
[`base::strftime()`](https://rdrr.io/r/base/strptime.html) and stop if
that operation raises an error.

## Usage

``` r
is_date_proper(instr = NULL, format = "%Y-%m-%d")
```

## Arguments

- instr:

  character, Date, or POSIXt. Date values passed to
  [`base::strftime()`](https://rdrr.io/r/base/strptime.html). The
  default is `NULL`.

- format:

  character(1). Output format passed to
  [`base::strftime()`](https://rdrr.io/r/base/strptime.html). Defaults
  to `"%Y-%m-%d"`.

## Value

`NULL`, invisibly, when formatting succeeds; otherwise an error.

## Details

This helper checks whether formatting raises an error. It does not
enforce an exact input spelling, compare the formatted output with the
input, or reject missing results produced without an error.

## See also

[`sequence_dates()`](https://niehs.github.io/amadeus/reference/sequence_dates.md),
[`base::strftime()`](https://rdrr.io/r/base/strptime.html)

## Author

Insang Song

## Examples

``` r
is_date_proper("2021-05-04")
```
