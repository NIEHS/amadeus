# Resolve local paths by filename pattern and date range

Search immediate entries in input directories for names matching a
regular expression, then retain paths containing a date in the requested
range.

## Usage

``` r
resolve_paths(date, path, pattern, hyphen = TRUE)
```

## Arguments

- date:

  character(1) or character(2). A single date or inclusive range
  endpoints in `"YYYY-MM-DD"` format. Endpoints may be supplied in
  either order. Dates must be between `"1950-01-01"` and
  [`base::Sys.Date()`](https://rdrr.io/r/base/Sys.time.html), inclusive.

- path:

  character. Directory path or paths passed to
  [`base::list.files()`](https://rdrr.io/r/base/list.files.html). Supply
  directories, not individual file paths.

- pattern:

  character(1). Regular expression used by
  [`base::list.files()`](https://rdrr.io/r/base/list.files.html) to
  select names. Matching is case-sensitive.

- hyphen:

  logical(1). Whether the date strings matched against paths contain
  hyphens. Defaults to `TRUE`, matching `"2024-01-01"`; use `FALSE` to
  match `"20240101"`.

## Value

A non-empty character vector of matching paths, including their input
directory prefix. Paths are not normalized to absolute paths. An error
is raised when no paths match both the pattern and date range.

## Details

[`sequence_dates()`](https://niehs.github.io/amadeus/reference/sequence_dates.md)
validates the date range, orders its endpoints, and includes every day.
Date strings are matched against the full returned paths, including
directory names, without inspecting file contents.

Subdirectories are not searched. Directory entries can be returned if
their names match `pattern` and their paths contain a requested date.
Hidden entries are excluded by the defaults of
[`base::list.files()`](https://rdrr.io/r/base/list.files.html). Repeated
paths are removed while preserving their first occurrence.

## See also

[`sequence_dates()`](https://niehs.github.io/amadeus/reference/sequence_dates.md),
[`base::list.files()`](https://rdrr.io/r/base/list.files.html)

## Author

amadeus contributors

## Examples

``` r
if (FALSE) { # \dontrun{
resolve_paths(
  date = "2021-05-04",
  path = "data/hrrr/conus",
  pattern = "^hrrr\\.[0-9]{8}\\.t[0-9]{2}z\\.wrfsfcf00\\.grib2$",
  hyphen = FALSE
)
} # }
```
