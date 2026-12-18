# Process U.S. EPA AQS daily, hourly, or annual CSV data

Import pre-generated daily, hourly, or annual AQS CSV files, filter
records by time and optionally parameter, and return measurement records
or extraction locations. Spatial outputs and coordinate columns use
WGS84 (EPSG:4326).

## Usage

``` r
process_aqs(
  path = NULL,
  date = c("2018-01-01", "2022-12-31"),
  mode = c("date-location", "available-data", "location"),
  data_field = "Arithmetic.Mean",
  return_format = c("terra", "sf", "data.table"),
  extent = NULL,
  resolution_temporal = c("daily", "hourly", "annual"),
  tz = c("local", "gmt"),
  parameter_code = NULL,
  ...
)
```

## Arguments

- path:

  character. One directory containing CSV files, or one or more CSV file
  paths. Directory searches are not recursive. Each file is checked for
  the AQS columns required by the selected temporal resolution, mode,
  and `data_field` before files are combined.

- date:

  character(1 or 2). A single date or inclusive range endpoints in
  `"YYYY-MM-DD"` format. Endpoints may be supplied in either order.
  Daily and hourly filtering uses the date column selected by `tz`.
  Annual filtering uses `Year` and includes every calendar year covered
  by the date range. A partial-year range or single date selects whole
  annual summaries: `"2020-07-01"` selects records for 2020.

- mode:

  character(1). One of:

  - `"date-location"` (default): each retained site and coordinate
    combination at every requested date for daily data, all 24 hours of
    each date for hourly data, or every requested year for annual data.
    Annual expansion includes requested years without observations for a
    retained location. Measurement columns are omitted.

  - `"available-data"`: distinct retained measurement or summary
    records, including time, `data_field`, and measurement and
    quality-control metadata.

  - `"location"`: unique site and coordinate combinations, without time
    or measurement columns, after time and parameter filtering.

- data_field:

  character. Measurement column name(s), using the names produced by
  [`utils::read.csv()`](https://rdrr.io/r/utils/read.table.html), such
  as `"Arithmetic.Mean"`. Used only for `mode = "available-data"`. When
  omitted, defaults to `"Arithmetic.Mean"` for daily and annual data and
  `"Sample.Measurement"` for hourly data. An explicitly supplied value
  is used unchanged. Annual fields also include
  `"Arithmetic.Standard.Dev"` and `"X98th.Percentile"`.

- return_format:

  character(1). `"terra"` (default), `"sf"`, or `"data.table"`.

- extent:

  NULL, numeric(4), or SpatExtent. Optional spatial subset in WGS84,
  ordered as `c(xmin, xmax, ymin, ymax)`. Applied to `"terra"` and
  `"sf"` results. Ignored with a warning for `"data.table"` results.

- resolution_temporal:

  character(1). `"daily"` (default), `"hourly"`, or `"annual"`. Must
  match the files being read and the resolution requested from
  [`download_aqs()`](https://niehs.github.io/amadeus/reference/download_aqs.md).
  Annual files contain concentration summaries by monitor.

- tz:

  character(1). `"local"` (default) selects `Date.Local` and
  `Time.Local`; `"gmt"` selects `Date.GMT` and `Time.GMT` for hourly
  data. This selects existing CSV fields rather than converting
  timestamps. Daily data always use `Date.Local`; requesting `"gmt"`
  prints a message. Annual data use `Year`; `tz` has no effect on annual
  results.

- parameter_code:

  NULL or integer(1 or more). Optional EPA parameter codes to retain.
  Default `NULL` retains all parameters. Otherwise, supply a non-empty
  vector of positive whole numbers without missing values. Applies to
  all temporal resolutions and modes. Annual downloads contain all
  parameters; use this argument to select parameters during processing.

- ...:

  Reserved arguments. Currently unused.

## Value

A SpatVector, sf, or data.table according to `return_format`, with
`site_id`, `lon`, and `lat`. When present, `time` is a character column:
`"YYYY-MM-DD"` for daily data, `"YYYY-MM-DD HH:MM"` for hourly data, or
`"YYYY"` for annual data. Annual available-data results also include an
integer `Year` column. Selections without matching records return zero
rows. Measurement columns retain their CSV names. The `Datum` column is
removed.

## Details

Daily records are retained when `Sample.Duration` starts with `"24"` or,
when present, `Observation.Count` equals 24. Hourly and annual records
are not filtered by sample duration. In daily available-data mode,
`Event.Type = "Excluded"` rows are removed when multiple retained
records share a `site_id` and time.

Annual records use `Year` rather than observation dates or times. Each
input file must contain non-missing, whole-number `Year` values. Annual
summaries can differ by monitor (`POC`), sample duration, pollutant
standard, metric, method, and event treatment. All annual event variants
and incomplete summaries are retained; no completeness or certification
filter is applied.

The function filters out non-CONUS site-code prefixes, transforms NAD83
coordinates to WGS84, and retains existing WGS84 records. Records with
other datum labels are not retained. `site_id` concatenates zero-padded
state, county, site, and parameter codes, so different parameters at one
monitoring site have different identifiers.

All available-data results retain `POC` and `Units.of.Measure`. Daily
and hourly results retain `Method.Code`; annual results retain
`Method.Name`. Hourly results also retain `Date.Local`, `Method.Type`,
`Qualifier`, and `MDL`. Daily and annual results retain
`Sample.Duration`, `Observation.Count`, `Event.Type`, and
`Pollutant.Standard`.

Annual available-data results additionally retain `Year`,
`Parameter.Code`, `Parameter.Name`, `Metric.Used`,
`Observation.Percent`, `Completeness.Indicator`, `Valid.Day.Count`,
`Required.Day.Count`, and `Certification.Indicator`. `Metric.Used`
identifies the summary metric underlying the annual measurements.
Multiple records per site and time can remain when retained fields
differ. Exact duplicates in the retained columns are removed;
measurements are not averaged.

## Note

In `"date-location"` mode, output size grows with the number of
locations and dates, with an additional factor of 24 for hourly data.
Annual output grows with the number of retained locations and requested
years. AQS data are generally intended for use as dependent variables,
so `process_aqs()` does not have a companion route in
[`calculate_covariates()`](https://niehs.github.io/amadeus/reference/calculate_covariates.md).

## See also

- [`download_aqs()`](https://niehs.github.io/amadeus/reference/download_aqs.md)

- [EPA, n.d., *AQS Parameter
  Codes*](https://aqs.epa.gov/aqsweb/documents/codetables/parameters.csv)

## Author

amadeus contributors

## Examples

``` r
## NOTE: Example is wrapped in `\dontrun{}` as function requires a large
##       amount of data which is not included in the package.
if (FALSE) { # \dontrun{
aqs <- process_aqs(
  path = "./data/aqs_daily_example.csv",
  date = c("2022-12-01", "2023-01-31"),
  mode = "date-location",
  return_format = "terra"
)

# Hourly measurements use Sample.Measurement when data_field is omitted.
hourly <- process_aqs(
  path = "./data/hourly_88101_2020.csv",
  date = c("2020-01-01", "2020-01-31"),
  mode = "available-data",
  resolution_temporal = "hourly",
  return_format = "data.table"
)

# Select PM2.5 summaries from an annual file containing all parameters.
# Any date in 2020 selects the full year's summaries.
annual <- process_aqs(
  path = "./data/annual_conc_by_monitor_2020.csv",
  date = "2020-07-01",
  mode = "available-data",
  resolution_temporal = "annual",
  parameter_code = 88101,
  data_field = c("Arithmetic.Mean", "X98th.Percentile"),
  return_format = "data.table"
)
} # }
```
