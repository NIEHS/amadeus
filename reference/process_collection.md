# Read GEOS-CF and MERRA2 metadata from filenames

Extract a collection name or time code from supported GEOS-CF, MERRA2,
or GlobalFWI filenames without opening the files.

## Usage

``` r
process_collection(
  path,
  source,
  collection = FALSE,
  date = FALSE,
  datetime = FALSE
)
```

## Arguments

- path:

  character. File path to inspect. GEOS-CF paths can also be supplied as
  a vector; supply one path at a time for MERRA2 and GlobalFWI.

- source:

  character(1). `"geos"` or `"merra2"`. Accepted aliases are `"GEOS"`,
  `"geos-cf"`, `"GEOS-CF"`, `"merra"`, `"MERRA"`, and `"MERRA2"`.

- collection:

  logical(1). Return the collection name. Defaults to `FALSE`.

- date:

  logical(1). Return the date code as `"YYYYMMDD"`. Defaults to `FALSE`.

- datetime:

  logical(1). Return the GEOS-CF time code as `"YYYYMMDDHHMM"`. Defaults
  to `FALSE`. For GlobalFWI files this returns only `"YYYYMMDD"`;
  ordinary MERRA2 filenames support `collection` or `date` instead.

## Value

A character vector containing the requested collection or time code.
Time codes are strings, not Date or POSIXct objects.

## Details

Select one of `collection`, `date`, or `datetime`. Selecting more than
one raises an error. Parsing depends on the source's filename
convention; the helper does not check file existence or read file
metadata.

GlobalFWI filenames beginning with `"FWI."` are handled with
`source = "merra2"` and return `"fwi"` as their collection.

## See also

[`process_geos()`](https://niehs.github.io/amadeus/reference/process_geos.md),
[`process_merra2()`](https://niehs.github.io/amadeus/reference/process_merra2.md)

## Author

amadeus contributors

## Examples

``` r
process_collection(
  "GEOS-CF.v01.rpl.aqc_tavg_1hr_g1440x721_v1.20210504_0030z.nc4",
  source = "geos", datetime = TRUE
)
#> [1] "202105040030"
process_collection(
  "MERRA2_400.tavg1_2d_slv_Nx.20210504.nc4",
  source = "merra2", collection = TRUE
)
#> [1] "tavg1_2d_slv_Nx"
```
