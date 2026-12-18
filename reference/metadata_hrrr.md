# Get HRRR variable lookup information

Read a bundled catalogue of HRRR variable short names, descriptions,
vertical levels, and reference raster labels. No downloaded HRRR files
or internet connection are required. Supply a unique short name to
identify a field, or a variable code and optional levels to select
related fields. Omit `variable` and `level` to browse the complete
catalogue.

## Usage

``` r
metadata_hrrr(variable = NULL, level = NULL, accumulation = NULL)
```

## Source

NCEP HRRR product inventories:
<https://www.nco.ncep.noaa.gov/pmb/products/hrrr/>. GDAL GRIB metadata
and unit handling:
<https://gdal.org/en/stable/drivers/raster/grib.html>.

## Arguments

- variable:

  character vector or `NULL`. Unique field short names such as
  `"TMP_2MAGL"`, `"TMP_SFC"`, or `"TMP_850MB"`, or NCEP variable codes
  such as `"TMP"`, `"DPT"`, or `"UGRD"`. A variable code selects every
  catalogued level for that variable, subject to `level`. Matching is
  case-insensitive. The default `NULL` includes all fields. Unknown
  names raise an error. Selections follow the requested order;
  overlapping or repeated selections return each field once, at its
  first occurrence.

- level:

  character vector or `NULL`. Exact catalogue level labels, such as
  `"2 m above ground"`, `"surface"`, `"850 mb"`, or `"1 hybrid level"`.
  Matching is case-insensitive. The default `NULL` retains all levels
  for the selected variables. Unknown levels, or requested variables
  with none of the selected levels, raise an error.

- accumulation:

  numeric(1) or `NULL`. Whole-hour precipitation accumulation duration
  from 1 through 48. Used to construct the APCP layer label
  independently of forecast lead. The default `NULL` retains the
  unprefixed reference label. Other variables are unaffected.

## Value

A data.frame with character columns `short_name` (unique variable-level
identifier), `variable` (original NCEP code), `long_name` (published
description without units), `level` (published vertical level or layer),
`units` (published units), `layer_name` (full reference terra layer
name, including level and GDAL units), and `products`
(semicolon-separated file codes: `prs`, `nat`, `sfc`, `subh`). With
`variable = NULL`, rows follow the catalogue's fixed short-name order.
Within each variable-code selection, fields retain catalogue order.

## Details

The standalone table is installed at `extdata/df_hrrr.csv`. It contains
one row per variable-level combination, combining the NCEP CONUS
pressure, native, surface, and sub-hourly forecast-hour-02 inventories
retrieved on 2026-11-23. It is a reference catalogue, not a full
historical inventory or a guarantee that a field exists for every
product, date, initialization cycle, or forecast hour.

In the CSV, the APCP `layer_name` contains an `{accumulation_prefix}`
placeholder. This function replaces it with an empty string when
`accumulation = NULL`, or a duration such as `"01 hr "` when
`accumulation = 1`. Returned layer names contain no placeholder. The
duration describes the precipitation accumulation interval, not the
forecast lead. Constructing a label does not verify that the interval
exists in a particular file. An unprefixed label does not imply that
precipitation is instantaneous.

`short_name` uniquely identifies a variable-level combination within the
catalogue. It combines the original NCEP code, retained in `variable`,
with a level label separated by one underscore. Examples are
`"TMP_2MAGL"` (2 m above ground), `"TMP_SFC"` (surface), `"TMP_850MB"`
(850 mb), and `"TMP_HYBRID1"` (hybrid level 1). These are amadeus field
identifiers, not native NCEP variable codes. Numeric labels use `P` for
decimal points and `TO` for layer bounds, for example `"TMP_1013P2MB"`.
`MAGL` and `MBGL` distinguish metres above and below ground; `MBAGL`
denotes pressure differences above ground in millibars. The complete
level description remains in `level`.

The identifiers use uppercase letters and digits with exactly one
underscore. Appending `"_YYYYMMDD_HHMM"` therefore gives separate
variable, level, date, and time components for layer and column names.
Short names distinguish levels, but do not identify initialization
cycles, forecast leads, or statistical intervals.

`long_name`, `level`, and `units` describe the published field.
`layer_name` is its full reference terra layer name, including the
level, GDAL variable description, and GDAL units. Names combine
descriptors from 2021-05-04 files read using GDAL 3.0.4 with the
inventory's level values. They were checked against sampled surface,
pressure, native, and sub-hourly fields. Published names and GDAL labels
can differ. GDAL labels can also vary between versions; processors must
check the actual file metadata before selecting layers. Reference labels
retain GDAL's spelling, including any errors, for matching purposes.

Match `layer_name` against complete terra layer names, as shown below.
This distinguishes 2 m temperature from surface and pressure-level
temperature, as well as dew point and potential temperature. Omitting
`level` returns every catalogued level for the selected variable. A
field can still occur at several forecast times or with different
statistical intervals: this lookup does not choose a forecast or provide
stable band numbers. Product membership is recorded separately for each
variable and level, not inferred from the other levels of that variable.

`units` are the published GRIB units, not necessarily the units returned
by GDAL. For example, temperatures are published in kelvin but GDAL
normally exposes them in degrees Celsius. Processing must use the actual
raster units.

## See also

[`download_hrrr()`](https://niehs.github.io/amadeus/reference/download_hrrr.md),
[`process_hrrr()`](https://niehs.github.io/amadeus/reference/process_hrrr.md),
[`calculate_hrrr()`](https://niehs.github.io/amadeus/reference/calculate_hrrr.md),
[`terra::rast()`](https://rspatial.github.io/terra/reference/rast.html)

## Author

Mitchell Manware

## Examples

``` r
metadata_hrrr()
#>                 short_name variable
#> 1        4LFTX_180TO0MBAGL    4LFTX
#> 2              ABSV_1000MB     ABSV
#> 3               ABSV_100MB     ABSV
#> 4            ABSV_1013P2MB     ABSV
#> 5               ABSV_125MB     ABSV
#> 6               ABSV_150MB     ABSV
#> 7               ABSV_175MB     ABSV
#> 8               ABSV_200MB     ABSV
#> 9               ABSV_225MB     ABSV
#> 10              ABSV_250MB     ABSV
#> 11              ABSV_275MB     ABSV
#> 12              ABSV_300MB     ABSV
#> 13              ABSV_325MB     ABSV
#> 14              ABSV_350MB     ABSV
#> 15              ABSV_375MB     ABSV
#> 16              ABSV_400MB     ABSV
#> 17              ABSV_425MB     ABSV
#> 18              ABSV_450MB     ABSV
#> 19              ABSV_475MB     ABSV
#> 20              ABSV_500MB     ABSV
#> 21               ABSV_50MB     ABSV
#> 22              ABSV_525MB     ABSV
#> 23              ABSV_550MB     ABSV
#> 24              ABSV_575MB     ABSV
#> 25              ABSV_600MB     ABSV
#> 26              ABSV_625MB     ABSV
#> 27              ABSV_650MB     ABSV
#> 28              ABSV_675MB     ABSV
#> 29              ABSV_700MB     ABSV
#> 30              ABSV_725MB     ABSV
#> 31              ABSV_750MB     ABSV
#> 32               ABSV_75MB     ABSV
#> 33              ABSV_775MB     ABSV
#> 34              ABSV_800MB     ABSV
#> 35              ABSV_825MB     ABSV
#> 36              ABSV_850MB     ABSV
#> 37              ABSV_875MB     ABSV
#> 38              ABSV_900MB     ABSV
#> 39              ABSV_925MB     ABSV
#> 40              ABSV_950MB     ABSV
#> 41              ABSV_975MB     ABSV
#> 42              AOTK_EATML     AOTK
#> 43                APCP_SFC     APCP
#> 44               ASNOW_SFC    ASNOW
#> 45               BGRUN_SFC    BGRUN
#> 46        CAPE_0TO3000MAGL     CAPE
#> 47        CAPE_180TO0MBAGL     CAPE
#> 48        CAPE_255TO0MBAGL     CAPE
#> 49         CAPE_90TO0MBAGL     CAPE
#> 50                CAPE_SFC     CAPE
#> 51               CFNSF_SFC    CFNSF
#> 52               CFRZR_SFC    CFRZR
#> 53               CICEP_SFC    CICEP
#> 54           CIMIXR_1000MB   CIMIXR
#> 55            CIMIXR_100MB   CIMIXR
#> 56         CIMIXR_1013P2MB   CIMIXR
#> 57            CIMIXR_125MB   CIMIXR
#> 58            CIMIXR_150MB   CIMIXR
#> 59            CIMIXR_175MB   CIMIXR
#> 60            CIMIXR_200MB   CIMIXR
#> 61            CIMIXR_225MB   CIMIXR
#> 62            CIMIXR_250MB   CIMIXR
#> 63            CIMIXR_275MB   CIMIXR
#> 64            CIMIXR_300MB   CIMIXR
#> 65            CIMIXR_325MB   CIMIXR
#> 66            CIMIXR_350MB   CIMIXR
#> 67            CIMIXR_375MB   CIMIXR
#> 68            CIMIXR_400MB   CIMIXR
#> 69            CIMIXR_425MB   CIMIXR
#> 70            CIMIXR_450MB   CIMIXR
#> 71            CIMIXR_475MB   CIMIXR
#> 72            CIMIXR_500MB   CIMIXR
#> 73             CIMIXR_50MB   CIMIXR
#> 74            CIMIXR_525MB   CIMIXR
#> 75            CIMIXR_550MB   CIMIXR
#> 76            CIMIXR_575MB   CIMIXR
#> 77            CIMIXR_600MB   CIMIXR
#> 78            CIMIXR_625MB   CIMIXR
#> 79            CIMIXR_650MB   CIMIXR
#> 80            CIMIXR_675MB   CIMIXR
#> 81            CIMIXR_700MB   CIMIXR
#> 82            CIMIXR_725MB   CIMIXR
#> 83            CIMIXR_750MB   CIMIXR
#> 84             CIMIXR_75MB   CIMIXR
#> 85            CIMIXR_775MB   CIMIXR
#> 86            CIMIXR_800MB   CIMIXR
#> 87            CIMIXR_825MB   CIMIXR
#> 88            CIMIXR_850MB   CIMIXR
#> 89            CIMIXR_875MB   CIMIXR
#> 90            CIMIXR_900MB   CIMIXR
#> 91            CIMIXR_925MB   CIMIXR
#> 92            CIMIXR_950MB   CIMIXR
#> 93            CIMIXR_975MB   CIMIXR
#> 94          CIMIXR_HYBRID1   CIMIXR
#> 95         CIMIXR_HYBRID10   CIMIXR
#> 96         CIMIXR_HYBRID11   CIMIXR
#> 97         CIMIXR_HYBRID12   CIMIXR
#> 98         CIMIXR_HYBRID13   CIMIXR
#> 99         CIMIXR_HYBRID14   CIMIXR
#> 100        CIMIXR_HYBRID15   CIMIXR
#> 101        CIMIXR_HYBRID16   CIMIXR
#> 102        CIMIXR_HYBRID17   CIMIXR
#> 103        CIMIXR_HYBRID18   CIMIXR
#> 104        CIMIXR_HYBRID19   CIMIXR
#> 105         CIMIXR_HYBRID2   CIMIXR
#> 106        CIMIXR_HYBRID20   CIMIXR
#> 107        CIMIXR_HYBRID21   CIMIXR
#> 108        CIMIXR_HYBRID22   CIMIXR
#> 109        CIMIXR_HYBRID23   CIMIXR
#> 110        CIMIXR_HYBRID24   CIMIXR
#> 111        CIMIXR_HYBRID25   CIMIXR
#> 112        CIMIXR_HYBRID26   CIMIXR
#> 113        CIMIXR_HYBRID27   CIMIXR
#> 114        CIMIXR_HYBRID28   CIMIXR
#> 115        CIMIXR_HYBRID29   CIMIXR
#> 116         CIMIXR_HYBRID3   CIMIXR
#> 117        CIMIXR_HYBRID30   CIMIXR
#> 118        CIMIXR_HYBRID31   CIMIXR
#> 119        CIMIXR_HYBRID32   CIMIXR
#> 120        CIMIXR_HYBRID33   CIMIXR
#> 121        CIMIXR_HYBRID34   CIMIXR
#> 122        CIMIXR_HYBRID35   CIMIXR
#> 123        CIMIXR_HYBRID36   CIMIXR
#> 124        CIMIXR_HYBRID37   CIMIXR
#> 125        CIMIXR_HYBRID38   CIMIXR
#> 126        CIMIXR_HYBRID39   CIMIXR
#> 127         CIMIXR_HYBRID4   CIMIXR
#> 128        CIMIXR_HYBRID40   CIMIXR
#> 129        CIMIXR_HYBRID41   CIMIXR
#> 130        CIMIXR_HYBRID42   CIMIXR
#> 131        CIMIXR_HYBRID43   CIMIXR
#> 132        CIMIXR_HYBRID44   CIMIXR
#> 133        CIMIXR_HYBRID45   CIMIXR
#> 134        CIMIXR_HYBRID46   CIMIXR
#> 135        CIMIXR_HYBRID47   CIMIXR
#> 136        CIMIXR_HYBRID48   CIMIXR
#> 137        CIMIXR_HYBRID49   CIMIXR
#> 138         CIMIXR_HYBRID5   CIMIXR
#> 139        CIMIXR_HYBRID50   CIMIXR
#> 140         CIMIXR_HYBRID6   CIMIXR
#> 141         CIMIXR_HYBRID7   CIMIXR
#> 142         CIMIXR_HYBRID8   CIMIXR
#> 143         CIMIXR_HYBRID9   CIMIXR
#> 144        CIN_180TO0MBAGL      CIN
#> 145        CIN_255TO0MBAGL      CIN
#> 146         CIN_90TO0MBAGL      CIN
#> 147                CIN_SFC      CIN
#> 148           CLWMR_1000MB    CLWMR
#> 149            CLWMR_100MB    CLWMR
#> 150         CLWMR_1013P2MB    CLWMR
#> 151            CLWMR_125MB    CLWMR
#> 152            CLWMR_150MB    CLWMR
#> 153            CLWMR_175MB    CLWMR
#> 154            CLWMR_200MB    CLWMR
#> 155            CLWMR_225MB    CLWMR
#> 156            CLWMR_250MB    CLWMR
#> 157            CLWMR_275MB    CLWMR
#> 158            CLWMR_300MB    CLWMR
#> 159            CLWMR_325MB    CLWMR
#> 160            CLWMR_350MB    CLWMR
#> 161            CLWMR_375MB    CLWMR
#> 162            CLWMR_400MB    CLWMR
#> 163            CLWMR_425MB    CLWMR
#> 164            CLWMR_450MB    CLWMR
#> 165            CLWMR_475MB    CLWMR
#> 166            CLWMR_500MB    CLWMR
#> 167             CLWMR_50MB    CLWMR
#> 168            CLWMR_525MB    CLWMR
#> 169            CLWMR_550MB    CLWMR
#> 170            CLWMR_575MB    CLWMR
#> 171            CLWMR_600MB    CLWMR
#> 172            CLWMR_625MB    CLWMR
#> 173            CLWMR_650MB    CLWMR
#> 174            CLWMR_675MB    CLWMR
#> 175            CLWMR_700MB    CLWMR
#> 176            CLWMR_725MB    CLWMR
#> 177            CLWMR_750MB    CLWMR
#> 178             CLWMR_75MB    CLWMR
#> 179            CLWMR_775MB    CLWMR
#> 180            CLWMR_800MB    CLWMR
#> 181            CLWMR_825MB    CLWMR
#> 182            CLWMR_850MB    CLWMR
#> 183            CLWMR_875MB    CLWMR
#> 184            CLWMR_900MB    CLWMR
#> 185            CLWMR_925MB    CLWMR
#> 186            CLWMR_950MB    CLWMR
#> 187            CLWMR_975MB    CLWMR
#> 188          CLWMR_HYBRID1    CLWMR
#> 189         CLWMR_HYBRID10    CLWMR
#> 190         CLWMR_HYBRID11    CLWMR
#> 191         CLWMR_HYBRID12    CLWMR
#> 192         CLWMR_HYBRID13    CLWMR
#> 193         CLWMR_HYBRID14    CLWMR
#> 194         CLWMR_HYBRID15    CLWMR
#> 195         CLWMR_HYBRID16    CLWMR
#> 196         CLWMR_HYBRID17    CLWMR
#> 197         CLWMR_HYBRID18    CLWMR
#> 198         CLWMR_HYBRID19    CLWMR
#> 199          CLWMR_HYBRID2    CLWMR
#> 200         CLWMR_HYBRID20    CLWMR
#> 201         CLWMR_HYBRID21    CLWMR
#> 202         CLWMR_HYBRID22    CLWMR
#> 203         CLWMR_HYBRID23    CLWMR
#> 204         CLWMR_HYBRID24    CLWMR
#> 205         CLWMR_HYBRID25    CLWMR
#> 206         CLWMR_HYBRID26    CLWMR
#> 207         CLWMR_HYBRID27    CLWMR
#> 208         CLWMR_HYBRID28    CLWMR
#> 209         CLWMR_HYBRID29    CLWMR
#> 210          CLWMR_HYBRID3    CLWMR
#> 211         CLWMR_HYBRID30    CLWMR
#> 212         CLWMR_HYBRID31    CLWMR
#> 213         CLWMR_HYBRID32    CLWMR
#> 214         CLWMR_HYBRID33    CLWMR
#> 215         CLWMR_HYBRID34    CLWMR
#> 216         CLWMR_HYBRID35    CLWMR
#> 217         CLWMR_HYBRID36    CLWMR
#> 218         CLWMR_HYBRID37    CLWMR
#> 219         CLWMR_HYBRID38    CLWMR
#> 220         CLWMR_HYBRID39    CLWMR
#> 221          CLWMR_HYBRID4    CLWMR
#> 222         CLWMR_HYBRID40    CLWMR
#> 223         CLWMR_HYBRID41    CLWMR
#> 224         CLWMR_HYBRID42    CLWMR
#> 225         CLWMR_HYBRID43    CLWMR
#> 226         CLWMR_HYBRID44    CLWMR
#> 227         CLWMR_HYBRID45    CLWMR
#> 228         CLWMR_HYBRID46    CLWMR
#> 229         CLWMR_HYBRID47    CLWMR
#> 230         CLWMR_HYBRID48    CLWMR
#> 231         CLWMR_HYBRID49    CLWMR
#> 232          CLWMR_HYBRID5    CLWMR
#> 233         CLWMR_HYBRID50    CLWMR
#> 234          CLWMR_HYBRID6    CLWMR
#> 235          CLWMR_HYBRID7    CLWMR
#> 236          CLWMR_HYBRID8    CLWMR
#> 237          CLWMR_HYBRID9    CLWMR
#> 238              CNWAT_SFC    CNWAT
#> 239            COLMD_EATML    COLMD
#> 240              CPOFP_SFC    CPOFP
#> 241              CRAIN_SFC    CRAIN
#> 242              CSNOW_SFC    CSNOW
#> 243              DLWRF_SFC    DLWRF
#> 244             DPT_1000MB      DPT
#> 245              DPT_100MB      DPT
#> 246           DPT_1013P2MB      DPT
#> 247              DPT_125MB      DPT
#> 248              DPT_150MB      DPT
#> 249              DPT_175MB      DPT
#> 250              DPT_200MB      DPT
#> 251              DPT_225MB      DPT
#> 252              DPT_250MB      DPT
#> 253              DPT_275MB      DPT
#> 254              DPT_2MAGL      DPT
#> 255              DPT_300MB      DPT
#> 256              DPT_325MB      DPT
#> 257              DPT_350MB      DPT
#> 258              DPT_375MB      DPT
#> 259              DPT_400MB      DPT
#> 260              DPT_425MB      DPT
#> 261              DPT_450MB      DPT
#> 262              DPT_475MB      DPT
#> 263              DPT_500MB      DPT
#> 264               DPT_50MB      DPT
#> 265              DPT_525MB      DPT
#> 266              DPT_550MB      DPT
#> 267              DPT_575MB      DPT
#> 268              DPT_600MB      DPT
#> 269              DPT_625MB      DPT
#> 270              DPT_650MB      DPT
#> 271              DPT_675MB      DPT
#> 272              DPT_700MB      DPT
#> 273              DPT_725MB      DPT
#> 274              DPT_750MB      DPT
#> 275               DPT_75MB      DPT
#> 276              DPT_775MB      DPT
#> 277              DPT_800MB      DPT
#> 278              DPT_825MB      DPT
#> 279              DPT_850MB      DPT
#> 280              DPT_875MB      DPT
#> 281              DPT_900MB      DPT
#> 282              DPT_925MB      DPT
#> 283              DPT_950MB      DPT
#> 284              DPT_975MB      DPT
#> 285              DSWRF_SFC    DSWRF
#> 286     DZDT_0P5TO0P8SIGMA     DZDT
#> 287             DZDT_700MB     DZDT
#> 288         FRACCC_HYBRID1   FRACCC
#> 289        FRACCC_HYBRID10   FRACCC
#> 290        FRACCC_HYBRID11   FRACCC
#> 291        FRACCC_HYBRID12   FRACCC
#> 292        FRACCC_HYBRID13   FRACCC
#> 293        FRACCC_HYBRID14   FRACCC
#> 294        FRACCC_HYBRID15   FRACCC
#> 295        FRACCC_HYBRID16   FRACCC
#> 296        FRACCC_HYBRID17   FRACCC
#> 297        FRACCC_HYBRID18   FRACCC
#> 298        FRACCC_HYBRID19   FRACCC
#> 299         FRACCC_HYBRID2   FRACCC
#> 300        FRACCC_HYBRID20   FRACCC
#> 301        FRACCC_HYBRID21   FRACCC
#> 302        FRACCC_HYBRID22   FRACCC
#> 303        FRACCC_HYBRID23   FRACCC
#> 304        FRACCC_HYBRID24   FRACCC
#> 305        FRACCC_HYBRID25   FRACCC
#> 306        FRACCC_HYBRID26   FRACCC
#> 307        FRACCC_HYBRID27   FRACCC
#> 308        FRACCC_HYBRID28   FRACCC
#> 309        FRACCC_HYBRID29   FRACCC
#> 310         FRACCC_HYBRID3   FRACCC
#> 311        FRACCC_HYBRID30   FRACCC
#> 312        FRACCC_HYBRID31   FRACCC
#> 313        FRACCC_HYBRID32   FRACCC
#> 314        FRACCC_HYBRID33   FRACCC
#> 315        FRACCC_HYBRID34   FRACCC
#> 316        FRACCC_HYBRID35   FRACCC
#> 317        FRACCC_HYBRID36   FRACCC
#> 318        FRACCC_HYBRID37   FRACCC
#> 319        FRACCC_HYBRID38   FRACCC
#> 320        FRACCC_HYBRID39   FRACCC
#> 321         FRACCC_HYBRID4   FRACCC
#> 322        FRACCC_HYBRID40   FRACCC
#> 323        FRACCC_HYBRID41   FRACCC
#> 324        FRACCC_HYBRID42   FRACCC
#> 325        FRACCC_HYBRID43   FRACCC
#> 326        FRACCC_HYBRID44   FRACCC
#> 327        FRACCC_HYBRID45   FRACCC
#> 328        FRACCC_HYBRID46   FRACCC
#> 329        FRACCC_HYBRID47   FRACCC
#> 330        FRACCC_HYBRID48   FRACCC
#> 331        FRACCC_HYBRID49   FRACCC
#> 332         FRACCC_HYBRID5   FRACCC
#> 333        FRACCC_HYBRID50   FRACCC
#> 334         FRACCC_HYBRID6   FRACCC
#> 335         FRACCC_HYBRID7   FRACCC
#> 336         FRACCC_HYBRID8   FRACCC
#> 337         FRACCC_HYBRID9   FRACCC
#> 338              FRICV_SFC    FRICV
#> 339              FROZR_SFC    FROZR
#> 340               FRZR_SFC     FRZR
#> 341              GFLUX_SFC    GFLUX
#> 342            GRLE_1000MB     GRLE
#> 343             GRLE_100MB     GRLE
#> 344          GRLE_1013P2MB     GRLE
#> 345             GRLE_125MB     GRLE
#> 346             GRLE_150MB     GRLE
#> 347             GRLE_175MB     GRLE
#> 348             GRLE_200MB     GRLE
#> 349             GRLE_225MB     GRLE
#> 350             GRLE_250MB     GRLE
#> 351             GRLE_275MB     GRLE
#> 352             GRLE_300MB     GRLE
#> 353             GRLE_325MB     GRLE
#> 354             GRLE_350MB     GRLE
#> 355             GRLE_375MB     GRLE
#> 356             GRLE_400MB     GRLE
#> 357             GRLE_425MB     GRLE
#> 358             GRLE_450MB     GRLE
#> 359             GRLE_475MB     GRLE
#> 360             GRLE_500MB     GRLE
#> 361              GRLE_50MB     GRLE
#> 362             GRLE_525MB     GRLE
#> 363             GRLE_550MB     GRLE
#> 364             GRLE_575MB     GRLE
#> 365             GRLE_600MB     GRLE
#> 366             GRLE_625MB     GRLE
#> 367             GRLE_650MB     GRLE
#> 368             GRLE_675MB     GRLE
#> 369             GRLE_700MB     GRLE
#> 370             GRLE_725MB     GRLE
#> 371             GRLE_750MB     GRLE
#> 372              GRLE_75MB     GRLE
#> 373             GRLE_775MB     GRLE
#> 374             GRLE_800MB     GRLE
#> 375             GRLE_825MB     GRLE
#> 376             GRLE_850MB     GRLE
#> 377             GRLE_875MB     GRLE
#> 378             GRLE_900MB     GRLE
#> 379             GRLE_925MB     GRLE
#> 380             GRLE_950MB     GRLE
#> 381             GRLE_975MB     GRLE
#> 382           GRLE_HYBRID1     GRLE
#> 383          GRLE_HYBRID10     GRLE
#> 384          GRLE_HYBRID11     GRLE
#> 385          GRLE_HYBRID12     GRLE
#> 386          GRLE_HYBRID13     GRLE
#> 387          GRLE_HYBRID14     GRLE
#> 388          GRLE_HYBRID15     GRLE
#> 389          GRLE_HYBRID16     GRLE
#> 390          GRLE_HYBRID17     GRLE
#> 391          GRLE_HYBRID18     GRLE
#> 392          GRLE_HYBRID19     GRLE
#> 393           GRLE_HYBRID2     GRLE
#> 394          GRLE_HYBRID20     GRLE
#> 395          GRLE_HYBRID21     GRLE
#> 396          GRLE_HYBRID22     GRLE
#> 397          GRLE_HYBRID23     GRLE
#> 398          GRLE_HYBRID24     GRLE
#> 399          GRLE_HYBRID25     GRLE
#> 400          GRLE_HYBRID26     GRLE
#> 401          GRLE_HYBRID27     GRLE
#> 402          GRLE_HYBRID28     GRLE
#> 403          GRLE_HYBRID29     GRLE
#> 404           GRLE_HYBRID3     GRLE
#> 405          GRLE_HYBRID30     GRLE
#> 406          GRLE_HYBRID31     GRLE
#> 407          GRLE_HYBRID32     GRLE
#> 408          GRLE_HYBRID33     GRLE
#> 409          GRLE_HYBRID34     GRLE
#> 410          GRLE_HYBRID35     GRLE
#> 411          GRLE_HYBRID36     GRLE
#> 412          GRLE_HYBRID37     GRLE
#> 413          GRLE_HYBRID38     GRLE
#> 414          GRLE_HYBRID39     GRLE
#> 415           GRLE_HYBRID4     GRLE
#> 416          GRLE_HYBRID40     GRLE
#> 417          GRLE_HYBRID41     GRLE
#> 418          GRLE_HYBRID42     GRLE
#> 419          GRLE_HYBRID43     GRLE
#> 420          GRLE_HYBRID44     GRLE
#> 421          GRLE_HYBRID45     GRLE
#> 422          GRLE_HYBRID46     GRLE
#> 423          GRLE_HYBRID47     GRLE
#> 424          GRLE_HYBRID48     GRLE
#> 425          GRLE_HYBRID49     GRLE
#> 426           GRLE_HYBRID5     GRLE
#> 427          GRLE_HYBRID50     GRLE
#> 428           GRLE_HYBRID6     GRLE
#> 429           GRLE_HYBRID7     GRLE
#> 430           GRLE_HYBRID8     GRLE
#> 431           GRLE_HYBRID9     GRLE
#> 432               GUST_SFC     GUST
#> 433          HAIL_0P1SIGMA     HAIL
#> 434              HAIL_EATM     HAIL
#> 435               HAIL_SFC     HAIL
#> 436               HCDC_HCY     HCDC
#> 437              HGT_0CISO      HGT
#> 438             HGT_1000MB      HGT
#> 439              HGT_100MB      HGT
#> 440           HGT_1013P2MB      HGT
#> 441              HGT_125MB      HGT
#> 442              HGT_150MB      HGT
#> 443              HGT_175MB      HGT
#> 444              HGT_200MB      HGT
#> 445              HGT_225MB      HGT
#> 446              HGT_250MB      HGT
#> 447            HGT_253KISO      HGT
#> 448            HGT_263KISO      HGT
#> 449              HGT_275MB      HGT
#> 450              HGT_300MB      HGT
#> 451              HGT_325MB      HGT
#> 452              HGT_350MB      HGT
#> 453              HGT_375MB      HGT
#> 454              HGT_400MB      HGT
#> 455              HGT_425MB      HGT
#> 456              HGT_450MB      HGT
#> 457              HGT_475MB      HGT
#> 458              HGT_500MB      HGT
#> 459               HGT_50MB      HGT
#> 460              HGT_525MB      HGT
#> 461              HGT_550MB      HGT
#> 462              HGT_575MB      HGT
#> 463              HGT_600MB      HGT
#> 464              HGT_625MB      HGT
#> 465              HGT_650MB      HGT
#> 466              HGT_675MB      HGT
#> 467              HGT_700MB      HGT
#> 468              HGT_725MB      HGT
#> 469              HGT_750MB      HGT
#> 470               HGT_75MB      HGT
#> 471              HGT_775MB      HGT
#> 472              HGT_800MB      HGT
#> 473              HGT_825MB      HGT
#> 474              HGT_850MB      HGT
#> 475              HGT_875MB      HGT
#> 476              HGT_900MB      HGT
#> 477              HGT_925MB      HGT
#> 478              HGT_950MB      HGT
#> 479              HGT_975MB      HGT
#> 480               HGT_ADCL      HGT
#> 481                HGT_CBL      HGT
#> 482               HGT_CEIL      HGT
#> 483                HGT_CTL      HGT
#> 484               HGT_EHLT      HGT
#> 485               HGT_HTFL      HGT
#> 486            HGT_HYBRID1      HGT
#> 487           HGT_HYBRID10      HGT
#> 488           HGT_HYBRID11      HGT
#> 489           HGT_HYBRID12      HGT
#> 490           HGT_HYBRID13      HGT
#> 491           HGT_HYBRID14      HGT
#> 492           HGT_HYBRID15      HGT
#> 493           HGT_HYBRID16      HGT
#> 494           HGT_HYBRID17      HGT
#> 495           HGT_HYBRID18      HGT
#> 496           HGT_HYBRID19      HGT
#> 497            HGT_HYBRID2      HGT
#> 498           HGT_HYBRID20      HGT
#> 499           HGT_HYBRID21      HGT
#> 500           HGT_HYBRID22      HGT
#> 501           HGT_HYBRID23      HGT
#> 502           HGT_HYBRID24      HGT
#> 503           HGT_HYBRID25      HGT
#> 504           HGT_HYBRID26      HGT
#> 505           HGT_HYBRID27      HGT
#> 506           HGT_HYBRID28      HGT
#> 507           HGT_HYBRID29      HGT
#> 508            HGT_HYBRID3      HGT
#> 509           HGT_HYBRID30      HGT
#> 510           HGT_HYBRID31      HGT
#> 511           HGT_HYBRID32      HGT
#> 512           HGT_HYBRID33      HGT
#> 513           HGT_HYBRID34      HGT
#> 514           HGT_HYBRID35      HGT
#> 515           HGT_HYBRID36      HGT
#> 516           HGT_HYBRID37      HGT
#> 517           HGT_HYBRID38      HGT
#> 518           HGT_HYBRID39      HGT
#> 519            HGT_HYBRID4      HGT
#> 520           HGT_HYBRID40      HGT
#> 521           HGT_HYBRID41      HGT
#> 522           HGT_HYBRID42      HGT
#> 523           HGT_HYBRID43      HGT
#> 524           HGT_HYBRID44      HGT
#> 525           HGT_HYBRID45      HGT
#> 526           HGT_HYBRID46      HGT
#> 527           HGT_HYBRID47      HGT
#> 528           HGT_HYBRID48      HGT
#> 529           HGT_HYBRID49      HGT
#> 530            HGT_HYBRID5      HGT
#> 531           HGT_HYBRID50      HGT
#> 532            HGT_HYBRID6      HGT
#> 533            HGT_HYBRID7      HGT
#> 534            HGT_HYBRID8      HGT
#> 535            HGT_HYBRID9      HGT
#> 536            HGT_NOLEVEL      HGT
#> 537                HGT_SFC      HGT
#> 538       HLCY_1000TO0MAGL     HLCY
#> 539       HLCY_3000TO0MAGL     HLCY
#> 540               HPBL_SFC     HPBL
#> 541               ICEC_SFC     ICEC
#> 542                LAI_SFC      LAI
#> 543               LAND_SFC     LAND
#> 544     LAYTH_261TO256KISO    LAYTH
#> 545               LCDC_LCY     LCDC
#> 546       LFTX_500TO1000MB     LFTX
#> 547              LHTFL_SFC    LHTFL
#> 548              LTNG_EATM     LTNG
#> 549           LTPINX_1MAGL   LTPINX
#> 550           LTPINX_2MAGL   LTPINX
#> 551          MASSDEN_8MAGL  MASSDEN
#> 552        MASSDEN_HYBRID1  MASSDEN
#> 553       MASSDEN_HYBRID10  MASSDEN
#> 554       MASSDEN_HYBRID11  MASSDEN
#> 555       MASSDEN_HYBRID12  MASSDEN
#> 556       MASSDEN_HYBRID13  MASSDEN
#> 557       MASSDEN_HYBRID14  MASSDEN
#> 558       MASSDEN_HYBRID15  MASSDEN
#> 559       MASSDEN_HYBRID16  MASSDEN
#> 560       MASSDEN_HYBRID17  MASSDEN
#> 561       MASSDEN_HYBRID18  MASSDEN
#> 562       MASSDEN_HYBRID19  MASSDEN
#> 563        MASSDEN_HYBRID2  MASSDEN
#> 564       MASSDEN_HYBRID20  MASSDEN
#> 565       MASSDEN_HYBRID21  MASSDEN
#> 566       MASSDEN_HYBRID22  MASSDEN
#> 567       MASSDEN_HYBRID23  MASSDEN
#> 568       MASSDEN_HYBRID24  MASSDEN
#> 569       MASSDEN_HYBRID25  MASSDEN
#> 570       MASSDEN_HYBRID26  MASSDEN
#> 571       MASSDEN_HYBRID27  MASSDEN
#> 572       MASSDEN_HYBRID28  MASSDEN
#> 573       MASSDEN_HYBRID29  MASSDEN
#> 574        MASSDEN_HYBRID3  MASSDEN
#> 575       MASSDEN_HYBRID30  MASSDEN
#> 576       MASSDEN_HYBRID31  MASSDEN
#> 577       MASSDEN_HYBRID32  MASSDEN
#> 578       MASSDEN_HYBRID33  MASSDEN
#> 579       MASSDEN_HYBRID34  MASSDEN
#> 580       MASSDEN_HYBRID35  MASSDEN
#> 581       MASSDEN_HYBRID36  MASSDEN
#> 582       MASSDEN_HYBRID37  MASSDEN
#> 583       MASSDEN_HYBRID38  MASSDEN
#> 584       MASSDEN_HYBRID39  MASSDEN
#> 585        MASSDEN_HYBRID4  MASSDEN
#> 586       MASSDEN_HYBRID40  MASSDEN
#> 587       MASSDEN_HYBRID41  MASSDEN
#> 588       MASSDEN_HYBRID42  MASSDEN
#> 589       MASSDEN_HYBRID43  MASSDEN
#> 590       MASSDEN_HYBRID44  MASSDEN
#> 591       MASSDEN_HYBRID45  MASSDEN
#> 592       MASSDEN_HYBRID46  MASSDEN
#> 593       MASSDEN_HYBRID47  MASSDEN
#> 594       MASSDEN_HYBRID48  MASSDEN
#> 595       MASSDEN_HYBRID49  MASSDEN
#> 596        MASSDEN_HYBRID5  MASSDEN
#> 597       MASSDEN_HYBRID50  MASSDEN
#> 598        MASSDEN_HYBRID6  MASSDEN
#> 599        MASSDEN_HYBRID7  MASSDEN
#> 600        MASSDEN_HYBRID8  MASSDEN
#> 601        MASSDEN_HYBRID9  MASSDEN
#> 602  MAXDVV_100TO1000MBAGL   MAXDVV
#> 603        MAXREF_1000MAGL   MAXREF
#> 604  MAXUVV_100TO1000MBAGL   MAXUVV
#> 605           MAXUW_10MAGL    MAXUW
#> 606           MAXVW_10MAGL    MAXVW
#> 607               MCDC_MCY     MCDC
#> 608     MNUPHL_2000TO0MAGL   MNUPHL
#> 609     MNUPHL_3000TO0MAGL   MNUPHL
#> 610  MNUPHL_5000TO2000MAGL   MNUPHL
#> 611              MSLMA_MSL    MSLMA
#> 612            MSTAV_0MBGL    MSTAV
#> 613     MXUPHL_2000TO0MAGL   MXUPHL
#> 614     MXUPHL_3000TO0MAGL   MXUPHL
#> 615  MXUPHL_5000TO2000MAGL   MXUPHL
#> 616         NCCICE_HYBRID1   NCCICE
#> 617        NCCICE_HYBRID10   NCCICE
#> 618        NCCICE_HYBRID11   NCCICE
#> 619        NCCICE_HYBRID12   NCCICE
#> 620        NCCICE_HYBRID13   NCCICE
#> 621        NCCICE_HYBRID14   NCCICE
#> 622        NCCICE_HYBRID15   NCCICE
#> 623        NCCICE_HYBRID16   NCCICE
#> 624        NCCICE_HYBRID17   NCCICE
#> 625        NCCICE_HYBRID18   NCCICE
#> 626        NCCICE_HYBRID19   NCCICE
#> 627         NCCICE_HYBRID2   NCCICE
#> 628        NCCICE_HYBRID20   NCCICE
#> 629        NCCICE_HYBRID21   NCCICE
#> 630        NCCICE_HYBRID22   NCCICE
#> 631        NCCICE_HYBRID23   NCCICE
#> 632        NCCICE_HYBRID24   NCCICE
#> 633        NCCICE_HYBRID25   NCCICE
#> 634        NCCICE_HYBRID26   NCCICE
#> 635        NCCICE_HYBRID27   NCCICE
#> 636        NCCICE_HYBRID28   NCCICE
#> 637        NCCICE_HYBRID29   NCCICE
#> 638         NCCICE_HYBRID3   NCCICE
#> 639        NCCICE_HYBRID30   NCCICE
#> 640        NCCICE_HYBRID31   NCCICE
#> 641        NCCICE_HYBRID32   NCCICE
#> 642        NCCICE_HYBRID33   NCCICE
#> 643        NCCICE_HYBRID34   NCCICE
#> 644        NCCICE_HYBRID35   NCCICE
#> 645        NCCICE_HYBRID36   NCCICE
#> 646        NCCICE_HYBRID37   NCCICE
#> 647        NCCICE_HYBRID38   NCCICE
#> 648        NCCICE_HYBRID39   NCCICE
#> 649         NCCICE_HYBRID4   NCCICE
#> 650        NCCICE_HYBRID40   NCCICE
#> 651        NCCICE_HYBRID41   NCCICE
#> 652        NCCICE_HYBRID42   NCCICE
#> 653        NCCICE_HYBRID43   NCCICE
#> 654        NCCICE_HYBRID44   NCCICE
#> 655        NCCICE_HYBRID45   NCCICE
#> 656        NCCICE_HYBRID46   NCCICE
#> 657        NCCICE_HYBRID47   NCCICE
#> 658        NCCICE_HYBRID48   NCCICE
#> 659        NCCICE_HYBRID49   NCCICE
#> 660         NCCICE_HYBRID5   NCCICE
#> 661        NCCICE_HYBRID50   NCCICE
#> 662         NCCICE_HYBRID6   NCCICE
#> 663         NCCICE_HYBRID7   NCCICE
#> 664         NCCICE_HYBRID8   NCCICE
#> 665         NCCICE_HYBRID9   NCCICE
#> 666         NCONCD_HYBRID1   NCONCD
#> 667        NCONCD_HYBRID10   NCONCD
#> 668        NCONCD_HYBRID11   NCONCD
#> 669        NCONCD_HYBRID12   NCONCD
#> 670        NCONCD_HYBRID13   NCONCD
#> 671        NCONCD_HYBRID14   NCONCD
#> 672        NCONCD_HYBRID15   NCONCD
#> 673        NCONCD_HYBRID16   NCONCD
#> 674        NCONCD_HYBRID17   NCONCD
#> 675        NCONCD_HYBRID18   NCONCD
#> 676        NCONCD_HYBRID19   NCONCD
#> 677         NCONCD_HYBRID2   NCONCD
#> 678        NCONCD_HYBRID20   NCONCD
#> 679        NCONCD_HYBRID21   NCONCD
#> 680        NCONCD_HYBRID22   NCONCD
#> 681        NCONCD_HYBRID23   NCONCD
#> 682        NCONCD_HYBRID24   NCONCD
#> 683        NCONCD_HYBRID25   NCONCD
#> 684        NCONCD_HYBRID26   NCONCD
#> 685        NCONCD_HYBRID27   NCONCD
#> 686        NCONCD_HYBRID28   NCONCD
#> 687        NCONCD_HYBRID29   NCONCD
#> 688         NCONCD_HYBRID3   NCONCD
#> 689        NCONCD_HYBRID30   NCONCD
#> 690        NCONCD_HYBRID31   NCONCD
#> 691        NCONCD_HYBRID32   NCONCD
#> 692        NCONCD_HYBRID33   NCONCD
#> 693        NCONCD_HYBRID34   NCONCD
#> 694        NCONCD_HYBRID35   NCONCD
#> 695        NCONCD_HYBRID36   NCONCD
#> 696        NCONCD_HYBRID37   NCONCD
#> 697        NCONCD_HYBRID38   NCONCD
#> 698        NCONCD_HYBRID39   NCONCD
#> 699         NCONCD_HYBRID4   NCONCD
#> 700        NCONCD_HYBRID40   NCONCD
#> 701        NCONCD_HYBRID41   NCONCD
#> 702        NCONCD_HYBRID42   NCONCD
#> 703        NCONCD_HYBRID43   NCONCD
#> 704        NCONCD_HYBRID44   NCONCD
#> 705        NCONCD_HYBRID45   NCONCD
#> 706        NCONCD_HYBRID46   NCONCD
#> 707        NCONCD_HYBRID47   NCONCD
#> 708        NCONCD_HYBRID48   NCONCD
#> 709        NCONCD_HYBRID49   NCONCD
#> 710         NCONCD_HYBRID5   NCONCD
#> 711        NCONCD_HYBRID50   NCONCD
#> 712         NCONCD_HYBRID6   NCONCD
#> 713         NCONCD_HYBRID7   NCONCD
#> 714         NCONCD_HYBRID8   NCONCD
#> 715         NCONCD_HYBRID9   NCONCD
#> 716       PLPL_255TO0MBAGL     PLPL
#> 717           PMTC_HYBRID1     PMTC
#> 718          PMTC_HYBRID10     PMTC
#> 719          PMTC_HYBRID11     PMTC
#> 720          PMTC_HYBRID12     PMTC
#> 721          PMTC_HYBRID13     PMTC
#> 722          PMTC_HYBRID14     PMTC
#> 723          PMTC_HYBRID15     PMTC
#> 724          PMTC_HYBRID16     PMTC
#> 725          PMTC_HYBRID17     PMTC
#> 726          PMTC_HYBRID18     PMTC
#> 727          PMTC_HYBRID19     PMTC
#> 728           PMTC_HYBRID2     PMTC
#> 729          PMTC_HYBRID20     PMTC
#> 730          PMTC_HYBRID21     PMTC
#> 731          PMTC_HYBRID22     PMTC
#> 732          PMTC_HYBRID23     PMTC
#> 733          PMTC_HYBRID24     PMTC
#> 734          PMTC_HYBRID25     PMTC
#> 735          PMTC_HYBRID26     PMTC
#> 736          PMTC_HYBRID27     PMTC
#> 737          PMTC_HYBRID28     PMTC
#> 738          PMTC_HYBRID29     PMTC
#> 739           PMTC_HYBRID3     PMTC
#> 740          PMTC_HYBRID30     PMTC
#> 741          PMTC_HYBRID31     PMTC
#> 742          PMTC_HYBRID32     PMTC
#> 743          PMTC_HYBRID33     PMTC
#> 744          PMTC_HYBRID34     PMTC
#> 745          PMTC_HYBRID35     PMTC
#> 746          PMTC_HYBRID36     PMTC
#> 747          PMTC_HYBRID37     PMTC
#> 748          PMTC_HYBRID38     PMTC
#> 749          PMTC_HYBRID39     PMTC
#> 750           PMTC_HYBRID4     PMTC
#> 751          PMTC_HYBRID40     PMTC
#> 752          PMTC_HYBRID41     PMTC
#> 753          PMTC_HYBRID42     PMTC
#> 754          PMTC_HYBRID43     PMTC
#> 755          PMTC_HYBRID44     PMTC
#> 756          PMTC_HYBRID45     PMTC
#> 757          PMTC_HYBRID46     PMTC
#> 758          PMTC_HYBRID47     PMTC
#> 759          PMTC_HYBRID48     PMTC
#> 760          PMTC_HYBRID49     PMTC
#> 761           PMTC_HYBRID5     PMTC
#> 762          PMTC_HYBRID50     PMTC
#> 763           PMTC_HYBRID6     PMTC
#> 764           PMTC_HYBRID7     PMTC
#> 765           PMTC_HYBRID8     PMTC
#> 766           PMTC_HYBRID9     PMTC
#> 767           PMTF_HYBRID1     PMTF
#> 768          PMTF_HYBRID10     PMTF
#> 769          PMTF_HYBRID11     PMTF
#> 770          PMTF_HYBRID12     PMTF
#> 771          PMTF_HYBRID13     PMTF
#> 772          PMTF_HYBRID14     PMTF
#> 773          PMTF_HYBRID15     PMTF
#> 774          PMTF_HYBRID16     PMTF
#> 775          PMTF_HYBRID17     PMTF
#> 776          PMTF_HYBRID18     PMTF
#> 777          PMTF_HYBRID19     PMTF
#> 778           PMTF_HYBRID2     PMTF
#> 779          PMTF_HYBRID20     PMTF
#> 780          PMTF_HYBRID21     PMTF
#> 781          PMTF_HYBRID22     PMTF
#> 782          PMTF_HYBRID23     PMTF
#> 783          PMTF_HYBRID24     PMTF
#> 784          PMTF_HYBRID25     PMTF
#> 785          PMTF_HYBRID26     PMTF
#> 786          PMTF_HYBRID27     PMTF
#> 787          PMTF_HYBRID28     PMTF
#> 788          PMTF_HYBRID29     PMTF
#> 789           PMTF_HYBRID3     PMTF
#> 790          PMTF_HYBRID30     PMTF
#> 791          PMTF_HYBRID31     PMTF
#> 792          PMTF_HYBRID32     PMTF
#> 793          PMTF_HYBRID33     PMTF
#> 794          PMTF_HYBRID34     PMTF
#> 795          PMTF_HYBRID35     PMTF
#> 796          PMTF_HYBRID36     PMTF
#> 797          PMTF_HYBRID37     PMTF
#> 798          PMTF_HYBRID38     PMTF
#> 799          PMTF_HYBRID39     PMTF
#> 800           PMTF_HYBRID4     PMTF
#> 801          PMTF_HYBRID40     PMTF
#> 802          PMTF_HYBRID41     PMTF
#> 803          PMTF_HYBRID42     PMTF
#> 804          PMTF_HYBRID43     PMTF
#> 805          PMTF_HYBRID44     PMTF
#> 806          PMTF_HYBRID45     PMTF
#> 807          PMTF_HYBRID46     PMTF
#> 808          PMTF_HYBRID47     PMTF
#> 809          PMTF_HYBRID48     PMTF
#> 810          PMTF_HYBRID49     PMTF
#> 811           PMTF_HYBRID5     PMTF
#> 812          PMTF_HYBRID50     PMTF
#> 813           PMTF_HYBRID6     PMTF
#> 814           PMTF_HYBRID7     PMTF
#> 815           PMTF_HYBRID8     PMTF
#> 816           PMTF_HYBRID9     PMTF
#> 817              POT_2MAGL      POT
#> 818              PRATE_SFC    PRATE
#> 819             PRES_0CISO     PRES
#> 820               PRES_CBL     PRES
#> 821               PRES_CTL     PRES
#> 822              PRES_HTFL     PRES
#> 823           PRES_HYBRID1     PRES
#> 824          PRES_HYBRID10     PRES
#> 825          PRES_HYBRID11     PRES
#> 826          PRES_HYBRID12     PRES
#> 827          PRES_HYBRID13     PRES
#> 828          PRES_HYBRID14     PRES
#> 829          PRES_HYBRID15     PRES
#> 830          PRES_HYBRID16     PRES
#> 831          PRES_HYBRID17     PRES
#> 832          PRES_HYBRID18     PRES
#> 833          PRES_HYBRID19     PRES
#> 834           PRES_HYBRID2     PRES
#> 835          PRES_HYBRID20     PRES
#> 836          PRES_HYBRID21     PRES
#> 837          PRES_HYBRID22     PRES
#> 838          PRES_HYBRID23     PRES
#> 839          PRES_HYBRID24     PRES
#> 840          PRES_HYBRID25     PRES
#> 841          PRES_HYBRID26     PRES
#> 842          PRES_HYBRID27     PRES
#> 843          PRES_HYBRID28     PRES
#> 844          PRES_HYBRID29     PRES
#> 845           PRES_HYBRID3     PRES
#> 846          PRES_HYBRID30     PRES
#> 847          PRES_HYBRID31     PRES
#> 848          PRES_HYBRID32     PRES
#> 849          PRES_HYBRID33     PRES
#> 850          PRES_HYBRID34     PRES
#> 851          PRES_HYBRID35     PRES
#> 852          PRES_HYBRID36     PRES
#> 853          PRES_HYBRID37     PRES
#> 854          PRES_HYBRID38     PRES
#> 855          PRES_HYBRID39     PRES
#> 856           PRES_HYBRID4     PRES
#> 857          PRES_HYBRID40     PRES
#> 858          PRES_HYBRID41     PRES
#> 859          PRES_HYBRID42     PRES
#> 860          PRES_HYBRID43     PRES
#> 861          PRES_HYBRID44     PRES
#> 862          PRES_HYBRID45     PRES
#> 863          PRES_HYBRID46     PRES
#> 864          PRES_HYBRID47     PRES
#> 865          PRES_HYBRID48     PRES
#> 866          PRES_HYBRID49     PRES
#> 867           PRES_HYBRID5     PRES
#> 868          PRES_HYBRID50     PRES
#> 869           PRES_HYBRID6     PRES
#> 870           PRES_HYBRID7     PRES
#> 871           PRES_HYBRID8     PRES
#> 872           PRES_HYBRID9     PRES
#> 873               PRES_SFC     PRES
#> 874             PWAT_EATML     PWAT
#> 875              REFC_EATM     REFC
#> 876          REFD_1000MAGL     REFD
#> 877           REFD_263KISO     REFD
#> 878          REFD_4000MAGL     REFD
#> 879       RELV_1000TO0MAGL     RELV
#> 880       RELV_2000TO0MAGL     RELV
#> 881              RETOP_CTL    RETOP
#> 882              RHPW_EATM     RHPW
#> 883               RH_0CISO       RH
#> 884              RH_1000MB       RH
#> 885               RH_100MB       RH
#> 886            RH_1013P2MB       RH
#> 887               RH_125MB       RH
#> 888               RH_150MB       RH
#> 889               RH_175MB       RH
#> 890               RH_200MB       RH
#> 891               RH_225MB       RH
#> 892               RH_250MB       RH
#> 893               RH_275MB       RH
#> 894               RH_2MAGL       RH
#> 895               RH_300MB       RH
#> 896               RH_325MB       RH
#> 897               RH_350MB       RH
#> 898               RH_375MB       RH
#> 899               RH_400MB       RH
#> 900               RH_425MB       RH
#> 901               RH_450MB       RH
#> 902               RH_475MB       RH
#> 903               RH_500MB       RH
#> 904                RH_50MB       RH
#> 905               RH_525MB       RH
#> 906               RH_550MB       RH
#> 907               RH_575MB       RH
#> 908               RH_600MB       RH
#> 909               RH_625MB       RH
#> 910               RH_650MB       RH
#> 911               RH_675MB       RH
#> 912               RH_700MB       RH
#> 913               RH_725MB       RH
#> 914               RH_750MB       RH
#> 915                RH_75MB       RH
#> 916               RH_775MB       RH
#> 917               RH_800MB       RH
#> 918               RH_825MB       RH
#> 919               RH_850MB       RH
#> 920               RH_875MB       RH
#> 921               RH_900MB       RH
#> 922               RH_925MB       RH
#> 923               RH_950MB       RH
#> 924               RH_975MB       RH
#> 925                RH_HTFL       RH
#> 926            RWMR_1000MB     RWMR
#> 927             RWMR_100MB     RWMR
#> 928          RWMR_1013P2MB     RWMR
#> 929             RWMR_125MB     RWMR
#> 930             RWMR_150MB     RWMR
#> 931             RWMR_175MB     RWMR
#> 932             RWMR_200MB     RWMR
#> 933             RWMR_225MB     RWMR
#> 934             RWMR_250MB     RWMR
#> 935             RWMR_275MB     RWMR
#> 936             RWMR_300MB     RWMR
#> 937             RWMR_325MB     RWMR
#> 938             RWMR_350MB     RWMR
#> 939             RWMR_375MB     RWMR
#> 940             RWMR_400MB     RWMR
#> 941             RWMR_425MB     RWMR
#> 942             RWMR_450MB     RWMR
#> 943             RWMR_475MB     RWMR
#> 944             RWMR_500MB     RWMR
#> 945              RWMR_50MB     RWMR
#> 946             RWMR_525MB     RWMR
#> 947             RWMR_550MB     RWMR
#> 948             RWMR_575MB     RWMR
#> 949             RWMR_600MB     RWMR
#> 950             RWMR_625MB     RWMR
#> 951             RWMR_650MB     RWMR
#> 952             RWMR_675MB     RWMR
#> 953             RWMR_700MB     RWMR
#> 954             RWMR_725MB     RWMR
#> 955             RWMR_750MB     RWMR
#> 956              RWMR_75MB     RWMR
#> 957             RWMR_775MB     RWMR
#> 958             RWMR_800MB     RWMR
#> 959             RWMR_825MB     RWMR
#> 960             RWMR_850MB     RWMR
#> 961             RWMR_875MB     RWMR
#> 962             RWMR_900MB     RWMR
#> 963             RWMR_925MB     RWMR
#> 964             RWMR_950MB     RWMR
#> 965             RWMR_975MB     RWMR
#> 966           RWMR_HYBRID1     RWMR
#> 967          RWMR_HYBRID10     RWMR
#> 968          RWMR_HYBRID11     RWMR
#> 969          RWMR_HYBRID12     RWMR
#> 970          RWMR_HYBRID13     RWMR
#> 971          RWMR_HYBRID14     RWMR
#> 972          RWMR_HYBRID15     RWMR
#> 973          RWMR_HYBRID16     RWMR
#> 974          RWMR_HYBRID17     RWMR
#> 975          RWMR_HYBRID18     RWMR
#> 976          RWMR_HYBRID19     RWMR
#> 977           RWMR_HYBRID2     RWMR
#> 978          RWMR_HYBRID20     RWMR
#> 979          RWMR_HYBRID21     RWMR
#> 980          RWMR_HYBRID22     RWMR
#> 981          RWMR_HYBRID23     RWMR
#> 982          RWMR_HYBRID24     RWMR
#> 983          RWMR_HYBRID25     RWMR
#> 984          RWMR_HYBRID26     RWMR
#> 985          RWMR_HYBRID27     RWMR
#> 986          RWMR_HYBRID28     RWMR
#> 987          RWMR_HYBRID29     RWMR
#> 988           RWMR_HYBRID3     RWMR
#> 989          RWMR_HYBRID30     RWMR
#> 990          RWMR_HYBRID31     RWMR
#> 991          RWMR_HYBRID32     RWMR
#> 992          RWMR_HYBRID33     RWMR
#> 993          RWMR_HYBRID34     RWMR
#> 994          RWMR_HYBRID35     RWMR
#> 995          RWMR_HYBRID36     RWMR
#> 996          RWMR_HYBRID37     RWMR
#> 997          RWMR_HYBRID38     RWMR
#> 998          RWMR_HYBRID39     RWMR
#> 999           RWMR_HYBRID4     RWMR
#> 1000         RWMR_HYBRID40     RWMR
#> 1001         RWMR_HYBRID41     RWMR
#> 1002         RWMR_HYBRID42     RWMR
#> 1003         RWMR_HYBRID43     RWMR
#> 1004         RWMR_HYBRID44     RWMR
#> 1005         RWMR_HYBRID45     RWMR
#> 1006         RWMR_HYBRID46     RWMR
#> 1007         RWMR_HYBRID47     RWMR
#> 1008         RWMR_HYBRID48     RWMR
#> 1009         RWMR_HYBRID49     RWMR
#> 1010          RWMR_HYBRID5     RWMR
#> 1011         RWMR_HYBRID50     RWMR
#> 1012          RWMR_HYBRID6     RWMR
#> 1013          RWMR_HYBRID7     RWMR
#> 1014          RWMR_HYBRID8     RWMR
#> 1015          RWMR_HYBRID9     RWMR
#> 1016           SBT113_NTAT   SBT113
#> 1017           SBT114_NTAT   SBT114
#> 1018           SBT123_NTAT   SBT123
#> 1019           SBT124_NTAT   SBT124
#> 1020              SFCR_SFC     SFCR
#> 1021             SHTFL_SFC    SHTFL
#> 1022           SNMR_1000MB     SNMR
#> 1023            SNMR_100MB     SNMR
#> 1024         SNMR_1013P2MB     SNMR
#> 1025            SNMR_125MB     SNMR
#> 1026            SNMR_150MB     SNMR
#> 1027            SNMR_175MB     SNMR
#> 1028            SNMR_200MB     SNMR
#> 1029            SNMR_225MB     SNMR
#> 1030            SNMR_250MB     SNMR
#> 1031            SNMR_275MB     SNMR
#> 1032            SNMR_300MB     SNMR
#> 1033            SNMR_325MB     SNMR
#> 1034            SNMR_350MB     SNMR
#> 1035            SNMR_375MB     SNMR
#> 1036            SNMR_400MB     SNMR
#> 1037            SNMR_425MB     SNMR
#> 1038            SNMR_450MB     SNMR
#> 1039            SNMR_475MB     SNMR
#> 1040            SNMR_500MB     SNMR
#> 1041             SNMR_50MB     SNMR
#> 1042            SNMR_525MB     SNMR
#> 1043            SNMR_550MB     SNMR
#> 1044            SNMR_575MB     SNMR
#> 1045            SNMR_600MB     SNMR
#> 1046            SNMR_625MB     SNMR
#> 1047            SNMR_650MB     SNMR
#> 1048            SNMR_675MB     SNMR
#> 1049            SNMR_700MB     SNMR
#> 1050            SNMR_725MB     SNMR
#> 1051            SNMR_750MB     SNMR
#> 1052             SNMR_75MB     SNMR
#> 1053            SNMR_775MB     SNMR
#> 1054            SNMR_800MB     SNMR
#> 1055            SNMR_825MB     SNMR
#> 1056            SNMR_850MB     SNMR
#> 1057            SNMR_875MB     SNMR
#> 1058            SNMR_900MB     SNMR
#> 1059            SNMR_925MB     SNMR
#> 1060            SNMR_950MB     SNMR
#> 1061            SNMR_975MB     SNMR
#> 1062          SNMR_HYBRID1     SNMR
#> 1063         SNMR_HYBRID10     SNMR
#> 1064         SNMR_HYBRID11     SNMR
#> 1065         SNMR_HYBRID12     SNMR
#> 1066         SNMR_HYBRID13     SNMR
#> 1067         SNMR_HYBRID14     SNMR
#> 1068         SNMR_HYBRID15     SNMR
#> 1069         SNMR_HYBRID16     SNMR
#> 1070         SNMR_HYBRID17     SNMR
#> 1071         SNMR_HYBRID18     SNMR
#> 1072         SNMR_HYBRID19     SNMR
#> 1073          SNMR_HYBRID2     SNMR
#> 1074         SNMR_HYBRID20     SNMR
#> 1075         SNMR_HYBRID21     SNMR
#> 1076         SNMR_HYBRID22     SNMR
#> 1077         SNMR_HYBRID23     SNMR
#> 1078         SNMR_HYBRID24     SNMR
#> 1079         SNMR_HYBRID25     SNMR
#> 1080         SNMR_HYBRID26     SNMR
#> 1081         SNMR_HYBRID27     SNMR
#> 1082         SNMR_HYBRID28     SNMR
#> 1083         SNMR_HYBRID29     SNMR
#> 1084          SNMR_HYBRID3     SNMR
#> 1085         SNMR_HYBRID30     SNMR
#> 1086         SNMR_HYBRID31     SNMR
#> 1087         SNMR_HYBRID32     SNMR
#> 1088         SNMR_HYBRID33     SNMR
#> 1089         SNMR_HYBRID34     SNMR
#> 1090         SNMR_HYBRID35     SNMR
#> 1091         SNMR_HYBRID36     SNMR
#> 1092         SNMR_HYBRID37     SNMR
#> 1093         SNMR_HYBRID38     SNMR
#> 1094         SNMR_HYBRID39     SNMR
#> 1095          SNMR_HYBRID4     SNMR
#> 1096         SNMR_HYBRID40     SNMR
#> 1097         SNMR_HYBRID41     SNMR
#> 1098         SNMR_HYBRID42     SNMR
#> 1099         SNMR_HYBRID43     SNMR
#> 1100         SNMR_HYBRID44     SNMR
#> 1101         SNMR_HYBRID45     SNMR
#> 1102         SNMR_HYBRID46     SNMR
#> 1103         SNMR_HYBRID47     SNMR
#> 1104         SNMR_HYBRID48     SNMR
#> 1105         SNMR_HYBRID49     SNMR
#> 1106          SNMR_HYBRID5     SNMR
#> 1107         SNMR_HYBRID50     SNMR
#> 1108          SNMR_HYBRID6     SNMR
#> 1109          SNMR_HYBRID7     SNMR
#> 1110          SNMR_HYBRID8     SNMR
#> 1111          SNMR_HYBRID9     SNMR
#> 1112              SNOD_SFC     SNOD
#> 1113             SNOWC_SFC    SNOWC
#> 1114  SOILW_0P01TO0P01MBGL    SOILW
#> 1115  SOILW_0P04TO0P04MBGL    SOILW
#> 1116    SOILW_0P1TO0P1MBGL    SOILW
#> 1117    SOILW_0P3TO0P3MBGL    SOILW
#> 1118    SOILW_0P6TO0P6MBGL    SOILW
#> 1119        SOILW_0TO0MBGL    SOILW
#> 1120    SOILW_1P6TO1P6MBGL    SOILW
#> 1121        SOILW_1TO1MBGL    SOILW
#> 1122        SOILW_3TO3MBGL    SOILW
#> 1123           SPFH_1000MB     SPFH
#> 1124            SPFH_100MB     SPFH
#> 1125         SPFH_1013P2MB     SPFH
#> 1126            SPFH_125MB     SPFH
#> 1127            SPFH_150MB     SPFH
#> 1128            SPFH_175MB     SPFH
#> 1129            SPFH_200MB     SPFH
#> 1130            SPFH_225MB     SPFH
#> 1131            SPFH_250MB     SPFH
#> 1132            SPFH_275MB     SPFH
#> 1133            SPFH_2MAGL     SPFH
#> 1134            SPFH_300MB     SPFH
#> 1135            SPFH_325MB     SPFH
#> 1136            SPFH_350MB     SPFH
#> 1137            SPFH_375MB     SPFH
#> 1138            SPFH_400MB     SPFH
#> 1139            SPFH_425MB     SPFH
#> 1140            SPFH_450MB     SPFH
#> 1141            SPFH_475MB     SPFH
#> 1142            SPFH_500MB     SPFH
#> 1143             SPFH_50MB     SPFH
#> 1144            SPFH_525MB     SPFH
#> 1145            SPFH_550MB     SPFH
#> 1146            SPFH_575MB     SPFH
#> 1147            SPFH_600MB     SPFH
#> 1148            SPFH_625MB     SPFH
#> 1149            SPFH_650MB     SPFH
#> 1150            SPFH_675MB     SPFH
#> 1151            SPFH_700MB     SPFH
#> 1152            SPFH_725MB     SPFH
#> 1153            SPFH_750MB     SPFH
#> 1154             SPFH_75MB     SPFH
#> 1155            SPFH_775MB     SPFH
#> 1156            SPFH_800MB     SPFH
#> 1157            SPFH_825MB     SPFH
#> 1158            SPFH_850MB     SPFH
#> 1159            SPFH_875MB     SPFH
#> 1160            SPFH_900MB     SPFH
#> 1161            SPFH_925MB     SPFH
#> 1162            SPFH_950MB     SPFH
#> 1163            SPFH_975MB     SPFH
#> 1164          SPFH_HYBRID1     SPFH
#> 1165         SPFH_HYBRID10     SPFH
#> 1166         SPFH_HYBRID11     SPFH
#> 1167         SPFH_HYBRID12     SPFH
#> 1168         SPFH_HYBRID13     SPFH
#> 1169         SPFH_HYBRID14     SPFH
#> 1170         SPFH_HYBRID15     SPFH
#> 1171         SPFH_HYBRID16     SPFH
#> 1172         SPFH_HYBRID17     SPFH
#> 1173         SPFH_HYBRID18     SPFH
#> 1174         SPFH_HYBRID19     SPFH
#> 1175          SPFH_HYBRID2     SPFH
#> 1176         SPFH_HYBRID20     SPFH
#> 1177         SPFH_HYBRID21     SPFH
#> 1178         SPFH_HYBRID22     SPFH
#> 1179         SPFH_HYBRID23     SPFH
#> 1180         SPFH_HYBRID24     SPFH
#> 1181         SPFH_HYBRID25     SPFH
#> 1182         SPFH_HYBRID26     SPFH
#> 1183         SPFH_HYBRID27     SPFH
#> 1184         SPFH_HYBRID28     SPFH
#> 1185         SPFH_HYBRID29     SPFH
#> 1186          SPFH_HYBRID3     SPFH
#> 1187         SPFH_HYBRID30     SPFH
#> 1188         SPFH_HYBRID31     SPFH
#> 1189         SPFH_HYBRID32     SPFH
#> 1190         SPFH_HYBRID33     SPFH
#> 1191         SPFH_HYBRID34     SPFH
#> 1192         SPFH_HYBRID35     SPFH
#> 1193         SPFH_HYBRID36     SPFH
#> 1194         SPFH_HYBRID37     SPFH
#> 1195         SPFH_HYBRID38     SPFH
#> 1196         SPFH_HYBRID39     SPFH
#> 1197          SPFH_HYBRID4     SPFH
#> 1198         SPFH_HYBRID40     SPFH
#> 1199         SPFH_HYBRID41     SPFH
#> 1200         SPFH_HYBRID42     SPFH
#> 1201         SPFH_HYBRID43     SPFH
#> 1202         SPFH_HYBRID44     SPFH
#> 1203         SPFH_HYBRID45     SPFH
#> 1204         SPFH_HYBRID46     SPFH
#> 1205         SPFH_HYBRID47     SPFH
#> 1206         SPFH_HYBRID48     SPFH
#> 1207         SPFH_HYBRID49     SPFH
#> 1208          SPFH_HYBRID5     SPFH
#> 1209         SPFH_HYBRID50     SPFH
#> 1210          SPFH_HYBRID6     SPFH
#> 1211          SPFH_HYBRID7     SPFH
#> 1212          SPFH_HYBRID8     SPFH
#> 1213          SPFH_HYBRID9     SPFH
#> 1214         SPNCR_HYBRID1    SPNCR
#> 1215        SPNCR_HYBRID10    SPNCR
#> 1216        SPNCR_HYBRID11    SPNCR
#> 1217        SPNCR_HYBRID12    SPNCR
#> 1218        SPNCR_HYBRID13    SPNCR
#> 1219        SPNCR_HYBRID14    SPNCR
#> 1220        SPNCR_HYBRID15    SPNCR
#> 1221        SPNCR_HYBRID16    SPNCR
#> 1222        SPNCR_HYBRID17    SPNCR
#> 1223        SPNCR_HYBRID18    SPNCR
#> 1224        SPNCR_HYBRID19    SPNCR
#> 1225         SPNCR_HYBRID2    SPNCR
#> 1226        SPNCR_HYBRID20    SPNCR
#> 1227        SPNCR_HYBRID21    SPNCR
#> 1228        SPNCR_HYBRID22    SPNCR
#> 1229        SPNCR_HYBRID23    SPNCR
#> 1230        SPNCR_HYBRID24    SPNCR
#> 1231        SPNCR_HYBRID25    SPNCR
#> 1232        SPNCR_HYBRID26    SPNCR
#> 1233        SPNCR_HYBRID27    SPNCR
#> 1234        SPNCR_HYBRID28    SPNCR
#> 1235        SPNCR_HYBRID29    SPNCR
#> 1236         SPNCR_HYBRID3    SPNCR
#> 1237        SPNCR_HYBRID30    SPNCR
#> 1238        SPNCR_HYBRID31    SPNCR
#> 1239        SPNCR_HYBRID32    SPNCR
#> 1240        SPNCR_HYBRID33    SPNCR
#> 1241        SPNCR_HYBRID34    SPNCR
#> 1242        SPNCR_HYBRID35    SPNCR
#> 1243        SPNCR_HYBRID36    SPNCR
#> 1244        SPNCR_HYBRID37    SPNCR
#> 1245        SPNCR_HYBRID38    SPNCR
#> 1246        SPNCR_HYBRID39    SPNCR
#> 1247         SPNCR_HYBRID4    SPNCR
#> 1248        SPNCR_HYBRID40    SPNCR
#> 1249        SPNCR_HYBRID41    SPNCR
#> 1250        SPNCR_HYBRID42    SPNCR
#> 1251        SPNCR_HYBRID43    SPNCR
#> 1252        SPNCR_HYBRID44    SPNCR
#> 1253        SPNCR_HYBRID45    SPNCR
#> 1254        SPNCR_HYBRID46    SPNCR
#> 1255        SPNCR_HYBRID47    SPNCR
#> 1256        SPNCR_HYBRID48    SPNCR
#> 1257        SPNCR_HYBRID49    SPNCR
#> 1258         SPNCR_HYBRID5    SPNCR
#> 1259        SPNCR_HYBRID50    SPNCR
#> 1260         SPNCR_HYBRID6    SPNCR
#> 1261         SPNCR_HYBRID7    SPNCR
#> 1262         SPNCR_HYBRID8    SPNCR
#> 1263         SPNCR_HYBRID9    SPNCR
#> 1264             SSRUN_SFC    SSRUN
#> 1265              TCDC_BCY     TCDC
#> 1266             TCDC_EATM     TCDC
#> 1267           TCOLG_EATML    TCOLG
#> 1268           TKE_HYBRID1      TKE
#> 1269          TKE_HYBRID10      TKE
#> 1270          TKE_HYBRID11      TKE
#> 1271          TKE_HYBRID12      TKE
#> 1272          TKE_HYBRID13      TKE
#> 1273          TKE_HYBRID14      TKE
#> 1274          TKE_HYBRID15      TKE
#> 1275          TKE_HYBRID16      TKE
#> 1276          TKE_HYBRID17      TKE
#> 1277          TKE_HYBRID18      TKE
#> 1278          TKE_HYBRID19      TKE
#> 1279           TKE_HYBRID2      TKE
#> 1280          TKE_HYBRID20      TKE
#> 1281          TKE_HYBRID21      TKE
#> 1282          TKE_HYBRID22      TKE
#> 1283          TKE_HYBRID23      TKE
#> 1284          TKE_HYBRID24      TKE
#> 1285          TKE_HYBRID25      TKE
#> 1286          TKE_HYBRID26      TKE
#> 1287          TKE_HYBRID27      TKE
#> 1288          TKE_HYBRID28      TKE
#> 1289          TKE_HYBRID29      TKE
#> 1290           TKE_HYBRID3      TKE
#> 1291          TKE_HYBRID30      TKE
#> 1292          TKE_HYBRID31      TKE
#> 1293          TKE_HYBRID32      TKE
#> 1294          TKE_HYBRID33      TKE
#> 1295          TKE_HYBRID34      TKE
#> 1296          TKE_HYBRID35      TKE
#> 1297          TKE_HYBRID36      TKE
#> 1298          TKE_HYBRID37      TKE
#> 1299          TKE_HYBRID38      TKE
#> 1300          TKE_HYBRID39      TKE
#> 1301           TKE_HYBRID4      TKE
#> 1302          TKE_HYBRID40      TKE
#> 1303          TKE_HYBRID41      TKE
#> 1304          TKE_HYBRID42      TKE
#> 1305          TKE_HYBRID43      TKE
#> 1306          TKE_HYBRID44      TKE
#> 1307          TKE_HYBRID45      TKE
#> 1308          TKE_HYBRID46      TKE
#> 1309          TKE_HYBRID47      TKE
#> 1310          TKE_HYBRID48      TKE
#> 1311          TKE_HYBRID49      TKE
#> 1312           TKE_HYBRID5      TKE
#> 1313          TKE_HYBRID50      TKE
#> 1314           TKE_HYBRID6      TKE
#> 1315           TKE_HYBRID7      TKE
#> 1316           TKE_HYBRID8      TKE
#> 1317           TKE_HYBRID9      TKE
#> 1318            TMP_1000MB      TMP
#> 1319             TMP_100MB      TMP
#> 1320          TMP_1013P2MB      TMP
#> 1321             TMP_125MB      TMP
#> 1322             TMP_150MB      TMP
#> 1323             TMP_175MB      TMP
#> 1324             TMP_200MB      TMP
#> 1325             TMP_225MB      TMP
#> 1326             TMP_250MB      TMP
#> 1327             TMP_275MB      TMP
#> 1328             TMP_2MAGL      TMP
#> 1329             TMP_300MB      TMP
#> 1330             TMP_325MB      TMP
#> 1331             TMP_350MB      TMP
#> 1332             TMP_375MB      TMP
#> 1333             TMP_400MB      TMP
#> 1334             TMP_425MB      TMP
#> 1335             TMP_450MB      TMP
#> 1336             TMP_475MB      TMP
#> 1337             TMP_500MB      TMP
#> 1338              TMP_50MB      TMP
#> 1339             TMP_525MB      TMP
#> 1340             TMP_550MB      TMP
#> 1341             TMP_575MB      TMP
#> 1342             TMP_600MB      TMP
#> 1343             TMP_625MB      TMP
#> 1344             TMP_650MB      TMP
#> 1345             TMP_675MB      TMP
#> 1346             TMP_700MB      TMP
#> 1347             TMP_725MB      TMP
#> 1348             TMP_750MB      TMP
#> 1349              TMP_75MB      TMP
#> 1350             TMP_775MB      TMP
#> 1351             TMP_800MB      TMP
#> 1352             TMP_825MB      TMP
#> 1353             TMP_850MB      TMP
#> 1354             TMP_875MB      TMP
#> 1355             TMP_900MB      TMP
#> 1356             TMP_925MB      TMP
#> 1357             TMP_950MB      TMP
#> 1358             TMP_975MB      TMP
#> 1359           TMP_HYBRID1      TMP
#> 1360          TMP_HYBRID10      TMP
#> 1361          TMP_HYBRID11      TMP
#> 1362          TMP_HYBRID12      TMP
#> 1363          TMP_HYBRID13      TMP
#> 1364          TMP_HYBRID14      TMP
#> 1365          TMP_HYBRID15      TMP
#> 1366          TMP_HYBRID16      TMP
#> 1367          TMP_HYBRID17      TMP
#> 1368          TMP_HYBRID18      TMP
#> 1369          TMP_HYBRID19      TMP
#> 1370           TMP_HYBRID2      TMP
#> 1371          TMP_HYBRID20      TMP
#> 1372          TMP_HYBRID21      TMP
#> 1373          TMP_HYBRID22      TMP
#> 1374          TMP_HYBRID23      TMP
#> 1375          TMP_HYBRID24      TMP
#> 1376          TMP_HYBRID25      TMP
#> 1377          TMP_HYBRID26      TMP
#> 1378          TMP_HYBRID27      TMP
#> 1379          TMP_HYBRID28      TMP
#> 1380          TMP_HYBRID29      TMP
#> 1381           TMP_HYBRID3      TMP
#> 1382          TMP_HYBRID30      TMP
#> 1383          TMP_HYBRID31      TMP
#> 1384          TMP_HYBRID32      TMP
#> 1385          TMP_HYBRID33      TMP
#> 1386          TMP_HYBRID34      TMP
#> 1387          TMP_HYBRID35      TMP
#> 1388          TMP_HYBRID36      TMP
#> 1389          TMP_HYBRID37      TMP
#> 1390          TMP_HYBRID38      TMP
#> 1391          TMP_HYBRID39      TMP
#> 1392           TMP_HYBRID4      TMP
#> 1393          TMP_HYBRID40      TMP
#> 1394          TMP_HYBRID41      TMP
#> 1395          TMP_HYBRID42      TMP
#> 1396          TMP_HYBRID43      TMP
#> 1397          TMP_HYBRID44      TMP
#> 1398          TMP_HYBRID45      TMP
#> 1399          TMP_HYBRID46      TMP
#> 1400          TMP_HYBRID47      TMP
#> 1401          TMP_HYBRID48      TMP
#> 1402          TMP_HYBRID49      TMP
#> 1403           TMP_HYBRID5      TMP
#> 1404          TMP_HYBRID50      TMP
#> 1405           TMP_HYBRID6      TMP
#> 1406           TMP_HYBRID7      TMP
#> 1407           TMP_HYBRID8      TMP
#> 1408           TMP_HYBRID9      TMP
#> 1409               TMP_SFC      TMP
#> 1410  TSOIL_0P01TO0P01MBGL    TSOIL
#> 1411  TSOIL_0P04TO0P04MBGL    TSOIL
#> 1412    TSOIL_0P1TO0P1MBGL    TSOIL
#> 1413    TSOIL_0P3TO0P3MBGL    TSOIL
#> 1414    TSOIL_0P6TO0P6MBGL    TSOIL
#> 1415        TSOIL_0TO0MBGL    TSOIL
#> 1416    TSOIL_1P6TO1P6MBGL    TSOIL
#> 1417        TSOIL_1TO1MBGL    TSOIL
#> 1418        TSOIL_3TO3MBGL    TSOIL
#> 1419           UGRD_1000MB     UGRD
#> 1420            UGRD_100MB     UGRD
#> 1421         UGRD_1013P2MB     UGRD
#> 1422           UGRD_10MAGL     UGRD
#> 1423            UGRD_125MB     UGRD
#> 1424            UGRD_150MB     UGRD
#> 1425            UGRD_175MB     UGRD
#> 1426            UGRD_200MB     UGRD
#> 1427            UGRD_225MB     UGRD
#> 1428            UGRD_250MB     UGRD
#> 1429            UGRD_275MB     UGRD
#> 1430            UGRD_300MB     UGRD
#> 1431            UGRD_325MB     UGRD
#> 1432            UGRD_350MB     UGRD
#> 1433            UGRD_375MB     UGRD
#> 1434            UGRD_400MB     UGRD
#> 1435            UGRD_425MB     UGRD
#> 1436            UGRD_450MB     UGRD
#> 1437            UGRD_475MB     UGRD
#> 1438            UGRD_500MB     UGRD
#> 1439             UGRD_50MB     UGRD
#> 1440            UGRD_525MB     UGRD
#> 1441            UGRD_550MB     UGRD
#> 1442            UGRD_575MB     UGRD
#> 1443            UGRD_600MB     UGRD
#> 1444            UGRD_625MB     UGRD
#> 1445            UGRD_650MB     UGRD
#> 1446            UGRD_675MB     UGRD
#> 1447            UGRD_700MB     UGRD
#> 1448            UGRD_725MB     UGRD
#> 1449            UGRD_750MB     UGRD
#> 1450             UGRD_75MB     UGRD
#> 1451            UGRD_775MB     UGRD
#> 1452            UGRD_800MB     UGRD
#> 1453           UGRD_80MAGL     UGRD
#> 1454            UGRD_825MB     UGRD
#> 1455            UGRD_850MB     UGRD
#> 1456            UGRD_875MB     UGRD
#> 1457            UGRD_900MB     UGRD
#> 1458            UGRD_925MB     UGRD
#> 1459            UGRD_950MB     UGRD
#> 1460            UGRD_975MB     UGRD
#> 1461          UGRD_HYBRID1     UGRD
#> 1462         UGRD_HYBRID10     UGRD
#> 1463         UGRD_HYBRID11     UGRD
#> 1464         UGRD_HYBRID12     UGRD
#> 1465         UGRD_HYBRID13     UGRD
#> 1466         UGRD_HYBRID14     UGRD
#> 1467         UGRD_HYBRID15     UGRD
#> 1468         UGRD_HYBRID16     UGRD
#> 1469         UGRD_HYBRID17     UGRD
#> 1470         UGRD_HYBRID18     UGRD
#> 1471         UGRD_HYBRID19     UGRD
#> 1472          UGRD_HYBRID2     UGRD
#> 1473         UGRD_HYBRID20     UGRD
#> 1474         UGRD_HYBRID21     UGRD
#> 1475         UGRD_HYBRID22     UGRD
#> 1476         UGRD_HYBRID23     UGRD
#> 1477         UGRD_HYBRID24     UGRD
#> 1478         UGRD_HYBRID25     UGRD
#> 1479         UGRD_HYBRID26     UGRD
#> 1480         UGRD_HYBRID27     UGRD
#> 1481         UGRD_HYBRID28     UGRD
#> 1482         UGRD_HYBRID29     UGRD
#> 1483          UGRD_HYBRID3     UGRD
#> 1484         UGRD_HYBRID30     UGRD
#> 1485         UGRD_HYBRID31     UGRD
#> 1486         UGRD_HYBRID32     UGRD
#> 1487         UGRD_HYBRID33     UGRD
#> 1488         UGRD_HYBRID34     UGRD
#> 1489         UGRD_HYBRID35     UGRD
#> 1490         UGRD_HYBRID36     UGRD
#> 1491         UGRD_HYBRID37     UGRD
#> 1492         UGRD_HYBRID38     UGRD
#> 1493         UGRD_HYBRID39     UGRD
#> 1494          UGRD_HYBRID4     UGRD
#> 1495         UGRD_HYBRID40     UGRD
#> 1496         UGRD_HYBRID41     UGRD
#> 1497         UGRD_HYBRID42     UGRD
#> 1498         UGRD_HYBRID43     UGRD
#> 1499         UGRD_HYBRID44     UGRD
#> 1500         UGRD_HYBRID45     UGRD
#> 1501         UGRD_HYBRID46     UGRD
#> 1502         UGRD_HYBRID47     UGRD
#> 1503         UGRD_HYBRID48     UGRD
#> 1504         UGRD_HYBRID49     UGRD
#> 1505          UGRD_HYBRID5     UGRD
#> 1506         UGRD_HYBRID50     UGRD
#> 1507          UGRD_HYBRID6     UGRD
#> 1508          UGRD_HYBRID7     UGRD
#> 1509          UGRD_HYBRID8     UGRD
#> 1510          UGRD_HYBRID9     UGRD
#> 1511            ULWRF_NTAT    ULWRF
#> 1512             ULWRF_SFC    ULWRF
#> 1513   UPHL_5000TO2000MAGL     UPHL
#> 1514      USTM_0TO6000MAGL     USTM
#> 1515            USWRF_NTAT    USWRF
#> 1516             USWRF_SFC    USWRF
#> 1517             VBDSF_SFC    VBDSF
#> 1518             VDDSF_SFC    VDDSF
#> 1519               VEG_SFC      VEG
#> 1520           VGRD_1000MB     VGRD
#> 1521            VGRD_100MB     VGRD
#> 1522         VGRD_1013P2MB     VGRD
#> 1523           VGRD_10MAGL     VGRD
#> 1524            VGRD_125MB     VGRD
#> 1525            VGRD_150MB     VGRD
#> 1526            VGRD_175MB     VGRD
#> 1527            VGRD_200MB     VGRD
#> 1528            VGRD_225MB     VGRD
#> 1529            VGRD_250MB     VGRD
#> 1530            VGRD_275MB     VGRD
#> 1531            VGRD_300MB     VGRD
#> 1532            VGRD_325MB     VGRD
#> 1533            VGRD_350MB     VGRD
#> 1534            VGRD_375MB     VGRD
#> 1535            VGRD_400MB     VGRD
#> 1536            VGRD_425MB     VGRD
#> 1537            VGRD_450MB     VGRD
#> 1538            VGRD_475MB     VGRD
#> 1539            VGRD_500MB     VGRD
#> 1540             VGRD_50MB     VGRD
#> 1541            VGRD_525MB     VGRD
#> 1542            VGRD_550MB     VGRD
#> 1543            VGRD_575MB     VGRD
#> 1544            VGRD_600MB     VGRD
#> 1545            VGRD_625MB     VGRD
#> 1546            VGRD_650MB     VGRD
#> 1547            VGRD_675MB     VGRD
#> 1548            VGRD_700MB     VGRD
#> 1549            VGRD_725MB     VGRD
#> 1550            VGRD_750MB     VGRD
#> 1551             VGRD_75MB     VGRD
#> 1552            VGRD_775MB     VGRD
#> 1553            VGRD_800MB     VGRD
#> 1554           VGRD_80MAGL     VGRD
#> 1555            VGRD_825MB     VGRD
#> 1556            VGRD_850MB     VGRD
#> 1557            VGRD_875MB     VGRD
#> 1558            VGRD_900MB     VGRD
#> 1559            VGRD_925MB     VGRD
#> 1560            VGRD_950MB     VGRD
#> 1561            VGRD_975MB     VGRD
#> 1562          VGRD_HYBRID1     VGRD
#> 1563         VGRD_HYBRID10     VGRD
#> 1564         VGRD_HYBRID11     VGRD
#> 1565         VGRD_HYBRID12     VGRD
#> 1566         VGRD_HYBRID13     VGRD
#> 1567         VGRD_HYBRID14     VGRD
#> 1568         VGRD_HYBRID15     VGRD
#> 1569         VGRD_HYBRID16     VGRD
#> 1570         VGRD_HYBRID17     VGRD
#> 1571         VGRD_HYBRID18     VGRD
#> 1572         VGRD_HYBRID19     VGRD
#> 1573          VGRD_HYBRID2     VGRD
#> 1574         VGRD_HYBRID20     VGRD
#> 1575         VGRD_HYBRID21     VGRD
#> 1576         VGRD_HYBRID22     VGRD
#> 1577         VGRD_HYBRID23     VGRD
#> 1578         VGRD_HYBRID24     VGRD
#> 1579         VGRD_HYBRID25     VGRD
#> 1580         VGRD_HYBRID26     VGRD
#> 1581         VGRD_HYBRID27     VGRD
#> 1582         VGRD_HYBRID28     VGRD
#> 1583         VGRD_HYBRID29     VGRD
#> 1584          VGRD_HYBRID3     VGRD
#> 1585         VGRD_HYBRID30     VGRD
#> 1586         VGRD_HYBRID31     VGRD
#> 1587         VGRD_HYBRID32     VGRD
#> 1588         VGRD_HYBRID33     VGRD
#> 1589         VGRD_HYBRID34     VGRD
#> 1590         VGRD_HYBRID35     VGRD
#> 1591         VGRD_HYBRID36     VGRD
#> 1592         VGRD_HYBRID37     VGRD
#> 1593         VGRD_HYBRID38     VGRD
#> 1594         VGRD_HYBRID39     VGRD
#> 1595          VGRD_HYBRID4     VGRD
#> 1596         VGRD_HYBRID40     VGRD
#> 1597         VGRD_HYBRID41     VGRD
#> 1598         VGRD_HYBRID42     VGRD
#> 1599         VGRD_HYBRID43     VGRD
#> 1600         VGRD_HYBRID44     VGRD
#> 1601         VGRD_HYBRID45     VGRD
#> 1602         VGRD_HYBRID46     VGRD
#> 1603         VGRD_HYBRID47     VGRD
#> 1604         VGRD_HYBRID48     VGRD
#> 1605         VGRD_HYBRID49     VGRD
#> 1606          VGRD_HYBRID5     VGRD
#> 1607         VGRD_HYBRID50     VGRD
#> 1608          VGRD_HYBRID6     VGRD
#> 1609          VGRD_HYBRID7     VGRD
#> 1610          VGRD_HYBRID8     VGRD
#> 1611          VGRD_HYBRID9     VGRD
#> 1612             VGTYP_SFC    VGTYP
#> 1613              VIL_EATM      VIL
#> 1614               VIS_SFC      VIS
#> 1615      VSTM_0TO6000MAGL     VSTM
#> 1616     VUCSH_0TO1000MAGL    VUCSH
#> 1617     VUCSH_0TO6000MAGL    VUCSH
#> 1618     VVCSH_0TO1000MAGL    VVCSH
#> 1619     VVCSH_0TO6000MAGL    VVCSH
#> 1620           VVEL_1000MB     VVEL
#> 1621            VVEL_100MB     VVEL
#> 1622         VVEL_1013P2MB     VVEL
#> 1623            VVEL_125MB     VVEL
#> 1624            VVEL_150MB     VVEL
#> 1625            VVEL_175MB     VVEL
#> 1626            VVEL_200MB     VVEL
#> 1627            VVEL_225MB     VVEL
#> 1628            VVEL_250MB     VVEL
#> 1629            VVEL_275MB     VVEL
#> 1630            VVEL_300MB     VVEL
#> 1631            VVEL_325MB     VVEL
#> 1632            VVEL_350MB     VVEL
#> 1633            VVEL_375MB     VVEL
#> 1634            VVEL_400MB     VVEL
#> 1635            VVEL_425MB     VVEL
#> 1636            VVEL_450MB     VVEL
#> 1637            VVEL_475MB     VVEL
#> 1638            VVEL_500MB     VVEL
#> 1639             VVEL_50MB     VVEL
#> 1640            VVEL_525MB     VVEL
#> 1641            VVEL_550MB     VVEL
#> 1642            VVEL_575MB     VVEL
#> 1643            VVEL_600MB     VVEL
#> 1644            VVEL_625MB     VVEL
#> 1645            VVEL_650MB     VVEL
#> 1646            VVEL_675MB     VVEL
#> 1647            VVEL_700MB     VVEL
#> 1648            VVEL_725MB     VVEL
#> 1649            VVEL_750MB     VVEL
#> 1650             VVEL_75MB     VVEL
#> 1651            VVEL_775MB     VVEL
#> 1652            VVEL_800MB     VVEL
#> 1653            VVEL_825MB     VVEL
#> 1654            VVEL_850MB     VVEL
#> 1655            VVEL_875MB     VVEL
#> 1656            VVEL_900MB     VVEL
#> 1657            VVEL_925MB     VVEL
#> 1658            VVEL_950MB     VVEL
#> 1659            VVEL_975MB     VVEL
#> 1660          VVEL_HYBRID1     VVEL
#> 1661         VVEL_HYBRID10     VVEL
#> 1662         VVEL_HYBRID11     VVEL
#> 1663         VVEL_HYBRID12     VVEL
#> 1664         VVEL_HYBRID13     VVEL
#> 1665         VVEL_HYBRID14     VVEL
#> 1666         VVEL_HYBRID15     VVEL
#> 1667         VVEL_HYBRID16     VVEL
#> 1668         VVEL_HYBRID17     VVEL
#> 1669         VVEL_HYBRID18     VVEL
#> 1670         VVEL_HYBRID19     VVEL
#> 1671          VVEL_HYBRID2     VVEL
#> 1672         VVEL_HYBRID20     VVEL
#> 1673         VVEL_HYBRID21     VVEL
#> 1674         VVEL_HYBRID22     VVEL
#> 1675         VVEL_HYBRID23     VVEL
#> 1676         VVEL_HYBRID24     VVEL
#> 1677         VVEL_HYBRID25     VVEL
#> 1678         VVEL_HYBRID26     VVEL
#> 1679         VVEL_HYBRID27     VVEL
#> 1680         VVEL_HYBRID28     VVEL
#> 1681         VVEL_HYBRID29     VVEL
#> 1682          VVEL_HYBRID3     VVEL
#> 1683         VVEL_HYBRID30     VVEL
#> 1684         VVEL_HYBRID31     VVEL
#> 1685         VVEL_HYBRID32     VVEL
#> 1686         VVEL_HYBRID33     VVEL
#> 1687         VVEL_HYBRID34     VVEL
#> 1688         VVEL_HYBRID35     VVEL
#> 1689         VVEL_HYBRID36     VVEL
#> 1690         VVEL_HYBRID37     VVEL
#> 1691         VVEL_HYBRID38     VVEL
#> 1692         VVEL_HYBRID39     VVEL
#> 1693          VVEL_HYBRID4     VVEL
#> 1694         VVEL_HYBRID40     VVEL
#> 1695         VVEL_HYBRID41     VVEL
#> 1696         VVEL_HYBRID42     VVEL
#> 1697         VVEL_HYBRID43     VVEL
#> 1698         VVEL_HYBRID44     VVEL
#> 1699         VVEL_HYBRID45     VVEL
#> 1700         VVEL_HYBRID46     VVEL
#> 1701         VVEL_HYBRID47     VVEL
#> 1702         VVEL_HYBRID48     VVEL
#> 1703         VVEL_HYBRID49     VVEL
#> 1704          VVEL_HYBRID5     VVEL
#> 1705         VVEL_HYBRID50     VVEL
#> 1706          VVEL_HYBRID6     VVEL
#> 1707          VVEL_HYBRID7     VVEL
#> 1708          VVEL_HYBRID8     VVEL
#> 1709          VVEL_HYBRID9     VVEL
#> 1710             WEASD_SFC    WEASD
#> 1711           WIND_10MAGL     WIND
#>                                                              long_name
#> 1                                          Best (4 layer) Lifted Index
#> 2                                                   Absolute Vorticity
#> 3                                                   Absolute Vorticity
#> 4                                                   Absolute Vorticity
#> 5                                                   Absolute Vorticity
#> 6                                                   Absolute Vorticity
#> 7                                                   Absolute Vorticity
#> 8                                                   Absolute Vorticity
#> 9                                                   Absolute Vorticity
#> 10                                                  Absolute Vorticity
#> 11                                                  Absolute Vorticity
#> 12                                                  Absolute Vorticity
#> 13                                                  Absolute Vorticity
#> 14                                                  Absolute Vorticity
#> 15                                                  Absolute Vorticity
#> 16                                                  Absolute Vorticity
#> 17                                                  Absolute Vorticity
#> 18                                                  Absolute Vorticity
#> 19                                                  Absolute Vorticity
#> 20                                                  Absolute Vorticity
#> 21                                                  Absolute Vorticity
#> 22                                                  Absolute Vorticity
#> 23                                                  Absolute Vorticity
#> 24                                                  Absolute Vorticity
#> 25                                                  Absolute Vorticity
#> 26                                                  Absolute Vorticity
#> 27                                                  Absolute Vorticity
#> 28                                                  Absolute Vorticity
#> 29                                                  Absolute Vorticity
#> 30                                                  Absolute Vorticity
#> 31                                                  Absolute Vorticity
#> 32                                                  Absolute Vorticity
#> 33                                                  Absolute Vorticity
#> 34                                                  Absolute Vorticity
#> 35                                                  Absolute Vorticity
#> 36                                                  Absolute Vorticity
#> 37                                                  Absolute Vorticity
#> 38                                                  Absolute Vorticity
#> 39                                                  Absolute Vorticity
#> 40                                                  Absolute Vorticity
#> 41                                                  Absolute Vorticity
#> 42                                           Aerosol Optical Thickness
#> 43                                                 Total Precipitation
#> 44                                                      Total Snowfall
#> 45                                         Baseflow-Groundwater Runoff
#> 46                               Convective Available Potential Energy
#> 47                               Convective Available Potential Energy
#> 48                               Convective Available Potential Energy
#> 49                               Convective Available Potential Energy
#> 50                               Convective Available Potential Energy
#> 51                                        Cloud Forcing Net Solar Flux
#> 52                                           Categorical Freezing Rain
#> 53                                             Categorical Ice Pellets
#> 54                                              Cloud Ice Mixing Ratio
#> 55                                              Cloud Ice Mixing Ratio
#> 56                                              Cloud Ice Mixing Ratio
#> 57                                              Cloud Ice Mixing Ratio
#> 58                                              Cloud Ice Mixing Ratio
#> 59                                              Cloud Ice Mixing Ratio
#> 60                                              Cloud Ice Mixing Ratio
#> 61                                              Cloud Ice Mixing Ratio
#> 62                                              Cloud Ice Mixing Ratio
#> 63                                              Cloud Ice Mixing Ratio
#> 64                                              Cloud Ice Mixing Ratio
#> 65                                              Cloud Ice Mixing Ratio
#> 66                                              Cloud Ice Mixing Ratio
#> 67                                              Cloud Ice Mixing Ratio
#> 68                                              Cloud Ice Mixing Ratio
#> 69                                              Cloud Ice Mixing Ratio
#> 70                                              Cloud Ice Mixing Ratio
#> 71                                              Cloud Ice Mixing Ratio
#> 72                                              Cloud Ice Mixing Ratio
#> 73                                              Cloud Ice Mixing Ratio
#> 74                                              Cloud Ice Mixing Ratio
#> 75                                              Cloud Ice Mixing Ratio
#> 76                                              Cloud Ice Mixing Ratio
#> 77                                              Cloud Ice Mixing Ratio
#> 78                                              Cloud Ice Mixing Ratio
#> 79                                              Cloud Ice Mixing Ratio
#> 80                                              Cloud Ice Mixing Ratio
#> 81                                              Cloud Ice Mixing Ratio
#> 82                                              Cloud Ice Mixing Ratio
#> 83                                              Cloud Ice Mixing Ratio
#> 84                                              Cloud Ice Mixing Ratio
#> 85                                              Cloud Ice Mixing Ratio
#> 86                                              Cloud Ice Mixing Ratio
#> 87                                              Cloud Ice Mixing Ratio
#> 88                                              Cloud Ice Mixing Ratio
#> 89                                              Cloud Ice Mixing Ratio
#> 90                                              Cloud Ice Mixing Ratio
#> 91                                              Cloud Ice Mixing Ratio
#> 92                                              Cloud Ice Mixing Ratio
#> 93                                              Cloud Ice Mixing Ratio
#> 94                                              Cloud Ice Mixing Ratio
#> 95                                              Cloud Ice Mixing Ratio
#> 96                                              Cloud Ice Mixing Ratio
#> 97                                              Cloud Ice Mixing Ratio
#> 98                                              Cloud Ice Mixing Ratio
#> 99                                              Cloud Ice Mixing Ratio
#> 100                                             Cloud Ice Mixing Ratio
#> 101                                             Cloud Ice Mixing Ratio
#> 102                                             Cloud Ice Mixing Ratio
#> 103                                             Cloud Ice Mixing Ratio
#> 104                                             Cloud Ice Mixing Ratio
#> 105                                             Cloud Ice Mixing Ratio
#> 106                                             Cloud Ice Mixing Ratio
#> 107                                             Cloud Ice Mixing Ratio
#> 108                                             Cloud Ice Mixing Ratio
#> 109                                             Cloud Ice Mixing Ratio
#> 110                                             Cloud Ice Mixing Ratio
#> 111                                             Cloud Ice Mixing Ratio
#> 112                                             Cloud Ice Mixing Ratio
#> 113                                             Cloud Ice Mixing Ratio
#> 114                                             Cloud Ice Mixing Ratio
#> 115                                             Cloud Ice Mixing Ratio
#> 116                                             Cloud Ice Mixing Ratio
#> 117                                             Cloud Ice Mixing Ratio
#> 118                                             Cloud Ice Mixing Ratio
#> 119                                             Cloud Ice Mixing Ratio
#> 120                                             Cloud Ice Mixing Ratio
#> 121                                             Cloud Ice Mixing Ratio
#> 122                                             Cloud Ice Mixing Ratio
#> 123                                             Cloud Ice Mixing Ratio
#> 124                                             Cloud Ice Mixing Ratio
#> 125                                             Cloud Ice Mixing Ratio
#> 126                                             Cloud Ice Mixing Ratio
#> 127                                             Cloud Ice Mixing Ratio
#> 128                                             Cloud Ice Mixing Ratio
#> 129                                             Cloud Ice Mixing Ratio
#> 130                                             Cloud Ice Mixing Ratio
#> 131                                             Cloud Ice Mixing Ratio
#> 132                                             Cloud Ice Mixing Ratio
#> 133                                             Cloud Ice Mixing Ratio
#> 134                                             Cloud Ice Mixing Ratio
#> 135                                             Cloud Ice Mixing Ratio
#> 136                                             Cloud Ice Mixing Ratio
#> 137                                             Cloud Ice Mixing Ratio
#> 138                                             Cloud Ice Mixing Ratio
#> 139                                             Cloud Ice Mixing Ratio
#> 140                                             Cloud Ice Mixing Ratio
#> 141                                             Cloud Ice Mixing Ratio
#> 142                                             Cloud Ice Mixing Ratio
#> 143                                             Cloud Ice Mixing Ratio
#> 144                                              Convective Inhibition
#> 145                                              Convective Inhibition
#> 146                                              Convective Inhibition
#> 147                                              Convective Inhibition
#> 148                                                 Cloud Mixing Ratio
#> 149                                                 Cloud Mixing Ratio
#> 150                                                 Cloud Mixing Ratio
#> 151                                                 Cloud Mixing Ratio
#> 152                                                 Cloud Mixing Ratio
#> 153                                                 Cloud Mixing Ratio
#> 154                                                 Cloud Mixing Ratio
#> 155                                                 Cloud Mixing Ratio
#> 156                                                 Cloud Mixing Ratio
#> 157                                                 Cloud Mixing Ratio
#> 158                                                 Cloud Mixing Ratio
#> 159                                                 Cloud Mixing Ratio
#> 160                                                 Cloud Mixing Ratio
#> 161                                                 Cloud Mixing Ratio
#> 162                                                 Cloud Mixing Ratio
#> 163                                                 Cloud Mixing Ratio
#> 164                                                 Cloud Mixing Ratio
#> 165                                                 Cloud Mixing Ratio
#> 166                                                 Cloud Mixing Ratio
#> 167                                                 Cloud Mixing Ratio
#> 168                                                 Cloud Mixing Ratio
#> 169                                                 Cloud Mixing Ratio
#> 170                                                 Cloud Mixing Ratio
#> 171                                                 Cloud Mixing Ratio
#> 172                                                 Cloud Mixing Ratio
#> 173                                                 Cloud Mixing Ratio
#> 174                                                 Cloud Mixing Ratio
#> 175                                                 Cloud Mixing Ratio
#> 176                                                 Cloud Mixing Ratio
#> 177                                                 Cloud Mixing Ratio
#> 178                                                 Cloud Mixing Ratio
#> 179                                                 Cloud Mixing Ratio
#> 180                                                 Cloud Mixing Ratio
#> 181                                                 Cloud Mixing Ratio
#> 182                                                 Cloud Mixing Ratio
#> 183                                                 Cloud Mixing Ratio
#> 184                                                 Cloud Mixing Ratio
#> 185                                                 Cloud Mixing Ratio
#> 186                                                 Cloud Mixing Ratio
#> 187                                                 Cloud Mixing Ratio
#> 188                                                 Cloud Mixing Ratio
#> 189                                                 Cloud Mixing Ratio
#> 190                                                 Cloud Mixing Ratio
#> 191                                                 Cloud Mixing Ratio
#> 192                                                 Cloud Mixing Ratio
#> 193                                                 Cloud Mixing Ratio
#> 194                                                 Cloud Mixing Ratio
#> 195                                                 Cloud Mixing Ratio
#> 196                                                 Cloud Mixing Ratio
#> 197                                                 Cloud Mixing Ratio
#> 198                                                 Cloud Mixing Ratio
#> 199                                                 Cloud Mixing Ratio
#> 200                                                 Cloud Mixing Ratio
#> 201                                                 Cloud Mixing Ratio
#> 202                                                 Cloud Mixing Ratio
#> 203                                                 Cloud Mixing Ratio
#> 204                                                 Cloud Mixing Ratio
#> 205                                                 Cloud Mixing Ratio
#> 206                                                 Cloud Mixing Ratio
#> 207                                                 Cloud Mixing Ratio
#> 208                                                 Cloud Mixing Ratio
#> 209                                                 Cloud Mixing Ratio
#> 210                                                 Cloud Mixing Ratio
#> 211                                                 Cloud Mixing Ratio
#> 212                                                 Cloud Mixing Ratio
#> 213                                                 Cloud Mixing Ratio
#> 214                                                 Cloud Mixing Ratio
#> 215                                                 Cloud Mixing Ratio
#> 216                                                 Cloud Mixing Ratio
#> 217                                                 Cloud Mixing Ratio
#> 218                                                 Cloud Mixing Ratio
#> 219                                                 Cloud Mixing Ratio
#> 220                                                 Cloud Mixing Ratio
#> 221                                                 Cloud Mixing Ratio
#> 222                                                 Cloud Mixing Ratio
#> 223                                                 Cloud Mixing Ratio
#> 224                                                 Cloud Mixing Ratio
#> 225                                                 Cloud Mixing Ratio
#> 226                                                 Cloud Mixing Ratio
#> 227                                                 Cloud Mixing Ratio
#> 228                                                 Cloud Mixing Ratio
#> 229                                                 Cloud Mixing Ratio
#> 230                                                 Cloud Mixing Ratio
#> 231                                                 Cloud Mixing Ratio
#> 232                                                 Cloud Mixing Ratio
#> 233                                                 Cloud Mixing Ratio
#> 234                                                 Cloud Mixing Ratio
#> 235                                                 Cloud Mixing Ratio
#> 236                                                 Cloud Mixing Ratio
#> 237                                                 Cloud Mixing Ratio
#> 238                                         Plant Canopy Surface Water
#> 239                                     Column-Integrated Mass Density
#> 240                                       Percent frozen precipitation
#> 241                                                   Categorical Rain
#> 242                                                   Categorical Snow
#> 243                                       Downward Long-Wave Rad. Flux
#> 244                                              Dew Point Temperature
#> 245                                              Dew Point Temperature
#> 246                                              Dew Point Temperature
#> 247                                              Dew Point Temperature
#> 248                                              Dew Point Temperature
#> 249                                              Dew Point Temperature
#> 250                                              Dew Point Temperature
#> 251                                              Dew Point Temperature
#> 252                                              Dew Point Temperature
#> 253                                              Dew Point Temperature
#> 254                                              Dew Point Temperature
#> 255                                              Dew Point Temperature
#> 256                                              Dew Point Temperature
#> 257                                              Dew Point Temperature
#> 258                                              Dew Point Temperature
#> 259                                              Dew Point Temperature
#> 260                                              Dew Point Temperature
#> 261                                              Dew Point Temperature
#> 262                                              Dew Point Temperature
#> 263                                              Dew Point Temperature
#> 264                                              Dew Point Temperature
#> 265                                              Dew Point Temperature
#> 266                                              Dew Point Temperature
#> 267                                              Dew Point Temperature
#> 268                                              Dew Point Temperature
#> 269                                              Dew Point Temperature
#> 270                                              Dew Point Temperature
#> 271                                              Dew Point Temperature
#> 272                                              Dew Point Temperature
#> 273                                              Dew Point Temperature
#> 274                                              Dew Point Temperature
#> 275                                              Dew Point Temperature
#> 276                                              Dew Point Temperature
#> 277                                              Dew Point Temperature
#> 278                                              Dew Point Temperature
#> 279                                              Dew Point Temperature
#> 280                                              Dew Point Temperature
#> 281                                              Dew Point Temperature
#> 282                                              Dew Point Temperature
#> 283                                              Dew Point Temperature
#> 284                                              Dew Point Temperature
#> 285                                 Downward Short-Wave Radiation Flux
#> 286                                      Vertical Velocity (Geometric)
#> 287                                      Vertical Velocity (Geometric)
#> 288                                            Fraction of Cloud Cover
#> 289                                            Fraction of Cloud Cover
#> 290                                            Fraction of Cloud Cover
#> 291                                            Fraction of Cloud Cover
#> 292                                            Fraction of Cloud Cover
#> 293                                            Fraction of Cloud Cover
#> 294                                            Fraction of Cloud Cover
#> 295                                            Fraction of Cloud Cover
#> 296                                            Fraction of Cloud Cover
#> 297                                            Fraction of Cloud Cover
#> 298                                            Fraction of Cloud Cover
#> 299                                            Fraction of Cloud Cover
#> 300                                            Fraction of Cloud Cover
#> 301                                            Fraction of Cloud Cover
#> 302                                            Fraction of Cloud Cover
#> 303                                            Fraction of Cloud Cover
#> 304                                            Fraction of Cloud Cover
#> 305                                            Fraction of Cloud Cover
#> 306                                            Fraction of Cloud Cover
#> 307                                            Fraction of Cloud Cover
#> 308                                            Fraction of Cloud Cover
#> 309                                            Fraction of Cloud Cover
#> 310                                            Fraction of Cloud Cover
#> 311                                            Fraction of Cloud Cover
#> 312                                            Fraction of Cloud Cover
#> 313                                            Fraction of Cloud Cover
#> 314                                            Fraction of Cloud Cover
#> 315                                            Fraction of Cloud Cover
#> 316                                            Fraction of Cloud Cover
#> 317                                            Fraction of Cloud Cover
#> 318                                            Fraction of Cloud Cover
#> 319                                            Fraction of Cloud Cover
#> 320                                            Fraction of Cloud Cover
#> 321                                            Fraction of Cloud Cover
#> 322                                            Fraction of Cloud Cover
#> 323                                            Fraction of Cloud Cover
#> 324                                            Fraction of Cloud Cover
#> 325                                            Fraction of Cloud Cover
#> 326                                            Fraction of Cloud Cover
#> 327                                            Fraction of Cloud Cover
#> 328                                            Fraction of Cloud Cover
#> 329                                            Fraction of Cloud Cover
#> 330                                            Fraction of Cloud Cover
#> 331                                            Fraction of Cloud Cover
#> 332                                            Fraction of Cloud Cover
#> 333                                            Fraction of Cloud Cover
#> 334                                            Fraction of Cloud Cover
#> 335                                            Fraction of Cloud Cover
#> 336                                            Fraction of Cloud Cover
#> 337                                            Fraction of Cloud Cover
#> 338                                                Frictional Velocity
#> 339                                                        Frozen Rain
#> 340                                                      Freezing Rain
#> 341                                                   Ground Heat Flux
#> 342                                                            Graupel
#> 343                                                            Graupel
#> 344                                                            Graupel
#> 345                                                            Graupel
#> 346                                                            Graupel
#> 347                                                            Graupel
#> 348                                                            Graupel
#> 349                                                            Graupel
#> 350                                                            Graupel
#> 351                                                            Graupel
#> 352                                                            Graupel
#> 353                                                            Graupel
#> 354                                                            Graupel
#> 355                                                            Graupel
#> 356                                                            Graupel
#> 357                                                            Graupel
#> 358                                                            Graupel
#> 359                                                            Graupel
#> 360                                                            Graupel
#> 361                                                            Graupel
#> 362                                                            Graupel
#> 363                                                            Graupel
#> 364                                                            Graupel
#> 365                                                            Graupel
#> 366                                                            Graupel
#> 367                                                            Graupel
#> 368                                                            Graupel
#> 369                                                            Graupel
#> 370                                                            Graupel
#> 371                                                            Graupel
#> 372                                                            Graupel
#> 373                                                            Graupel
#> 374                                                            Graupel
#> 375                                                            Graupel
#> 376                                                            Graupel
#> 377                                                            Graupel
#> 378                                                            Graupel
#> 379                                                            Graupel
#> 380                                                            Graupel
#> 381                                                            Graupel
#> 382                                                            Graupel
#> 383                                                            Graupel
#> 384                                                            Graupel
#> 385                                                            Graupel
#> 386                                                            Graupel
#> 387                                                            Graupel
#> 388                                                            Graupel
#> 389                                                            Graupel
#> 390                                                            Graupel
#> 391                                                            Graupel
#> 392                                                            Graupel
#> 393                                                            Graupel
#> 394                                                            Graupel
#> 395                                                            Graupel
#> 396                                                            Graupel
#> 397                                                            Graupel
#> 398                                                            Graupel
#> 399                                                            Graupel
#> 400                                                            Graupel
#> 401                                                            Graupel
#> 402                                                            Graupel
#> 403                                                            Graupel
#> 404                                                            Graupel
#> 405                                                            Graupel
#> 406                                                            Graupel
#> 407                                                            Graupel
#> 408                                                            Graupel
#> 409                                                            Graupel
#> 410                                                            Graupel
#> 411                                                            Graupel
#> 412                                                            Graupel
#> 413                                                            Graupel
#> 414                                                            Graupel
#> 415                                                            Graupel
#> 416                                                            Graupel
#> 417                                                            Graupel
#> 418                                                            Graupel
#> 419                                                            Graupel
#> 420                                                            Graupel
#> 421                                                            Graupel
#> 422                                                            Graupel
#> 423                                                            Graupel
#> 424                                                            Graupel
#> 425                                                            Graupel
#> 426                                                            Graupel
#> 427                                                            Graupel
#> 428                                                            Graupel
#> 429                                                            Graupel
#> 430                                                            Graupel
#> 431                                                            Graupel
#> 432                                                  Wind Speed (Gust)
#> 433                                                               Hail
#> 434                                                               Hail
#> 435                                                               Hail
#> 436                                                   High Cloud Cover
#> 437                                                Geopotential Height
#> 438                                                Geopotential Height
#> 439                                                Geopotential Height
#> 440                                                Geopotential Height
#> 441                                                Geopotential Height
#> 442                                                Geopotential Height
#> 443                                                Geopotential Height
#> 444                                                Geopotential Height
#> 445                                                Geopotential Height
#> 446                                                Geopotential Height
#> 447                                                Geopotential Height
#> 448                                                Geopotential Height
#> 449                                                Geopotential Height
#> 450                                                Geopotential Height
#> 451                                                Geopotential Height
#> 452                                                Geopotential Height
#> 453                                                Geopotential Height
#> 454                                                Geopotential Height
#> 455                                                Geopotential Height
#> 456                                                Geopotential Height
#> 457                                                Geopotential Height
#> 458                                                Geopotential Height
#> 459                                                Geopotential Height
#> 460                                                Geopotential Height
#> 461                                                Geopotential Height
#> 462                                                Geopotential Height
#> 463                                                Geopotential Height
#> 464                                                Geopotential Height
#> 465                                                Geopotential Height
#> 466                                                Geopotential Height
#> 467                                                Geopotential Height
#> 468                                                Geopotential Height
#> 469                                                Geopotential Height
#> 470                                                Geopotential Height
#> 471                                                Geopotential Height
#> 472                                                Geopotential Height
#> 473                                                Geopotential Height
#> 474                                                Geopotential Height
#> 475                                                Geopotential Height
#> 476                                                Geopotential Height
#> 477                                                Geopotential Height
#> 478                                                Geopotential Height
#> 479                                                Geopotential Height
#> 480                                                Geopotential Height
#> 481                                                Geopotential Height
#> 482                                                Geopotential Height
#> 483                                                Geopotential Height
#> 484                                                Geopotential Height
#> 485                                                Geopotential Height
#> 486                                                Geopotential Height
#> 487                                                Geopotential Height
#> 488                                                Geopotential Height
#> 489                                                Geopotential Height
#> 490                                                Geopotential Height
#> 491                                                Geopotential Height
#> 492                                                Geopotential Height
#> 493                                                Geopotential Height
#> 494                                                Geopotential Height
#> 495                                                Geopotential Height
#> 496                                                Geopotential Height
#> 497                                                Geopotential Height
#> 498                                                Geopotential Height
#> 499                                                Geopotential Height
#> 500                                                Geopotential Height
#> 501                                                Geopotential Height
#> 502                                                Geopotential Height
#> 503                                                Geopotential Height
#> 504                                                Geopotential Height
#> 505                                                Geopotential Height
#> 506                                                Geopotential Height
#> 507                                                Geopotential Height
#> 508                                                Geopotential Height
#> 509                                                Geopotential Height
#> 510                                                Geopotential Height
#> 511                                                Geopotential Height
#> 512                                                Geopotential Height
#> 513                                                Geopotential Height
#> 514                                                Geopotential Height
#> 515                                                Geopotential Height
#> 516                                                Geopotential Height
#> 517                                                Geopotential Height
#> 518                                                Geopotential Height
#> 519                                                Geopotential Height
#> 520                                                Geopotential Height
#> 521                                                Geopotential Height
#> 522                                                Geopotential Height
#> 523                                                Geopotential Height
#> 524                                                Geopotential Height
#> 525                                                Geopotential Height
#> 526                                                Geopotential Height
#> 527                                                Geopotential Height
#> 528                                                Geopotential Height
#> 529                                                Geopotential Height
#> 530                                                Geopotential Height
#> 531                                                Geopotential Height
#> 532                                                Geopotential Height
#> 533                                                Geopotential Height
#> 534                                                Geopotential Height
#> 535                                                Geopotential Height
#> 536                                                Geopotential Height
#> 537                                                Geopotential Height
#> 538                                            Storm Relative Helicity
#> 539                                            Storm Relative Helicity
#> 540                                    Planetary Boundary Layer Height
#> 541                                                          Ice Cover
#> 542                                                    Leaf Area Index
#> 543                                         Land Cover (0=sea, 1=land)
#> 544                                                    Layer Thickness
#> 545                                                    Low Cloud Cover
#> 546                                               Surface Lifted Index
#> 547                                               Latent Heat Net Flux
#> 548                                                          Lightning
#> 549                         Lightning Potential Index (LPI) (see Note)
#> 550                         Lightning Potential Index (LPI) (see Note)
#> 551                                       Mass Density (Concentration)
#> 552                                       Mass Density (Concentration)
#> 553                                       Mass Density (Concentration)
#> 554                                       Mass Density (Concentration)
#> 555                                       Mass Density (Concentration)
#> 556                                       Mass Density (Concentration)
#> 557                                       Mass Density (Concentration)
#> 558                                       Mass Density (Concentration)
#> 559                                       Mass Density (Concentration)
#> 560                                       Mass Density (Concentration)
#> 561                                       Mass Density (Concentration)
#> 562                                       Mass Density (Concentration)
#> 563                                       Mass Density (Concentration)
#> 564                                       Mass Density (Concentration)
#> 565                                       Mass Density (Concentration)
#> 566                                       Mass Density (Concentration)
#> 567                                       Mass Density (Concentration)
#> 568                                       Mass Density (Concentration)
#> 569                                       Mass Density (Concentration)
#> 570                                       Mass Density (Concentration)
#> 571                                       Mass Density (Concentration)
#> 572                                       Mass Density (Concentration)
#> 573                                       Mass Density (Concentration)
#> 574                                       Mass Density (Concentration)
#> 575                                       Mass Density (Concentration)
#> 576                                       Mass Density (Concentration)
#> 577                                       Mass Density (Concentration)
#> 578                                       Mass Density (Concentration)
#> 579                                       Mass Density (Concentration)
#> 580                                       Mass Density (Concentration)
#> 581                                       Mass Density (Concentration)
#> 582                                       Mass Density (Concentration)
#> 583                                       Mass Density (Concentration)
#> 584                                       Mass Density (Concentration)
#> 585                                       Mass Density (Concentration)
#> 586                                       Mass Density (Concentration)
#> 587                                       Mass Density (Concentration)
#> 588                                       Mass Density (Concentration)
#> 589                                       Mass Density (Concentration)
#> 590                                       Mass Density (Concentration)
#> 591                                       Mass Density (Concentration)
#> 592                                       Mass Density (Concentration)
#> 593                                       Mass Density (Concentration)
#> 594                                       Mass Density (Concentration)
#> 595                                       Mass Density (Concentration)
#> 596                                       Mass Density (Concentration)
#> 597                                       Mass Density (Concentration)
#> 598                                       Mass Density (Concentration)
#> 599                                       Mass Density (Concentration)
#> 600                                       Mass Density (Concentration)
#> 601                                       Mass Density (Concentration)
#> 602  Hourly Maximum of Downward Vertical Velocity in the lowest 400hPa
#> 603               Hourly Maximum of Simulated Reflectivity at 1 km AGL
#> 604    Hourly Maximum of Upward Vertical Velocity in the lowest 400hPa
#> 605                       U Component of Hourly Maximum 10m Wind Speed
#> 606                       V Component of Hourly Maximum 10m Wind Speed
#> 607                                                 Medium Cloud Cover
#> 608                                 Hourly Minimum of Updraft Helicity
#> 609                                 Hourly Minimum of Updraft Helicity
#> 610                                 Hourly Minimum of Updraft Helicity
#> 611                                       MSLP (MAPS System Reduction)
#> 612                                              Moisture Availability
#> 613      Hourly Maximum of Updraft Helicity over Layer 2km to 5 km AGL
#> 614      Hourly Maximum of Updraft Helicity over Layer 2km to 5 km AGL
#> 615      Hourly Maximum of Updraft Helicity over Layer 2km to 5 km AGL
#> 616                                  Number Concentration of Cloud Ice
#> 617                                  Number Concentration of Cloud Ice
#> 618                                  Number Concentration of Cloud Ice
#> 619                                  Number Concentration of Cloud Ice
#> 620                                  Number Concentration of Cloud Ice
#> 621                                  Number Concentration of Cloud Ice
#> 622                                  Number Concentration of Cloud Ice
#> 623                                  Number Concentration of Cloud Ice
#> 624                                  Number Concentration of Cloud Ice
#> 625                                  Number Concentration of Cloud Ice
#> 626                                  Number Concentration of Cloud Ice
#> 627                                  Number Concentration of Cloud Ice
#> 628                                  Number Concentration of Cloud Ice
#> 629                                  Number Concentration of Cloud Ice
#> 630                                  Number Concentration of Cloud Ice
#> 631                                  Number Concentration of Cloud Ice
#> 632                                  Number Concentration of Cloud Ice
#> 633                                  Number Concentration of Cloud Ice
#> 634                                  Number Concentration of Cloud Ice
#> 635                                  Number Concentration of Cloud Ice
#> 636                                  Number Concentration of Cloud Ice
#> 637                                  Number Concentration of Cloud Ice
#> 638                                  Number Concentration of Cloud Ice
#> 639                                  Number Concentration of Cloud Ice
#> 640                                  Number Concentration of Cloud Ice
#> 641                                  Number Concentration of Cloud Ice
#> 642                                  Number Concentration of Cloud Ice
#> 643                                  Number Concentration of Cloud Ice
#> 644                                  Number Concentration of Cloud Ice
#> 645                                  Number Concentration of Cloud Ice
#> 646                                  Number Concentration of Cloud Ice
#> 647                                  Number Concentration of Cloud Ice
#> 648                                  Number Concentration of Cloud Ice
#> 649                                  Number Concentration of Cloud Ice
#> 650                                  Number Concentration of Cloud Ice
#> 651                                  Number Concentration of Cloud Ice
#> 652                                  Number Concentration of Cloud Ice
#> 653                                  Number Concentration of Cloud Ice
#> 654                                  Number Concentration of Cloud Ice
#> 655                                  Number Concentration of Cloud Ice
#> 656                                  Number Concentration of Cloud Ice
#> 657                                  Number Concentration of Cloud Ice
#> 658                                  Number Concentration of Cloud Ice
#> 659                                  Number Concentration of Cloud Ice
#> 660                                  Number Concentration of Cloud Ice
#> 661                                  Number Concentration of Cloud Ice
#> 662                                  Number Concentration of Cloud Ice
#> 663                                  Number Concentration of Cloud Ice
#> 664                                  Number Concentration of Cloud Ice
#> 665                                  Number Concentration of Cloud Ice
#> 666                             Number Concentration of Cloud Droplets
#> 667                             Number Concentration of Cloud Droplets
#> 668                             Number Concentration of Cloud Droplets
#> 669                             Number Concentration of Cloud Droplets
#> 670                             Number Concentration of Cloud Droplets
#> 671                             Number Concentration of Cloud Droplets
#> 672                             Number Concentration of Cloud Droplets
#> 673                             Number Concentration of Cloud Droplets
#> 674                             Number Concentration of Cloud Droplets
#> 675                             Number Concentration of Cloud Droplets
#> 676                             Number Concentration of Cloud Droplets
#> 677                             Number Concentration of Cloud Droplets
#> 678                             Number Concentration of Cloud Droplets
#> 679                             Number Concentration of Cloud Droplets
#> 680                             Number Concentration of Cloud Droplets
#> 681                             Number Concentration of Cloud Droplets
#> 682                             Number Concentration of Cloud Droplets
#> 683                             Number Concentration of Cloud Droplets
#> 684                             Number Concentration of Cloud Droplets
#> 685                             Number Concentration of Cloud Droplets
#> 686                             Number Concentration of Cloud Droplets
#> 687                             Number Concentration of Cloud Droplets
#> 688                             Number Concentration of Cloud Droplets
#> 689                             Number Concentration of Cloud Droplets
#> 690                             Number Concentration of Cloud Droplets
#> 691                             Number Concentration of Cloud Droplets
#> 692                             Number Concentration of Cloud Droplets
#> 693                             Number Concentration of Cloud Droplets
#> 694                             Number Concentration of Cloud Droplets
#> 695                             Number Concentration of Cloud Droplets
#> 696                             Number Concentration of Cloud Droplets
#> 697                             Number Concentration of Cloud Droplets
#> 698                             Number Concentration of Cloud Droplets
#> 699                             Number Concentration of Cloud Droplets
#> 700                             Number Concentration of Cloud Droplets
#> 701                             Number Concentration of Cloud Droplets
#> 702                             Number Concentration of Cloud Droplets
#> 703                             Number Concentration of Cloud Droplets
#> 704                             Number Concentration of Cloud Droplets
#> 705                             Number Concentration of Cloud Droplets
#> 706                             Number Concentration of Cloud Droplets
#> 707                             Number Concentration of Cloud Droplets
#> 708                             Number Concentration of Cloud Droplets
#> 709                             Number Concentration of Cloud Droplets
#> 710                             Number Concentration of Cloud Droplets
#> 711                             Number Concentration of Cloud Droplets
#> 712                             Number Concentration of Cloud Droplets
#> 713                             Number Concentration of Cloud Droplets
#> 714                             Number Concentration of Cloud Droplets
#> 715                             Number Concentration of Cloud Droplets
#> 716                     Pressure of level from which parcel was lifted
#> 717                                        Particulate matter (coarse)
#> 718                                        Particulate matter (coarse)
#> 719                                        Particulate matter (coarse)
#> 720                                        Particulate matter (coarse)
#> 721                                        Particulate matter (coarse)
#> 722                                        Particulate matter (coarse)
#> 723                                        Particulate matter (coarse)
#> 724                                        Particulate matter (coarse)
#> 725                                        Particulate matter (coarse)
#> 726                                        Particulate matter (coarse)
#> 727                                        Particulate matter (coarse)
#> 728                                        Particulate matter (coarse)
#> 729                                        Particulate matter (coarse)
#> 730                                        Particulate matter (coarse)
#> 731                                        Particulate matter (coarse)
#> 732                                        Particulate matter (coarse)
#> 733                                        Particulate matter (coarse)
#> 734                                        Particulate matter (coarse)
#> 735                                        Particulate matter (coarse)
#> 736                                        Particulate matter (coarse)
#> 737                                        Particulate matter (coarse)
#> 738                                        Particulate matter (coarse)
#> 739                                        Particulate matter (coarse)
#> 740                                        Particulate matter (coarse)
#> 741                                        Particulate matter (coarse)
#> 742                                        Particulate matter (coarse)
#> 743                                        Particulate matter (coarse)
#> 744                                        Particulate matter (coarse)
#> 745                                        Particulate matter (coarse)
#> 746                                        Particulate matter (coarse)
#> 747                                        Particulate matter (coarse)
#> 748                                        Particulate matter (coarse)
#> 749                                        Particulate matter (coarse)
#> 750                                        Particulate matter (coarse)
#> 751                                        Particulate matter (coarse)
#> 752                                        Particulate matter (coarse)
#> 753                                        Particulate matter (coarse)
#> 754                                        Particulate matter (coarse)
#> 755                                        Particulate matter (coarse)
#> 756                                        Particulate matter (coarse)
#> 757                                        Particulate matter (coarse)
#> 758                                        Particulate matter (coarse)
#> 759                                        Particulate matter (coarse)
#> 760                                        Particulate matter (coarse)
#> 761                                        Particulate matter (coarse)
#> 762                                        Particulate matter (coarse)
#> 763                                        Particulate matter (coarse)
#> 764                                        Particulate matter (coarse)
#> 765                                        Particulate matter (coarse)
#> 766                                        Particulate matter (coarse)
#> 767                                          Particulate matter (fine)
#> 768                                          Particulate matter (fine)
#> 769                                          Particulate matter (fine)
#> 770                                          Particulate matter (fine)
#> 771                                          Particulate matter (fine)
#> 772                                          Particulate matter (fine)
#> 773                                          Particulate matter (fine)
#> 774                                          Particulate matter (fine)
#> 775                                          Particulate matter (fine)
#> 776                                          Particulate matter (fine)
#> 777                                          Particulate matter (fine)
#> 778                                          Particulate matter (fine)
#> 779                                          Particulate matter (fine)
#> 780                                          Particulate matter (fine)
#> 781                                          Particulate matter (fine)
#> 782                                          Particulate matter (fine)
#> 783                                          Particulate matter (fine)
#> 784                                          Particulate matter (fine)
#> 785                                          Particulate matter (fine)
#> 786                                          Particulate matter (fine)
#> 787                                          Particulate matter (fine)
#> 788                                          Particulate matter (fine)
#> 789                                          Particulate matter (fine)
#> 790                                          Particulate matter (fine)
#> 791                                          Particulate matter (fine)
#> 792                                          Particulate matter (fine)
#> 793                                          Particulate matter (fine)
#> 794                                          Particulate matter (fine)
#> 795                                          Particulate matter (fine)
#> 796                                          Particulate matter (fine)
#> 797                                          Particulate matter (fine)
#> 798                                          Particulate matter (fine)
#> 799                                          Particulate matter (fine)
#> 800                                          Particulate matter (fine)
#> 801                                          Particulate matter (fine)
#> 802                                          Particulate matter (fine)
#> 803                                          Particulate matter (fine)
#> 804                                          Particulate matter (fine)
#> 805                                          Particulate matter (fine)
#> 806                                          Particulate matter (fine)
#> 807                                          Particulate matter (fine)
#> 808                                          Particulate matter (fine)
#> 809                                          Particulate matter (fine)
#> 810                                          Particulate matter (fine)
#> 811                                          Particulate matter (fine)
#> 812                                          Particulate matter (fine)
#> 813                                          Particulate matter (fine)
#> 814                                          Particulate matter (fine)
#> 815                                          Particulate matter (fine)
#> 816                                          Particulate matter (fine)
#> 817                                              Potential Temperature
#> 818                                                 Precipitation Rate
#> 819                                                           Pressure
#> 820                                                           Pressure
#> 821                                                           Pressure
#> 822                                                           Pressure
#> 823                                                           Pressure
#> 824                                                           Pressure
#> 825                                                           Pressure
#> 826                                                           Pressure
#> 827                                                           Pressure
#> 828                                                           Pressure
#> 829                                                           Pressure
#> 830                                                           Pressure
#> 831                                                           Pressure
#> 832                                                           Pressure
#> 833                                                           Pressure
#> 834                                                           Pressure
#> 835                                                           Pressure
#> 836                                                           Pressure
#> 837                                                           Pressure
#> 838                                                           Pressure
#> 839                                                           Pressure
#> 840                                                           Pressure
#> 841                                                           Pressure
#> 842                                                           Pressure
#> 843                                                           Pressure
#> 844                                                           Pressure
#> 845                                                           Pressure
#> 846                                                           Pressure
#> 847                                                           Pressure
#> 848                                                           Pressure
#> 849                                                           Pressure
#> 850                                                           Pressure
#> 851                                                           Pressure
#> 852                                                           Pressure
#> 853                                                           Pressure
#> 854                                                           Pressure
#> 855                                                           Pressure
#> 856                                                           Pressure
#> 857                                                           Pressure
#> 858                                                           Pressure
#> 859                                                           Pressure
#> 860                                                           Pressure
#> 861                                                           Pressure
#> 862                                                           Pressure
#> 863                                                           Pressure
#> 864                                                           Pressure
#> 865                                                           Pressure
#> 866                                                           Pressure
#> 867                                                           Pressure
#> 868                                                           Pressure
#> 869                                                           Pressure
#> 870                                                           Pressure
#> 871                                                           Pressure
#> 872                                                           Pressure
#> 873                                                           Pressure
#> 874                                                 Precipitable Water
#> 875                                             Composite reflectivity
#> 876                                                       Reflectivity
#> 877                                                       Reflectivity
#> 878                                                       Reflectivity
#> 879                                                 Relative Vorticity
#> 880                                                 Relative Vorticity
#> 881                                                           Echo Top
#> 882               Relative Humidity with Respect to Precipitable Water
#> 883                                                  Relative Humidity
#> 884                                                  Relative Humidity
#> 885                                                  Relative Humidity
#> 886                                                  Relative Humidity
#> 887                                                  Relative Humidity
#> 888                                                  Relative Humidity
#> 889                                                  Relative Humidity
#> 890                                                  Relative Humidity
#> 891                                                  Relative Humidity
#> 892                                                  Relative Humidity
#> 893                                                  Relative Humidity
#> 894                                                  Relative Humidity
#> 895                                                  Relative Humidity
#> 896                                                  Relative Humidity
#> 897                                                  Relative Humidity
#> 898                                                  Relative Humidity
#> 899                                                  Relative Humidity
#> 900                                                  Relative Humidity
#> 901                                                  Relative Humidity
#> 902                                                  Relative Humidity
#> 903                                                  Relative Humidity
#> 904                                                  Relative Humidity
#> 905                                                  Relative Humidity
#> 906                                                  Relative Humidity
#> 907                                                  Relative Humidity
#> 908                                                  Relative Humidity
#> 909                                                  Relative Humidity
#> 910                                                  Relative Humidity
#> 911                                                  Relative Humidity
#> 912                                                  Relative Humidity
#> 913                                                  Relative Humidity
#> 914                                                  Relative Humidity
#> 915                                                  Relative Humidity
#> 916                                                  Relative Humidity
#> 917                                                  Relative Humidity
#> 918                                                  Relative Humidity
#> 919                                                  Relative Humidity
#> 920                                                  Relative Humidity
#> 921                                                  Relative Humidity
#> 922                                                  Relative Humidity
#> 923                                                  Relative Humidity
#> 924                                                  Relative Humidity
#> 925                                                  Relative Humidity
#> 926                                                  Rain Mixing Ratio
#> 927                                                  Rain Mixing Ratio
#> 928                                                  Rain Mixing Ratio
#> 929                                                  Rain Mixing Ratio
#> 930                                                  Rain Mixing Ratio
#> 931                                                  Rain Mixing Ratio
#> 932                                                  Rain Mixing Ratio
#> 933                                                  Rain Mixing Ratio
#> 934                                                  Rain Mixing Ratio
#> 935                                                  Rain Mixing Ratio
#> 936                                                  Rain Mixing Ratio
#> 937                                                  Rain Mixing Ratio
#> 938                                                  Rain Mixing Ratio
#> 939                                                  Rain Mixing Ratio
#> 940                                                  Rain Mixing Ratio
#> 941                                                  Rain Mixing Ratio
#> 942                                                  Rain Mixing Ratio
#> 943                                                  Rain Mixing Ratio
#> 944                                                  Rain Mixing Ratio
#> 945                                                  Rain Mixing Ratio
#> 946                                                  Rain Mixing Ratio
#> 947                                                  Rain Mixing Ratio
#> 948                                                  Rain Mixing Ratio
#> 949                                                  Rain Mixing Ratio
#> 950                                                  Rain Mixing Ratio
#> 951                                                  Rain Mixing Ratio
#> 952                                                  Rain Mixing Ratio
#> 953                                                  Rain Mixing Ratio
#> 954                                                  Rain Mixing Ratio
#> 955                                                  Rain Mixing Ratio
#> 956                                                  Rain Mixing Ratio
#> 957                                                  Rain Mixing Ratio
#> 958                                                  Rain Mixing Ratio
#> 959                                                  Rain Mixing Ratio
#> 960                                                  Rain Mixing Ratio
#> 961                                                  Rain Mixing Ratio
#> 962                                                  Rain Mixing Ratio
#> 963                                                  Rain Mixing Ratio
#> 964                                                  Rain Mixing Ratio
#> 965                                                  Rain Mixing Ratio
#> 966                                                  Rain Mixing Ratio
#> 967                                                  Rain Mixing Ratio
#> 968                                                  Rain Mixing Ratio
#> 969                                                  Rain Mixing Ratio
#> 970                                                  Rain Mixing Ratio
#> 971                                                  Rain Mixing Ratio
#> 972                                                  Rain Mixing Ratio
#> 973                                                  Rain Mixing Ratio
#> 974                                                  Rain Mixing Ratio
#> 975                                                  Rain Mixing Ratio
#> 976                                                  Rain Mixing Ratio
#> 977                                                  Rain Mixing Ratio
#> 978                                                  Rain Mixing Ratio
#> 979                                                  Rain Mixing Ratio
#> 980                                                  Rain Mixing Ratio
#> 981                                                  Rain Mixing Ratio
#> 982                                                  Rain Mixing Ratio
#> 983                                                  Rain Mixing Ratio
#> 984                                                  Rain Mixing Ratio
#> 985                                                  Rain Mixing Ratio
#> 986                                                  Rain Mixing Ratio
#> 987                                                  Rain Mixing Ratio
#> 988                                                  Rain Mixing Ratio
#> 989                                                  Rain Mixing Ratio
#> 990                                                  Rain Mixing Ratio
#> 991                                                  Rain Mixing Ratio
#> 992                                                  Rain Mixing Ratio
#> 993                                                  Rain Mixing Ratio
#> 994                                                  Rain Mixing Ratio
#> 995                                                  Rain Mixing Ratio
#> 996                                                  Rain Mixing Ratio
#> 997                                                  Rain Mixing Ratio
#> 998                                                  Rain Mixing Ratio
#> 999                                                  Rain Mixing Ratio
#> 1000                                                 Rain Mixing Ratio
#> 1001                                                 Rain Mixing Ratio
#> 1002                                                 Rain Mixing Ratio
#> 1003                                                 Rain Mixing Ratio
#> 1004                                                 Rain Mixing Ratio
#> 1005                                                 Rain Mixing Ratio
#> 1006                                                 Rain Mixing Ratio
#> 1007                                                 Rain Mixing Ratio
#> 1008                                                 Rain Mixing Ratio
#> 1009                                                 Rain Mixing Ratio
#> 1010                                                 Rain Mixing Ratio
#> 1011                                                 Rain Mixing Ratio
#> 1012                                                 Rain Mixing Ratio
#> 1013                                                 Rain Mixing Ratio
#> 1014                                                 Rain Mixing Ratio
#> 1015                                                 Rain Mixing Ratio
#> 1016           Simulated Brightness Temperature for GOES 11, Channel 3
#> 1017           Simulated Brightness Temperature for GOES 11, Channel 4
#> 1018           Simulated Brightness Temperature for GOES 12, Channel 3
#> 1019           Simulated Brightness Temperature for GOES 12, Channel 4
#> 1020                                                 Surface Roughness
#> 1021                                            Sensible Heat Net Flux
#> 1022                                                 Snow Mixing Ratio
#> 1023                                                 Snow Mixing Ratio
#> 1024                                                 Snow Mixing Ratio
#> 1025                                                 Snow Mixing Ratio
#> 1026                                                 Snow Mixing Ratio
#> 1027                                                 Snow Mixing Ratio
#> 1028                                                 Snow Mixing Ratio
#> 1029                                                 Snow Mixing Ratio
#> 1030                                                 Snow Mixing Ratio
#> 1031                                                 Snow Mixing Ratio
#> 1032                                                 Snow Mixing Ratio
#> 1033                                                 Snow Mixing Ratio
#> 1034                                                 Snow Mixing Ratio
#> 1035                                                 Snow Mixing Ratio
#> 1036                                                 Snow Mixing Ratio
#> 1037                                                 Snow Mixing Ratio
#> 1038                                                 Snow Mixing Ratio
#> 1039                                                 Snow Mixing Ratio
#> 1040                                                 Snow Mixing Ratio
#> 1041                                                 Snow Mixing Ratio
#> 1042                                                 Snow Mixing Ratio
#> 1043                                                 Snow Mixing Ratio
#> 1044                                                 Snow Mixing Ratio
#> 1045                                                 Snow Mixing Ratio
#> 1046                                                 Snow Mixing Ratio
#> 1047                                                 Snow Mixing Ratio
#> 1048                                                 Snow Mixing Ratio
#> 1049                                                 Snow Mixing Ratio
#> 1050                                                 Snow Mixing Ratio
#> 1051                                                 Snow Mixing Ratio
#> 1052                                                 Snow Mixing Ratio
#> 1053                                                 Snow Mixing Ratio
#> 1054                                                 Snow Mixing Ratio
#> 1055                                                 Snow Mixing Ratio
#> 1056                                                 Snow Mixing Ratio
#> 1057                                                 Snow Mixing Ratio
#> 1058                                                 Snow Mixing Ratio
#> 1059                                                 Snow Mixing Ratio
#> 1060                                                 Snow Mixing Ratio
#> 1061                                                 Snow Mixing Ratio
#> 1062                                                 Snow Mixing Ratio
#> 1063                                                 Snow Mixing Ratio
#> 1064                                                 Snow Mixing Ratio
#> 1065                                                 Snow Mixing Ratio
#> 1066                                                 Snow Mixing Ratio
#> 1067                                                 Snow Mixing Ratio
#> 1068                                                 Snow Mixing Ratio
#> 1069                                                 Snow Mixing Ratio
#> 1070                                                 Snow Mixing Ratio
#> 1071                                                 Snow Mixing Ratio
#> 1072                                                 Snow Mixing Ratio
#> 1073                                                 Snow Mixing Ratio
#> 1074                                                 Snow Mixing Ratio
#> 1075                                                 Snow Mixing Ratio
#> 1076                                                 Snow Mixing Ratio
#> 1077                                                 Snow Mixing Ratio
#> 1078                                                 Snow Mixing Ratio
#> 1079                                                 Snow Mixing Ratio
#> 1080                                                 Snow Mixing Ratio
#> 1081                                                 Snow Mixing Ratio
#> 1082                                                 Snow Mixing Ratio
#> 1083                                                 Snow Mixing Ratio
#> 1084                                                 Snow Mixing Ratio
#> 1085                                                 Snow Mixing Ratio
#> 1086                                                 Snow Mixing Ratio
#> 1087                                                 Snow Mixing Ratio
#> 1088                                                 Snow Mixing Ratio
#> 1089                                                 Snow Mixing Ratio
#> 1090                                                 Snow Mixing Ratio
#> 1091                                                 Snow Mixing Ratio
#> 1092                                                 Snow Mixing Ratio
#> 1093                                                 Snow Mixing Ratio
#> 1094                                                 Snow Mixing Ratio
#> 1095                                                 Snow Mixing Ratio
#> 1096                                                 Snow Mixing Ratio
#> 1097                                                 Snow Mixing Ratio
#> 1098                                                 Snow Mixing Ratio
#> 1099                                                 Snow Mixing Ratio
#> 1100                                                 Snow Mixing Ratio
#> 1101                                                 Snow Mixing Ratio
#> 1102                                                 Snow Mixing Ratio
#> 1103                                                 Snow Mixing Ratio
#> 1104                                                 Snow Mixing Ratio
#> 1105                                                 Snow Mixing Ratio
#> 1106                                                 Snow Mixing Ratio
#> 1107                                                 Snow Mixing Ratio
#> 1108                                                 Snow Mixing Ratio
#> 1109                                                 Snow Mixing Ratio
#> 1110                                                 Snow Mixing Ratio
#> 1111                                                 Snow Mixing Ratio
#> 1112                                                        Snow Depth
#> 1113                                                        Snow Cover
#> 1114                                  Volumetric Soil Moisture Content
#> 1115                                  Volumetric Soil Moisture Content
#> 1116                                  Volumetric Soil Moisture Content
#> 1117                                  Volumetric Soil Moisture Content
#> 1118                                  Volumetric Soil Moisture Content
#> 1119                                  Volumetric Soil Moisture Content
#> 1120                                  Volumetric Soil Moisture Content
#> 1121                                  Volumetric Soil Moisture Content
#> 1122                                  Volumetric Soil Moisture Content
#> 1123                                                 Specific Humidity
#> 1124                                                 Specific Humidity
#> 1125                                                 Specific Humidity
#> 1126                                                 Specific Humidity
#> 1127                                                 Specific Humidity
#> 1128                                                 Specific Humidity
#> 1129                                                 Specific Humidity
#> 1130                                                 Specific Humidity
#> 1131                                                 Specific Humidity
#> 1132                                                 Specific Humidity
#> 1133                                                 Specific Humidity
#> 1134                                                 Specific Humidity
#> 1135                                                 Specific Humidity
#> 1136                                                 Specific Humidity
#> 1137                                                 Specific Humidity
#> 1138                                                 Specific Humidity
#> 1139                                                 Specific Humidity
#> 1140                                                 Specific Humidity
#> 1141                                                 Specific Humidity
#> 1142                                                 Specific Humidity
#> 1143                                                 Specific Humidity
#> 1144                                                 Specific Humidity
#> 1145                                                 Specific Humidity
#> 1146                                                 Specific Humidity
#> 1147                                                 Specific Humidity
#> 1148                                                 Specific Humidity
#> 1149                                                 Specific Humidity
#> 1150                                                 Specific Humidity
#> 1151                                                 Specific Humidity
#> 1152                                                 Specific Humidity
#> 1153                                                 Specific Humidity
#> 1154                                                 Specific Humidity
#> 1155                                                 Specific Humidity
#> 1156                                                 Specific Humidity
#> 1157                                                 Specific Humidity
#> 1158                                                 Specific Humidity
#> 1159                                                 Specific Humidity
#> 1160                                                 Specific Humidity
#> 1161                                                 Specific Humidity
#> 1162                                                 Specific Humidity
#> 1163                                                 Specific Humidity
#> 1164                                                 Specific Humidity
#> 1165                                                 Specific Humidity
#> 1166                                                 Specific Humidity
#> 1167                                                 Specific Humidity
#> 1168                                                 Specific Humidity
#> 1169                                                 Specific Humidity
#> 1170                                                 Specific Humidity
#> 1171                                                 Specific Humidity
#> 1172                                                 Specific Humidity
#> 1173                                                 Specific Humidity
#> 1174                                                 Specific Humidity
#> 1175                                                 Specific Humidity
#> 1176                                                 Specific Humidity
#> 1177                                                 Specific Humidity
#> 1178                                                 Specific Humidity
#> 1179                                                 Specific Humidity
#> 1180                                                 Specific Humidity
#> 1181                                                 Specific Humidity
#> 1182                                                 Specific Humidity
#> 1183                                                 Specific Humidity
#> 1184                                                 Specific Humidity
#> 1185                                                 Specific Humidity
#> 1186                                                 Specific Humidity
#> 1187                                                 Specific Humidity
#> 1188                                                 Specific Humidity
#> 1189                                                 Specific Humidity
#> 1190                                                 Specific Humidity
#> 1191                                                 Specific Humidity
#> 1192                                                 Specific Humidity
#> 1193                                                 Specific Humidity
#> 1194                                                 Specific Humidity
#> 1195                                                 Specific Humidity
#> 1196                                                 Specific Humidity
#> 1197                                                 Specific Humidity
#> 1198                                                 Specific Humidity
#> 1199                                                 Specific Humidity
#> 1200                                                 Specific Humidity
#> 1201                                                 Specific Humidity
#> 1202                                                 Specific Humidity
#> 1203                                                 Specific Humidity
#> 1204                                                 Specific Humidity
#> 1205                                                 Specific Humidity
#> 1206                                                 Specific Humidity
#> 1207                                                 Specific Humidity
#> 1208                                                 Specific Humidity
#> 1209                                                 Specific Humidity
#> 1210                                                 Specific Humidity
#> 1211                                                 Specific Humidity
#> 1212                                                 Specific Humidity
#> 1213                                                 Specific Humidity
#> 1214                             Specific Number Concentration of Rain
#> 1215                             Specific Number Concentration of Rain
#> 1216                             Specific Number Concentration of Rain
#> 1217                             Specific Number Concentration of Rain
#> 1218                             Specific Number Concentration of Rain
#> 1219                             Specific Number Concentration of Rain
#> 1220                             Specific Number Concentration of Rain
#> 1221                             Specific Number Concentration of Rain
#> 1222                             Specific Number Concentration of Rain
#> 1223                             Specific Number Concentration of Rain
#> 1224                             Specific Number Concentration of Rain
#> 1225                             Specific Number Concentration of Rain
#> 1226                             Specific Number Concentration of Rain
#> 1227                             Specific Number Concentration of Rain
#> 1228                             Specific Number Concentration of Rain
#> 1229                             Specific Number Concentration of Rain
#> 1230                             Specific Number Concentration of Rain
#> 1231                             Specific Number Concentration of Rain
#> 1232                             Specific Number Concentration of Rain
#> 1233                             Specific Number Concentration of Rain
#> 1234                             Specific Number Concentration of Rain
#> 1235                             Specific Number Concentration of Rain
#> 1236                             Specific Number Concentration of Rain
#> 1237                             Specific Number Concentration of Rain
#> 1238                             Specific Number Concentration of Rain
#> 1239                             Specific Number Concentration of Rain
#> 1240                             Specific Number Concentration of Rain
#> 1241                             Specific Number Concentration of Rain
#> 1242                             Specific Number Concentration of Rain
#> 1243                             Specific Number Concentration of Rain
#> 1244                             Specific Number Concentration of Rain
#> 1245                             Specific Number Concentration of Rain
#> 1246                             Specific Number Concentration of Rain
#> 1247                             Specific Number Concentration of Rain
#> 1248                             Specific Number Concentration of Rain
#> 1249                             Specific Number Concentration of Rain
#> 1250                             Specific Number Concentration of Rain
#> 1251                             Specific Number Concentration of Rain
#> 1252                             Specific Number Concentration of Rain
#> 1253                             Specific Number Concentration of Rain
#> 1254                             Specific Number Concentration of Rain
#> 1255                             Specific Number Concentration of Rain
#> 1256                             Specific Number Concentration of Rain
#> 1257                             Specific Number Concentration of Rain
#> 1258                             Specific Number Concentration of Rain
#> 1259                             Specific Number Concentration of Rain
#> 1260                             Specific Number Concentration of Rain
#> 1261                             Specific Number Concentration of Rain
#> 1262                             Specific Number Concentration of Rain
#> 1263                             Specific Number Concentration of Rain
#> 1264                                              Storm Surface Runoff
#> 1265                                                 Total Cloud Cover
#> 1266                                                 Total Cloud Cover
#> 1267                                    Total Column Integrate Graupel
#> 1268                                          Turbulent Kinetic Energy
#> 1269                                          Turbulent Kinetic Energy
#> 1270                                          Turbulent Kinetic Energy
#> 1271                                          Turbulent Kinetic Energy
#> 1272                                          Turbulent Kinetic Energy
#> 1273                                          Turbulent Kinetic Energy
#> 1274                                          Turbulent Kinetic Energy
#> 1275                                          Turbulent Kinetic Energy
#> 1276                                          Turbulent Kinetic Energy
#> 1277                                          Turbulent Kinetic Energy
#> 1278                                          Turbulent Kinetic Energy
#> 1279                                          Turbulent Kinetic Energy
#> 1280                                          Turbulent Kinetic Energy
#> 1281                                          Turbulent Kinetic Energy
#> 1282                                          Turbulent Kinetic Energy
#> 1283                                          Turbulent Kinetic Energy
#> 1284                                          Turbulent Kinetic Energy
#> 1285                                          Turbulent Kinetic Energy
#> 1286                                          Turbulent Kinetic Energy
#> 1287                                          Turbulent Kinetic Energy
#> 1288                                          Turbulent Kinetic Energy
#> 1289                                          Turbulent Kinetic Energy
#> 1290                                          Turbulent Kinetic Energy
#> 1291                                          Turbulent Kinetic Energy
#> 1292                                          Turbulent Kinetic Energy
#> 1293                                          Turbulent Kinetic Energy
#> 1294                                          Turbulent Kinetic Energy
#> 1295                                          Turbulent Kinetic Energy
#> 1296                                          Turbulent Kinetic Energy
#> 1297                                          Turbulent Kinetic Energy
#> 1298                                          Turbulent Kinetic Energy
#> 1299                                          Turbulent Kinetic Energy
#> 1300                                          Turbulent Kinetic Energy
#> 1301                                          Turbulent Kinetic Energy
#> 1302                                          Turbulent Kinetic Energy
#> 1303                                          Turbulent Kinetic Energy
#> 1304                                          Turbulent Kinetic Energy
#> 1305                                          Turbulent Kinetic Energy
#> 1306                                          Turbulent Kinetic Energy
#> 1307                                          Turbulent Kinetic Energy
#> 1308                                          Turbulent Kinetic Energy
#> 1309                                          Turbulent Kinetic Energy
#> 1310                                          Turbulent Kinetic Energy
#> 1311                                          Turbulent Kinetic Energy
#> 1312                                          Turbulent Kinetic Energy
#> 1313                                          Turbulent Kinetic Energy
#> 1314                                          Turbulent Kinetic Energy
#> 1315                                          Turbulent Kinetic Energy
#> 1316                                          Turbulent Kinetic Energy
#> 1317                                          Turbulent Kinetic Energy
#> 1318                                                       Temperature
#> 1319                                                       Temperature
#> 1320                                                       Temperature
#> 1321                                                       Temperature
#> 1322                                                       Temperature
#> 1323                                                       Temperature
#> 1324                                                       Temperature
#> 1325                                                       Temperature
#> 1326                                                       Temperature
#> 1327                                                       Temperature
#> 1328                                                       Temperature
#> 1329                                                       Temperature
#> 1330                                                       Temperature
#> 1331                                                       Temperature
#> 1332                                                       Temperature
#> 1333                                                       Temperature
#> 1334                                                       Temperature
#> 1335                                                       Temperature
#> 1336                                                       Temperature
#> 1337                                                       Temperature
#> 1338                                                       Temperature
#> 1339                                                       Temperature
#> 1340                                                       Temperature
#> 1341                                                       Temperature
#> 1342                                                       Temperature
#> 1343                                                       Temperature
#> 1344                                                       Temperature
#> 1345                                                       Temperature
#> 1346                                                       Temperature
#> 1347                                                       Temperature
#> 1348                                                       Temperature
#> 1349                                                       Temperature
#> 1350                                                       Temperature
#> 1351                                                       Temperature
#> 1352                                                       Temperature
#> 1353                                                       Temperature
#> 1354                                                       Temperature
#> 1355                                                       Temperature
#> 1356                                                       Temperature
#> 1357                                                       Temperature
#> 1358                                                       Temperature
#> 1359                                                       Temperature
#> 1360                                                       Temperature
#> 1361                                                       Temperature
#> 1362                                                       Temperature
#> 1363                                                       Temperature
#> 1364                                                       Temperature
#> 1365                                                       Temperature
#> 1366                                                       Temperature
#> 1367                                                       Temperature
#> 1368                                                       Temperature
#> 1369                                                       Temperature
#> 1370                                                       Temperature
#> 1371                                                       Temperature
#> 1372                                                       Temperature
#> 1373                                                       Temperature
#> 1374                                                       Temperature
#> 1375                                                       Temperature
#> 1376                                                       Temperature
#> 1377                                                       Temperature
#> 1378                                                       Temperature
#> 1379                                                       Temperature
#> 1380                                                       Temperature
#> 1381                                                       Temperature
#> 1382                                                       Temperature
#> 1383                                                       Temperature
#> 1384                                                       Temperature
#> 1385                                                       Temperature
#> 1386                                                       Temperature
#> 1387                                                       Temperature
#> 1388                                                       Temperature
#> 1389                                                       Temperature
#> 1390                                                       Temperature
#> 1391                                                       Temperature
#> 1392                                                       Temperature
#> 1393                                                       Temperature
#> 1394                                                       Temperature
#> 1395                                                       Temperature
#> 1396                                                       Temperature
#> 1397                                                       Temperature
#> 1398                                                       Temperature
#> 1399                                                       Temperature
#> 1400                                                       Temperature
#> 1401                                                       Temperature
#> 1402                                                       Temperature
#> 1403                                                       Temperature
#> 1404                                                       Temperature
#> 1405                                                       Temperature
#> 1406                                                       Temperature
#> 1407                                                       Temperature
#> 1408                                                       Temperature
#> 1409                                                       Temperature
#> 1410                                                  Soil Temperature
#> 1411                                                  Soil Temperature
#> 1412                                                  Soil Temperature
#> 1413                                                  Soil Temperature
#> 1414                                                  Soil Temperature
#> 1415                                                  Soil Temperature
#> 1416                                                  Soil Temperature
#> 1417                                                  Soil Temperature
#> 1418                                                  Soil Temperature
#> 1419                                               U-Component of Wind
#> 1420                                               U-Component of Wind
#> 1421                                               U-Component of Wind
#> 1422                                               U-Component of Wind
#> 1423                                               U-Component of Wind
#> 1424                                               U-Component of Wind
#> 1425                                               U-Component of Wind
#> 1426                                               U-Component of Wind
#> 1427                                               U-Component of Wind
#> 1428                                               U-Component of Wind
#> 1429                                               U-Component of Wind
#> 1430                                               U-Component of Wind
#> 1431                                               U-Component of Wind
#> 1432                                               U-Component of Wind
#> 1433                                               U-Component of Wind
#> 1434                                               U-Component of Wind
#> 1435                                               U-Component of Wind
#> 1436                                               U-Component of Wind
#> 1437                                               U-Component of Wind
#> 1438                                               U-Component of Wind
#> 1439                                               U-Component of Wind
#> 1440                                               U-Component of Wind
#> 1441                                               U-Component of Wind
#> 1442                                               U-Component of Wind
#> 1443                                               U-Component of Wind
#> 1444                                               U-Component of Wind
#> 1445                                               U-Component of Wind
#> 1446                                               U-Component of Wind
#> 1447                                               U-Component of Wind
#> 1448                                               U-Component of Wind
#> 1449                                               U-Component of Wind
#> 1450                                               U-Component of Wind
#> 1451                                               U-Component of Wind
#> 1452                                               U-Component of Wind
#> 1453                                               U-Component of Wind
#> 1454                                               U-Component of Wind
#> 1455                                               U-Component of Wind
#> 1456                                               U-Component of Wind
#> 1457                                               U-Component of Wind
#> 1458                                               U-Component of Wind
#> 1459                                               U-Component of Wind
#> 1460                                               U-Component of Wind
#> 1461                                               U-Component of Wind
#> 1462                                               U-Component of Wind
#> 1463                                               U-Component of Wind
#> 1464                                               U-Component of Wind
#> 1465                                               U-Component of Wind
#> 1466                                               U-Component of Wind
#> 1467                                               U-Component of Wind
#> 1468                                               U-Component of Wind
#> 1469                                               U-Component of Wind
#> 1470                                               U-Component of Wind
#> 1471                                               U-Component of Wind
#> 1472                                               U-Component of Wind
#> 1473                                               U-Component of Wind
#> 1474                                               U-Component of Wind
#> 1475                                               U-Component of Wind
#> 1476                                               U-Component of Wind
#> 1477                                               U-Component of Wind
#> 1478                                               U-Component of Wind
#> 1479                                               U-Component of Wind
#> 1480                                               U-Component of Wind
#> 1481                                               U-Component of Wind
#> 1482                                               U-Component of Wind
#> 1483                                               U-Component of Wind
#> 1484                                               U-Component of Wind
#> 1485                                               U-Component of Wind
#> 1486                                               U-Component of Wind
#> 1487                                               U-Component of Wind
#> 1488                                               U-Component of Wind
#> 1489                                               U-Component of Wind
#> 1490                                               U-Component of Wind
#> 1491                                               U-Component of Wind
#> 1492                                               U-Component of Wind
#> 1493                                               U-Component of Wind
#> 1494                                               U-Component of Wind
#> 1495                                               U-Component of Wind
#> 1496                                               U-Component of Wind
#> 1497                                               U-Component of Wind
#> 1498                                               U-Component of Wind
#> 1499                                               U-Component of Wind
#> 1500                                               U-Component of Wind
#> 1501                                               U-Component of Wind
#> 1502                                               U-Component of Wind
#> 1503                                               U-Component of Wind
#> 1504                                               U-Component of Wind
#> 1505                                               U-Component of Wind
#> 1506                                               U-Component of Wind
#> 1507                                               U-Component of Wind
#> 1508                                               U-Component of Wind
#> 1509                                               U-Component of Wind
#> 1510                                               U-Component of Wind
#> 1511                                        Upward Long-Wave Rad. Flux
#> 1512                                        Upward Long-Wave Rad. Flux
#> 1513                                                  Updraft Helicity
#> 1514                                          U-Component Storm Motion
#> 1515                                  Upward Short-Wave Radiation Flux
#> 1516                                  Upward Short-Wave Radiation Flux
#> 1517                                  Visible Beam Downward Solar Flux
#> 1518                               Visible Diffuse Downward Solar Flux
#> 1519                                                        Vegetation
#> 1520                                               V-Component of Wind
#> 1521                                               V-Component of Wind
#> 1522                                               V-Component of Wind
#> 1523                                               V-Component of Wind
#> 1524                                               V-Component of Wind
#> 1525                                               V-Component of Wind
#> 1526                                               V-Component of Wind
#> 1527                                               V-Component of Wind
#> 1528                                               V-Component of Wind
#> 1529                                               V-Component of Wind
#> 1530                                               V-Component of Wind
#> 1531                                               V-Component of Wind
#> 1532                                               V-Component of Wind
#> 1533                                               V-Component of Wind
#> 1534                                               V-Component of Wind
#> 1535                                               V-Component of Wind
#> 1536                                               V-Component of Wind
#> 1537                                               V-Component of Wind
#> 1538                                               V-Component of Wind
#> 1539                                               V-Component of Wind
#> 1540                                               V-Component of Wind
#> 1541                                               V-Component of Wind
#> 1542                                               V-Component of Wind
#> 1543                                               V-Component of Wind
#> 1544                                               V-Component of Wind
#> 1545                                               V-Component of Wind
#> 1546                                               V-Component of Wind
#> 1547                                               V-Component of Wind
#> 1548                                               V-Component of Wind
#> 1549                                               V-Component of Wind
#> 1550                                               V-Component of Wind
#> 1551                                               V-Component of Wind
#> 1552                                               V-Component of Wind
#> 1553                                               V-Component of Wind
#> 1554                                               V-Component of Wind
#> 1555                                               V-Component of Wind
#> 1556                                               V-Component of Wind
#> 1557                                               V-Component of Wind
#> 1558                                               V-Component of Wind
#> 1559                                               V-Component of Wind
#> 1560                                               V-Component of Wind
#> 1561                                               V-Component of Wind
#> 1562                                               V-Component of Wind
#> 1563                                               V-Component of Wind
#> 1564                                               V-Component of Wind
#> 1565                                               V-Component of Wind
#> 1566                                               V-Component of Wind
#> 1567                                               V-Component of Wind
#> 1568                                               V-Component of Wind
#> 1569                                               V-Component of Wind
#> 1570                                               V-Component of Wind
#> 1571                                               V-Component of Wind
#> 1572                                               V-Component of Wind
#> 1573                                               V-Component of Wind
#> 1574                                               V-Component of Wind
#> 1575                                               V-Component of Wind
#> 1576                                               V-Component of Wind
#> 1577                                               V-Component of Wind
#> 1578                                               V-Component of Wind
#> 1579                                               V-Component of Wind
#> 1580                                               V-Component of Wind
#> 1581                                               V-Component of Wind
#> 1582                                               V-Component of Wind
#> 1583                                               V-Component of Wind
#> 1584                                               V-Component of Wind
#> 1585                                               V-Component of Wind
#> 1586                                               V-Component of Wind
#> 1587                                               V-Component of Wind
#> 1588                                               V-Component of Wind
#> 1589                                               V-Component of Wind
#> 1590                                               V-Component of Wind
#> 1591                                               V-Component of Wind
#> 1592                                               V-Component of Wind
#> 1593                                               V-Component of Wind
#> 1594                                               V-Component of Wind
#> 1595                                               V-Component of Wind
#> 1596                                               V-Component of Wind
#> 1597                                               V-Component of Wind
#> 1598                                               V-Component of Wind
#> 1599                                               V-Component of Wind
#> 1600                                               V-Component of Wind
#> 1601                                               V-Component of Wind
#> 1602                                               V-Component of Wind
#> 1603                                               V-Component of Wind
#> 1604                                               V-Component of Wind
#> 1605                                               V-Component of Wind
#> 1606                                               V-Component of Wind
#> 1607                                               V-Component of Wind
#> 1608                                               V-Component of Wind
#> 1609                                               V-Component of Wind
#> 1610                                               V-Component of Wind
#> 1611                                               V-Component of Wind
#> 1612                                                   Vegetation Type
#> 1613                                Vertically-Integrated Liquid Water
#> 1614                                                        Visibility
#> 1615                                          V-Component Storm Motion
#> 1616                                        Vertical U-Component Shear
#> 1617                                        Vertical U-Component Shear
#> 1618                                        Vertical V-Component Shear
#> 1619                                        Vertical V-Component Shear
#> 1620                                      Vertical Velocity (Pressure)
#> 1621                                      Vertical Velocity (Pressure)
#> 1622                                      Vertical Velocity (Pressure)
#> 1623                                      Vertical Velocity (Pressure)
#> 1624                                      Vertical Velocity (Pressure)
#> 1625                                      Vertical Velocity (Pressure)
#> 1626                                      Vertical Velocity (Pressure)
#> 1627                                      Vertical Velocity (Pressure)
#> 1628                                      Vertical Velocity (Pressure)
#> 1629                                      Vertical Velocity (Pressure)
#> 1630                                      Vertical Velocity (Pressure)
#> 1631                                      Vertical Velocity (Pressure)
#> 1632                                      Vertical Velocity (Pressure)
#> 1633                                      Vertical Velocity (Pressure)
#> 1634                                      Vertical Velocity (Pressure)
#> 1635                                      Vertical Velocity (Pressure)
#> 1636                                      Vertical Velocity (Pressure)
#> 1637                                      Vertical Velocity (Pressure)
#> 1638                                      Vertical Velocity (Pressure)
#> 1639                                      Vertical Velocity (Pressure)
#> 1640                                      Vertical Velocity (Pressure)
#> 1641                                      Vertical Velocity (Pressure)
#> 1642                                      Vertical Velocity (Pressure)
#> 1643                                      Vertical Velocity (Pressure)
#> 1644                                      Vertical Velocity (Pressure)
#> 1645                                      Vertical Velocity (Pressure)
#> 1646                                      Vertical Velocity (Pressure)
#> 1647                                      Vertical Velocity (Pressure)
#> 1648                                      Vertical Velocity (Pressure)
#> 1649                                      Vertical Velocity (Pressure)
#> 1650                                      Vertical Velocity (Pressure)
#> 1651                                      Vertical Velocity (Pressure)
#> 1652                                      Vertical Velocity (Pressure)
#> 1653                                      Vertical Velocity (Pressure)
#> 1654                                      Vertical Velocity (Pressure)
#> 1655                                      Vertical Velocity (Pressure)
#> 1656                                      Vertical Velocity (Pressure)
#> 1657                                      Vertical Velocity (Pressure)
#> 1658                                      Vertical Velocity (Pressure)
#> 1659                                      Vertical Velocity (Pressure)
#> 1660                                      Vertical Velocity (Pressure)
#> 1661                                      Vertical Velocity (Pressure)
#> 1662                                      Vertical Velocity (Pressure)
#> 1663                                      Vertical Velocity (Pressure)
#> 1664                                      Vertical Velocity (Pressure)
#> 1665                                      Vertical Velocity (Pressure)
#> 1666                                      Vertical Velocity (Pressure)
#> 1667                                      Vertical Velocity (Pressure)
#> 1668                                      Vertical Velocity (Pressure)
#> 1669                                      Vertical Velocity (Pressure)
#> 1670                                      Vertical Velocity (Pressure)
#> 1671                                      Vertical Velocity (Pressure)
#> 1672                                      Vertical Velocity (Pressure)
#> 1673                                      Vertical Velocity (Pressure)
#> 1674                                      Vertical Velocity (Pressure)
#> 1675                                      Vertical Velocity (Pressure)
#> 1676                                      Vertical Velocity (Pressure)
#> 1677                                      Vertical Velocity (Pressure)
#> 1678                                      Vertical Velocity (Pressure)
#> 1679                                      Vertical Velocity (Pressure)
#> 1680                                      Vertical Velocity (Pressure)
#> 1681                                      Vertical Velocity (Pressure)
#> 1682                                      Vertical Velocity (Pressure)
#> 1683                                      Vertical Velocity (Pressure)
#> 1684                                      Vertical Velocity (Pressure)
#> 1685                                      Vertical Velocity (Pressure)
#> 1686                                      Vertical Velocity (Pressure)
#> 1687                                      Vertical Velocity (Pressure)
#> 1688                                      Vertical Velocity (Pressure)
#> 1689                                      Vertical Velocity (Pressure)
#> 1690                                      Vertical Velocity (Pressure)
#> 1691                                      Vertical Velocity (Pressure)
#> 1692                                      Vertical Velocity (Pressure)
#> 1693                                      Vertical Velocity (Pressure)
#> 1694                                      Vertical Velocity (Pressure)
#> 1695                                      Vertical Velocity (Pressure)
#> 1696                                      Vertical Velocity (Pressure)
#> 1697                                      Vertical Velocity (Pressure)
#> 1698                                      Vertical Velocity (Pressure)
#> 1699                                      Vertical Velocity (Pressure)
#> 1700                                      Vertical Velocity (Pressure)
#> 1701                                      Vertical Velocity (Pressure)
#> 1702                                      Vertical Velocity (Pressure)
#> 1703                                      Vertical Velocity (Pressure)
#> 1704                                      Vertical Velocity (Pressure)
#> 1705                                      Vertical Velocity (Pressure)
#> 1706                                      Vertical Velocity (Pressure)
#> 1707                                      Vertical Velocity (Pressure)
#> 1708                                      Vertical Velocity (Pressure)
#> 1709                                      Vertical Velocity (Pressure)
#> 1710                        Water Equivalent of Accumulated Snow Depth
#> 1711                                                        Wind Speed
#>                                                 level          units
#> 1                               180-0 mb above ground              K
#> 2                                             1000 mb            1/s
#> 3                                              100 mb            1/s
#> 4                                           1013.2 mb            1/s
#> 5                                              125 mb            1/s
#> 6                                              150 mb            1/s
#> 7                                              175 mb            1/s
#> 8                                              200 mb            1/s
#> 9                                              225 mb            1/s
#> 10                                             250 mb            1/s
#> 11                                             275 mb            1/s
#> 12                                             300 mb            1/s
#> 13                                             325 mb            1/s
#> 14                                             350 mb            1/s
#> 15                                             375 mb            1/s
#> 16                                             400 mb            1/s
#> 17                                             425 mb            1/s
#> 18                                             450 mb            1/s
#> 19                                             475 mb            1/s
#> 20                                             500 mb            1/s
#> 21                                              50 mb            1/s
#> 22                                             525 mb            1/s
#> 23                                             550 mb            1/s
#> 24                                             575 mb            1/s
#> 25                                             600 mb            1/s
#> 26                                             625 mb            1/s
#> 27                                             650 mb            1/s
#> 28                                             675 mb            1/s
#> 29                                             700 mb            1/s
#> 30                                             725 mb            1/s
#> 31                                             750 mb            1/s
#> 32                                              75 mb            1/s
#> 33                                             775 mb            1/s
#> 34                                             800 mb            1/s
#> 35                                             825 mb            1/s
#> 36                                             850 mb            1/s
#> 37                                             875 mb            1/s
#> 38                                             900 mb            1/s
#> 39                                             925 mb            1/s
#> 40                                             950 mb            1/s
#> 41                                             975 mb            1/s
#> 42   entire atmosphere (considered as a single layer)        Numeric
#> 43                                            surface         kg/m^2
#> 44                                            surface              m
#> 45                                            surface         kg/m^2
#> 46                              0-3000 m above ground           J/kg
#> 47                              180-0 mb above ground           J/kg
#> 48                              255-0 mb above ground           J/kg
#> 49                               90-0 mb above ground           J/kg
#> 50                                            surface           J/kg
#> 51                                            surface          W/m^2
#> 52                                            surface              -
#> 53                                            surface              -
#> 54                                            1000 mb          kg/kg
#> 55                                             100 mb          kg/kg
#> 56                                          1013.2 mb          kg/kg
#> 57                                             125 mb          kg/kg
#> 58                                             150 mb          kg/kg
#> 59                                             175 mb          kg/kg
#> 60                                             200 mb          kg/kg
#> 61                                             225 mb          kg/kg
#> 62                                             250 mb          kg/kg
#> 63                                             275 mb          kg/kg
#> 64                                             300 mb          kg/kg
#> 65                                             325 mb          kg/kg
#> 66                                             350 mb          kg/kg
#> 67                                             375 mb          kg/kg
#> 68                                             400 mb          kg/kg
#> 69                                             425 mb          kg/kg
#> 70                                             450 mb          kg/kg
#> 71                                             475 mb          kg/kg
#> 72                                             500 mb          kg/kg
#> 73                                              50 mb          kg/kg
#> 74                                             525 mb          kg/kg
#> 75                                             550 mb          kg/kg
#> 76                                             575 mb          kg/kg
#> 77                                             600 mb          kg/kg
#> 78                                             625 mb          kg/kg
#> 79                                             650 mb          kg/kg
#> 80                                             675 mb          kg/kg
#> 81                                             700 mb          kg/kg
#> 82                                             725 mb          kg/kg
#> 83                                             750 mb          kg/kg
#> 84                                              75 mb          kg/kg
#> 85                                             775 mb          kg/kg
#> 86                                             800 mb          kg/kg
#> 87                                             825 mb          kg/kg
#> 88                                             850 mb          kg/kg
#> 89                                             875 mb          kg/kg
#> 90                                             900 mb          kg/kg
#> 91                                             925 mb          kg/kg
#> 92                                             950 mb          kg/kg
#> 93                                             975 mb          kg/kg
#> 94                                     1 hybrid level          kg/kg
#> 95                                    10 hybrid level          kg/kg
#> 96                                    11 hybrid level          kg/kg
#> 97                                    12 hybrid level          kg/kg
#> 98                                    13 hybrid level          kg/kg
#> 99                                    14 hybrid level          kg/kg
#> 100                                   15 hybrid level          kg/kg
#> 101                                   16 hybrid level          kg/kg
#> 102                                   17 hybrid level          kg/kg
#> 103                                   18 hybrid level          kg/kg
#> 104                                   19 hybrid level          kg/kg
#> 105                                    2 hybrid level          kg/kg
#> 106                                   20 hybrid level          kg/kg
#> 107                                   21 hybrid level          kg/kg
#> 108                                   22 hybrid level          kg/kg
#> 109                                   23 hybrid level          kg/kg
#> 110                                   24 hybrid level          kg/kg
#> 111                                   25 hybrid level          kg/kg
#> 112                                   26 hybrid level          kg/kg
#> 113                                   27 hybrid level          kg/kg
#> 114                                   28 hybrid level          kg/kg
#> 115                                   29 hybrid level          kg/kg
#> 116                                    3 hybrid level          kg/kg
#> 117                                   30 hybrid level          kg/kg
#> 118                                   31 hybrid level          kg/kg
#> 119                                   32 hybrid level          kg/kg
#> 120                                   33 hybrid level          kg/kg
#> 121                                   34 hybrid level          kg/kg
#> 122                                   35 hybrid level          kg/kg
#> 123                                   36 hybrid level          kg/kg
#> 124                                   37 hybrid level          kg/kg
#> 125                                   38 hybrid level          kg/kg
#> 126                                   39 hybrid level          kg/kg
#> 127                                    4 hybrid level          kg/kg
#> 128                                   40 hybrid level          kg/kg
#> 129                                   41 hybrid level          kg/kg
#> 130                                   42 hybrid level          kg/kg
#> 131                                   43 hybrid level          kg/kg
#> 132                                   44 hybrid level          kg/kg
#> 133                                   45 hybrid level          kg/kg
#> 134                                   46 hybrid level          kg/kg
#> 135                                   47 hybrid level          kg/kg
#> 136                                   48 hybrid level          kg/kg
#> 137                                   49 hybrid level          kg/kg
#> 138                                    5 hybrid level          kg/kg
#> 139                                   50 hybrid level          kg/kg
#> 140                                    6 hybrid level          kg/kg
#> 141                                    7 hybrid level          kg/kg
#> 142                                    8 hybrid level          kg/kg
#> 143                                    9 hybrid level          kg/kg
#> 144                             180-0 mb above ground           J/kg
#> 145                             255-0 mb above ground           J/kg
#> 146                              90-0 mb above ground           J/kg
#> 147                                           surface           J/kg
#> 148                                           1000 mb          kg/kg
#> 149                                            100 mb          kg/kg
#> 150                                         1013.2 mb          kg/kg
#> 151                                            125 mb          kg/kg
#> 152                                            150 mb          kg/kg
#> 153                                            175 mb          kg/kg
#> 154                                            200 mb          kg/kg
#> 155                                            225 mb          kg/kg
#> 156                                            250 mb          kg/kg
#> 157                                            275 mb          kg/kg
#> 158                                            300 mb          kg/kg
#> 159                                            325 mb          kg/kg
#> 160                                            350 mb          kg/kg
#> 161                                            375 mb          kg/kg
#> 162                                            400 mb          kg/kg
#> 163                                            425 mb          kg/kg
#> 164                                            450 mb          kg/kg
#> 165                                            475 mb          kg/kg
#> 166                                            500 mb          kg/kg
#> 167                                             50 mb          kg/kg
#> 168                                            525 mb          kg/kg
#> 169                                            550 mb          kg/kg
#> 170                                            575 mb          kg/kg
#> 171                                            600 mb          kg/kg
#> 172                                            625 mb          kg/kg
#> 173                                            650 mb          kg/kg
#> 174                                            675 mb          kg/kg
#> 175                                            700 mb          kg/kg
#> 176                                            725 mb          kg/kg
#> 177                                            750 mb          kg/kg
#> 178                                             75 mb          kg/kg
#> 179                                            775 mb          kg/kg
#> 180                                            800 mb          kg/kg
#> 181                                            825 mb          kg/kg
#> 182                                            850 mb          kg/kg
#> 183                                            875 mb          kg/kg
#> 184                                            900 mb          kg/kg
#> 185                                            925 mb          kg/kg
#> 186                                            950 mb          kg/kg
#> 187                                            975 mb          kg/kg
#> 188                                    1 hybrid level          kg/kg
#> 189                                   10 hybrid level          kg/kg
#> 190                                   11 hybrid level          kg/kg
#> 191                                   12 hybrid level          kg/kg
#> 192                                   13 hybrid level          kg/kg
#> 193                                   14 hybrid level          kg/kg
#> 194                                   15 hybrid level          kg/kg
#> 195                                   16 hybrid level          kg/kg
#> 196                                   17 hybrid level          kg/kg
#> 197                                   18 hybrid level          kg/kg
#> 198                                   19 hybrid level          kg/kg
#> 199                                    2 hybrid level          kg/kg
#> 200                                   20 hybrid level          kg/kg
#> 201                                   21 hybrid level          kg/kg
#> 202                                   22 hybrid level          kg/kg
#> 203                                   23 hybrid level          kg/kg
#> 204                                   24 hybrid level          kg/kg
#> 205                                   25 hybrid level          kg/kg
#> 206                                   26 hybrid level          kg/kg
#> 207                                   27 hybrid level          kg/kg
#> 208                                   28 hybrid level          kg/kg
#> 209                                   29 hybrid level          kg/kg
#> 210                                    3 hybrid level          kg/kg
#> 211                                   30 hybrid level          kg/kg
#> 212                                   31 hybrid level          kg/kg
#> 213                                   32 hybrid level          kg/kg
#> 214                                   33 hybrid level          kg/kg
#> 215                                   34 hybrid level          kg/kg
#> 216                                   35 hybrid level          kg/kg
#> 217                                   36 hybrid level          kg/kg
#> 218                                   37 hybrid level          kg/kg
#> 219                                   38 hybrid level          kg/kg
#> 220                                   39 hybrid level          kg/kg
#> 221                                    4 hybrid level          kg/kg
#> 222                                   40 hybrid level          kg/kg
#> 223                                   41 hybrid level          kg/kg
#> 224                                   42 hybrid level          kg/kg
#> 225                                   43 hybrid level          kg/kg
#> 226                                   44 hybrid level          kg/kg
#> 227                                   45 hybrid level          kg/kg
#> 228                                   46 hybrid level          kg/kg
#> 229                                   47 hybrid level          kg/kg
#> 230                                   48 hybrid level          kg/kg
#> 231                                   49 hybrid level          kg/kg
#> 232                                    5 hybrid level          kg/kg
#> 233                                   50 hybrid level          kg/kg
#> 234                                    6 hybrid level          kg/kg
#> 235                                    7 hybrid level          kg/kg
#> 236                                    8 hybrid level          kg/kg
#> 237                                    9 hybrid level          kg/kg
#> 238                                           surface         kg/m^2
#> 239  entire atmosphere (considered as a single layer)         kg/m^2
#> 240                                           surface              %
#> 241                                           surface              -
#> 242                                           surface              -
#> 243                                           surface          W/m^2
#> 244                                           1000 mb              K
#> 245                                            100 mb              K
#> 246                                         1013.2 mb              K
#> 247                                            125 mb              K
#> 248                                            150 mb              K
#> 249                                            175 mb              K
#> 250                                            200 mb              K
#> 251                                            225 mb              K
#> 252                                            250 mb              K
#> 253                                            275 mb              K
#> 254                                  2 m above ground              K
#> 255                                            300 mb              K
#> 256                                            325 mb              K
#> 257                                            350 mb              K
#> 258                                            375 mb              K
#> 259                                            400 mb              K
#> 260                                            425 mb              K
#> 261                                            450 mb              K
#> 262                                            475 mb              K
#> 263                                            500 mb              K
#> 264                                             50 mb              K
#> 265                                            525 mb              K
#> 266                                            550 mb              K
#> 267                                            575 mb              K
#> 268                                            600 mb              K
#> 269                                            625 mb              K
#> 270                                            650 mb              K
#> 271                                            675 mb              K
#> 272                                            700 mb              K
#> 273                                            725 mb              K
#> 274                                            750 mb              K
#> 275                                             75 mb              K
#> 276                                            775 mb              K
#> 277                                            800 mb              K
#> 278                                            825 mb              K
#> 279                                            850 mb              K
#> 280                                            875 mb              K
#> 281                                            900 mb              K
#> 282                                            925 mb              K
#> 283                                            950 mb              K
#> 284                                            975 mb              K
#> 285                                           surface          W/m^2
#> 286                               0.5-0.8 sigma layer            m/s
#> 287                                            700 mb            m/s
#> 288                                    1 hybrid level        Numeric
#> 289                                   10 hybrid level        Numeric
#> 290                                   11 hybrid level        Numeric
#> 291                                   12 hybrid level        Numeric
#> 292                                   13 hybrid level        Numeric
#> 293                                   14 hybrid level        Numeric
#> 294                                   15 hybrid level        Numeric
#> 295                                   16 hybrid level        Numeric
#> 296                                   17 hybrid level        Numeric
#> 297                                   18 hybrid level        Numeric
#> 298                                   19 hybrid level        Numeric
#> 299                                    2 hybrid level        Numeric
#> 300                                   20 hybrid level        Numeric
#> 301                                   21 hybrid level        Numeric
#> 302                                   22 hybrid level        Numeric
#> 303                                   23 hybrid level        Numeric
#> 304                                   24 hybrid level        Numeric
#> 305                                   25 hybrid level        Numeric
#> 306                                   26 hybrid level        Numeric
#> 307                                   27 hybrid level        Numeric
#> 308                                   28 hybrid level        Numeric
#> 309                                   29 hybrid level        Numeric
#> 310                                    3 hybrid level        Numeric
#> 311                                   30 hybrid level        Numeric
#> 312                                   31 hybrid level        Numeric
#> 313                                   32 hybrid level        Numeric
#> 314                                   33 hybrid level        Numeric
#> 315                                   34 hybrid level        Numeric
#> 316                                   35 hybrid level        Numeric
#> 317                                   36 hybrid level        Numeric
#> 318                                   37 hybrid level        Numeric
#> 319                                   38 hybrid level        Numeric
#> 320                                   39 hybrid level        Numeric
#> 321                                    4 hybrid level        Numeric
#> 322                                   40 hybrid level        Numeric
#> 323                                   41 hybrid level        Numeric
#> 324                                   42 hybrid level        Numeric
#> 325                                   43 hybrid level        Numeric
#> 326                                   44 hybrid level        Numeric
#> 327                                   45 hybrid level        Numeric
#> 328                                   46 hybrid level        Numeric
#> 329                                   47 hybrid level        Numeric
#> 330                                   48 hybrid level        Numeric
#> 331                                   49 hybrid level        Numeric
#> 332                                    5 hybrid level        Numeric
#> 333                                   50 hybrid level        Numeric
#> 334                                    6 hybrid level        Numeric
#> 335                                    7 hybrid level        Numeric
#> 336                                    8 hybrid level        Numeric
#> 337                                    9 hybrid level        Numeric
#> 338                                           surface            m/s
#> 339                                           surface         kg/m^2
#> 340                                           surface         kg/m^2
#> 341                                           surface          W/m^2
#> 342                                           1000 mb          kg/kg
#> 343                                            100 mb          kg/kg
#> 344                                         1013.2 mb          kg/kg
#> 345                                            125 mb          kg/kg
#> 346                                            150 mb          kg/kg
#> 347                                            175 mb          kg/kg
#> 348                                            200 mb          kg/kg
#> 349                                            225 mb          kg/kg
#> 350                                            250 mb          kg/kg
#> 351                                            275 mb          kg/kg
#> 352                                            300 mb          kg/kg
#> 353                                            325 mb          kg/kg
#> 354                                            350 mb          kg/kg
#> 355                                            375 mb          kg/kg
#> 356                                            400 mb          kg/kg
#> 357                                            425 mb          kg/kg
#> 358                                            450 mb          kg/kg
#> 359                                            475 mb          kg/kg
#> 360                                            500 mb          kg/kg
#> 361                                             50 mb          kg/kg
#> 362                                            525 mb          kg/kg
#> 363                                            550 mb          kg/kg
#> 364                                            575 mb          kg/kg
#> 365                                            600 mb          kg/kg
#> 366                                            625 mb          kg/kg
#> 367                                            650 mb          kg/kg
#> 368                                            675 mb          kg/kg
#> 369                                            700 mb          kg/kg
#> 370                                            725 mb          kg/kg
#> 371                                            750 mb          kg/kg
#> 372                                             75 mb          kg/kg
#> 373                                            775 mb          kg/kg
#> 374                                            800 mb          kg/kg
#> 375                                            825 mb          kg/kg
#> 376                                            850 mb          kg/kg
#> 377                                            875 mb          kg/kg
#> 378                                            900 mb          kg/kg
#> 379                                            925 mb          kg/kg
#> 380                                            950 mb          kg/kg
#> 381                                            975 mb          kg/kg
#> 382                                    1 hybrid level          kg/kg
#> 383                                   10 hybrid level          kg/kg
#> 384                                   11 hybrid level          kg/kg
#> 385                                   12 hybrid level          kg/kg
#> 386                                   13 hybrid level          kg/kg
#> 387                                   14 hybrid level          kg/kg
#> 388                                   15 hybrid level          kg/kg
#> 389                                   16 hybrid level          kg/kg
#> 390                                   17 hybrid level          kg/kg
#> 391                                   18 hybrid level          kg/kg
#> 392                                   19 hybrid level          kg/kg
#> 393                                    2 hybrid level          kg/kg
#> 394                                   20 hybrid level          kg/kg
#> 395                                   21 hybrid level          kg/kg
#> 396                                   22 hybrid level          kg/kg
#> 397                                   23 hybrid level          kg/kg
#> 398                                   24 hybrid level          kg/kg
#> 399                                   25 hybrid level          kg/kg
#> 400                                   26 hybrid level          kg/kg
#> 401                                   27 hybrid level          kg/kg
#> 402                                   28 hybrid level          kg/kg
#> 403                                   29 hybrid level          kg/kg
#> 404                                    3 hybrid level          kg/kg
#> 405                                   30 hybrid level          kg/kg
#> 406                                   31 hybrid level          kg/kg
#> 407                                   32 hybrid level          kg/kg
#> 408                                   33 hybrid level          kg/kg
#> 409                                   34 hybrid level          kg/kg
#> 410                                   35 hybrid level          kg/kg
#> 411                                   36 hybrid level          kg/kg
#> 412                                   37 hybrid level          kg/kg
#> 413                                   38 hybrid level          kg/kg
#> 414                                   39 hybrid level          kg/kg
#> 415                                    4 hybrid level          kg/kg
#> 416                                   40 hybrid level          kg/kg
#> 417                                   41 hybrid level          kg/kg
#> 418                                   42 hybrid level          kg/kg
#> 419                                   43 hybrid level          kg/kg
#> 420                                   44 hybrid level          kg/kg
#> 421                                   45 hybrid level          kg/kg
#> 422                                   46 hybrid level          kg/kg
#> 423                                   47 hybrid level          kg/kg
#> 424                                   48 hybrid level          kg/kg
#> 425                                   49 hybrid level          kg/kg
#> 426                                    5 hybrid level          kg/kg
#> 427                                   50 hybrid level          kg/kg
#> 428                                    6 hybrid level          kg/kg
#> 429                                    7 hybrid level          kg/kg
#> 430                                    8 hybrid level          kg/kg
#> 431                                    9 hybrid level          kg/kg
#> 432                                           surface            m/s
#> 433                                   0.1 sigma level              m
#> 434                                 entire atmosphere              m
#> 435                                           surface              m
#> 436                                  high cloud layer              %
#> 437                                       0C isotherm            gpm
#> 438                                           1000 mb            gpm
#> 439                                            100 mb            gpm
#> 440                                         1013.2 mb            gpm
#> 441                                            125 mb            gpm
#> 442                                            150 mb            gpm
#> 443                                            175 mb            gpm
#> 444                                            200 mb            gpm
#> 445                                            225 mb            gpm
#> 446                                            250 mb            gpm
#> 447                                       253 K level            gpm
#> 448                                       263 K level            gpm
#> 449                                            275 mb            gpm
#> 450                                            300 mb            gpm
#> 451                                            325 mb            gpm
#> 452                                            350 mb            gpm
#> 453                                            375 mb            gpm
#> 454                                            400 mb            gpm
#> 455                                            425 mb            gpm
#> 456                                            450 mb            gpm
#> 457                                            475 mb            gpm
#> 458                                            500 mb            gpm
#> 459                                             50 mb            gpm
#> 460                                            525 mb            gpm
#> 461                                            550 mb            gpm
#> 462                                            575 mb            gpm
#> 463                                            600 mb            gpm
#> 464                                            625 mb            gpm
#> 465                                            650 mb            gpm
#> 466                                            675 mb            gpm
#> 467                                            700 mb            gpm
#> 468                                            725 mb            gpm
#> 469                                            750 mb            gpm
#> 470                                             75 mb            gpm
#> 471                                            775 mb            gpm
#> 472                                            800 mb            gpm
#> 473                                            825 mb            gpm
#> 474                                            850 mb            gpm
#> 475                                            875 mb            gpm
#> 476                                            900 mb            gpm
#> 477                                            925 mb            gpm
#> 478                                            950 mb            gpm
#> 479                                            975 mb            gpm
#> 480          level of adiabatic condensation from sfc            gpm
#> 481                                        cloud base            gpm
#> 482                                     cloud ceiling            gpm
#> 483                                         cloud top            gpm
#> 484                                 equilibrium level            gpm
#> 485               highest tropospheric freezing level            gpm
#> 486                                    1 hybrid level            gpm
#> 487                                   10 hybrid level            gpm
#> 488                                   11 hybrid level            gpm
#> 489                                   12 hybrid level            gpm
#> 490                                   13 hybrid level            gpm
#> 491                                   14 hybrid level            gpm
#> 492                                   15 hybrid level            gpm
#> 493                                   16 hybrid level            gpm
#> 494                                   17 hybrid level            gpm
#> 495                                   18 hybrid level            gpm
#> 496                                   19 hybrid level            gpm
#> 497                                    2 hybrid level            gpm
#> 498                                   20 hybrid level            gpm
#> 499                                   21 hybrid level            gpm
#> 500                                   22 hybrid level            gpm
#> 501                                   23 hybrid level            gpm
#> 502                                   24 hybrid level            gpm
#> 503                                   25 hybrid level            gpm
#> 504                                   26 hybrid level            gpm
#> 505                                   27 hybrid level            gpm
#> 506                                   28 hybrid level            gpm
#> 507                                   29 hybrid level            gpm
#> 508                                    3 hybrid level            gpm
#> 509                                   30 hybrid level            gpm
#> 510                                   31 hybrid level            gpm
#> 511                                   32 hybrid level            gpm
#> 512                                   33 hybrid level            gpm
#> 513                                   34 hybrid level            gpm
#> 514                                   35 hybrid level            gpm
#> 515                                   36 hybrid level            gpm
#> 516                                   37 hybrid level            gpm
#> 517                                   38 hybrid level            gpm
#> 518                                   39 hybrid level            gpm
#> 519                                    4 hybrid level            gpm
#> 520                                   40 hybrid level            gpm
#> 521                                   41 hybrid level            gpm
#> 522                                   42 hybrid level            gpm
#> 523                                   43 hybrid level            gpm
#> 524                                   44 hybrid level            gpm
#> 525                                   45 hybrid level            gpm
#> 526                                   46 hybrid level            gpm
#> 527                                   47 hybrid level            gpm
#> 528                                   48 hybrid level            gpm
#> 529                                   49 hybrid level            gpm
#> 530                                    5 hybrid level            gpm
#> 531                                   50 hybrid level            gpm
#> 532                                    6 hybrid level            gpm
#> 533                                    7 hybrid level            gpm
#> 534                                    8 hybrid level            gpm
#> 535                                    9 hybrid level            gpm
#> 536                                          no_level            gpm
#> 537                                           surface            gpm
#> 538                             1000-0 m above ground        m^2/s^2
#> 539                             3000-0 m above ground        m^2/s^2
#> 540                                           surface              m
#> 541                                           surface     Proportion
#> 542                                           surface        Numeric
#> 543                                           surface     Proportion
#> 544                         261 K level - 256 K level              m
#> 545                                   low cloud layer              %
#> 546                                       500-1000 mb              K
#> 547                                           surface          W/m^2
#> 548                                 entire atmosphere        non-dim
#> 549                                  1 m above ground           J/kg
#> 550                                  2 m above ground           J/kg
#> 551                                  8 m above ground         kg/m^3
#> 552                                    1 hybrid level         kg/m^3
#> 553                                   10 hybrid level         kg/m^3
#> 554                                   11 hybrid level         kg/m^3
#> 555                                   12 hybrid level         kg/m^3
#> 556                                   13 hybrid level         kg/m^3
#> 557                                   14 hybrid level         kg/m^3
#> 558                                   15 hybrid level         kg/m^3
#> 559                                   16 hybrid level         kg/m^3
#> 560                                   17 hybrid level         kg/m^3
#> 561                                   18 hybrid level         kg/m^3
#> 562                                   19 hybrid level         kg/m^3
#> 563                                    2 hybrid level         kg/m^3
#> 564                                   20 hybrid level         kg/m^3
#> 565                                   21 hybrid level         kg/m^3
#> 566                                   22 hybrid level         kg/m^3
#> 567                                   23 hybrid level         kg/m^3
#> 568                                   24 hybrid level         kg/m^3
#> 569                                   25 hybrid level         kg/m^3
#> 570                                   26 hybrid level         kg/m^3
#> 571                                   27 hybrid level         kg/m^3
#> 572                                   28 hybrid level         kg/m^3
#> 573                                   29 hybrid level         kg/m^3
#> 574                                    3 hybrid level         kg/m^3
#> 575                                   30 hybrid level         kg/m^3
#> 576                                   31 hybrid level         kg/m^3
#> 577                                   32 hybrid level         kg/m^3
#> 578                                   33 hybrid level         kg/m^3
#> 579                                   34 hybrid level         kg/m^3
#> 580                                   35 hybrid level         kg/m^3
#> 581                                   36 hybrid level         kg/m^3
#> 582                                   37 hybrid level         kg/m^3
#> 583                                   38 hybrid level         kg/m^3
#> 584                                   39 hybrid level         kg/m^3
#> 585                                    4 hybrid level         kg/m^3
#> 586                                   40 hybrid level         kg/m^3
#> 587                                   41 hybrid level         kg/m^3
#> 588                                   42 hybrid level         kg/m^3
#> 589                                   43 hybrid level         kg/m^3
#> 590                                   44 hybrid level         kg/m^3
#> 591                                   45 hybrid level         kg/m^3
#> 592                                   46 hybrid level         kg/m^3
#> 593                                   47 hybrid level         kg/m^3
#> 594                                   48 hybrid level         kg/m^3
#> 595                                   49 hybrid level         kg/m^3
#> 596                                    5 hybrid level         kg/m^3
#> 597                                   50 hybrid level         kg/m^3
#> 598                                    6 hybrid level         kg/m^3
#> 599                                    7 hybrid level         kg/m^3
#> 600                                    8 hybrid level         kg/m^3
#> 601                                    9 hybrid level         kg/m^3
#> 602                          100-1000 mb above ground            m/s
#> 603                               1000 m above ground             dB
#> 604                          100-1000 mb above ground            m/s
#> 605                                 10 m above ground            m/s
#> 606                                 10 m above ground            m/s
#> 607                                middle cloud layer              %
#> 608                             2000-0 m above ground        m^2/s^2
#> 609                             3000-0 m above ground        m^2/s^2
#> 610                          5000-2000 m above ground        m^2/s^2
#> 611                                    mean sea level             Pa
#> 612                                   0 m underground              %
#> 613                             2000-0 m above ground        m^2/s^2
#> 614                             3000-0 m above ground        m^2/s^2
#> 615                          5000-2000 m above ground        m^2/s^2
#> 616                                    1 hybrid level           1/kg
#> 617                                   10 hybrid level           1/kg
#> 618                                   11 hybrid level           1/kg
#> 619                                   12 hybrid level           1/kg
#> 620                                   13 hybrid level           1/kg
#> 621                                   14 hybrid level           1/kg
#> 622                                   15 hybrid level           1/kg
#> 623                                   16 hybrid level           1/kg
#> 624                                   17 hybrid level           1/kg
#> 625                                   18 hybrid level           1/kg
#> 626                                   19 hybrid level           1/kg
#> 627                                    2 hybrid level           1/kg
#> 628                                   20 hybrid level           1/kg
#> 629                                   21 hybrid level           1/kg
#> 630                                   22 hybrid level           1/kg
#> 631                                   23 hybrid level           1/kg
#> 632                                   24 hybrid level           1/kg
#> 633                                   25 hybrid level           1/kg
#> 634                                   26 hybrid level           1/kg
#> 635                                   27 hybrid level           1/kg
#> 636                                   28 hybrid level           1/kg
#> 637                                   29 hybrid level           1/kg
#> 638                                    3 hybrid level           1/kg
#> 639                                   30 hybrid level           1/kg
#> 640                                   31 hybrid level           1/kg
#> 641                                   32 hybrid level           1/kg
#> 642                                   33 hybrid level           1/kg
#> 643                                   34 hybrid level           1/kg
#> 644                                   35 hybrid level           1/kg
#> 645                                   36 hybrid level           1/kg
#> 646                                   37 hybrid level           1/kg
#> 647                                   38 hybrid level           1/kg
#> 648                                   39 hybrid level           1/kg
#> 649                                    4 hybrid level           1/kg
#> 650                                   40 hybrid level           1/kg
#> 651                                   41 hybrid level           1/kg
#> 652                                   42 hybrid level           1/kg
#> 653                                   43 hybrid level           1/kg
#> 654                                   44 hybrid level           1/kg
#> 655                                   45 hybrid level           1/kg
#> 656                                   46 hybrid level           1/kg
#> 657                                   47 hybrid level           1/kg
#> 658                                   48 hybrid level           1/kg
#> 659                                   49 hybrid level           1/kg
#> 660                                    5 hybrid level           1/kg
#> 661                                   50 hybrid level           1/kg
#> 662                                    6 hybrid level           1/kg
#> 663                                    7 hybrid level           1/kg
#> 664                                    8 hybrid level           1/kg
#> 665                                    9 hybrid level           1/kg
#> 666                                    1 hybrid level           1/kg
#> 667                                   10 hybrid level           1/kg
#> 668                                   11 hybrid level           1/kg
#> 669                                   12 hybrid level           1/kg
#> 670                                   13 hybrid level           1/kg
#> 671                                   14 hybrid level           1/kg
#> 672                                   15 hybrid level           1/kg
#> 673                                   16 hybrid level           1/kg
#> 674                                   17 hybrid level           1/kg
#> 675                                   18 hybrid level           1/kg
#> 676                                   19 hybrid level           1/kg
#> 677                                    2 hybrid level           1/kg
#> 678                                   20 hybrid level           1/kg
#> 679                                   21 hybrid level           1/kg
#> 680                                   22 hybrid level           1/kg
#> 681                                   23 hybrid level           1/kg
#> 682                                   24 hybrid level           1/kg
#> 683                                   25 hybrid level           1/kg
#> 684                                   26 hybrid level           1/kg
#> 685                                   27 hybrid level           1/kg
#> 686                                   28 hybrid level           1/kg
#> 687                                   29 hybrid level           1/kg
#> 688                                    3 hybrid level           1/kg
#> 689                                   30 hybrid level           1/kg
#> 690                                   31 hybrid level           1/kg
#> 691                                   32 hybrid level           1/kg
#> 692                                   33 hybrid level           1/kg
#> 693                                   34 hybrid level           1/kg
#> 694                                   35 hybrid level           1/kg
#> 695                                   36 hybrid level           1/kg
#> 696                                   37 hybrid level           1/kg
#> 697                                   38 hybrid level           1/kg
#> 698                                   39 hybrid level           1/kg
#> 699                                    4 hybrid level           1/kg
#> 700                                   40 hybrid level           1/kg
#> 701                                   41 hybrid level           1/kg
#> 702                                   42 hybrid level           1/kg
#> 703                                   43 hybrid level           1/kg
#> 704                                   44 hybrid level           1/kg
#> 705                                   45 hybrid level           1/kg
#> 706                                   46 hybrid level           1/kg
#> 707                                   47 hybrid level           1/kg
#> 708                                   48 hybrid level           1/kg
#> 709                                   49 hybrid level           1/kg
#> 710                                    5 hybrid level           1/kg
#> 711                                   50 hybrid level           1/kg
#> 712                                    6 hybrid level           1/kg
#> 713                                    7 hybrid level           1/kg
#> 714                                    8 hybrid level           1/kg
#> 715                                    9 hybrid level           1/kg
#> 716                             255-0 mb above ground             Pa
#> 717                                    1 hybrid level     10^-6g/m^3
#> 718                                   10 hybrid level     10^-6g/m^3
#> 719                                   11 hybrid level     10^-6g/m^3
#> 720                                   12 hybrid level     10^-6g/m^3
#> 721                                   13 hybrid level     10^-6g/m^3
#> 722                                   14 hybrid level     10^-6g/m^3
#> 723                                   15 hybrid level     10^-6g/m^3
#> 724                                   16 hybrid level     10^-6g/m^3
#> 725                                   17 hybrid level     10^-6g/m^3
#> 726                                   18 hybrid level     10^-6g/m^3
#> 727                                   19 hybrid level     10^-6g/m^3
#> 728                                    2 hybrid level     10^-6g/m^3
#> 729                                   20 hybrid level     10^-6g/m^3
#> 730                                   21 hybrid level     10^-6g/m^3
#> 731                                   22 hybrid level     10^-6g/m^3
#> 732                                   23 hybrid level     10^-6g/m^3
#> 733                                   24 hybrid level     10^-6g/m^3
#> 734                                   25 hybrid level     10^-6g/m^3
#> 735                                   26 hybrid level     10^-6g/m^3
#> 736                                   27 hybrid level     10^-6g/m^3
#> 737                                   28 hybrid level     10^-6g/m^3
#> 738                                   29 hybrid level     10^-6g/m^3
#> 739                                    3 hybrid level     10^-6g/m^3
#> 740                                   30 hybrid level     10^-6g/m^3
#> 741                                   31 hybrid level     10^-6g/m^3
#> 742                                   32 hybrid level     10^-6g/m^3
#> 743                                   33 hybrid level     10^-6g/m^3
#> 744                                   34 hybrid level     10^-6g/m^3
#> 745                                   35 hybrid level     10^-6g/m^3
#> 746                                   36 hybrid level     10^-6g/m^3
#> 747                                   37 hybrid level     10^-6g/m^3
#> 748                                   38 hybrid level     10^-6g/m^3
#> 749                                   39 hybrid level     10^-6g/m^3
#> 750                                    4 hybrid level     10^-6g/m^3
#> 751                                   40 hybrid level     10^-6g/m^3
#> 752                                   41 hybrid level     10^-6g/m^3
#> 753                                   42 hybrid level     10^-6g/m^3
#> 754                                   43 hybrid level     10^-6g/m^3
#> 755                                   44 hybrid level     10^-6g/m^3
#> 756                                   45 hybrid level     10^-6g/m^3
#> 757                                   46 hybrid level     10^-6g/m^3
#> 758                                   47 hybrid level     10^-6g/m^3
#> 759                                   48 hybrid level     10^-6g/m^3
#> 760                                   49 hybrid level     10^-6g/m^3
#> 761                                    5 hybrid level     10^-6g/m^3
#> 762                                   50 hybrid level     10^-6g/m^3
#> 763                                    6 hybrid level     10^-6g/m^3
#> 764                                    7 hybrid level     10^-6g/m^3
#> 765                                    8 hybrid level     10^-6g/m^3
#> 766                                    9 hybrid level     10^-6g/m^3
#> 767                                    1 hybrid level     10^-6g/m^3
#> 768                                   10 hybrid level     10^-6g/m^3
#> 769                                   11 hybrid level     10^-6g/m^3
#> 770                                   12 hybrid level     10^-6g/m^3
#> 771                                   13 hybrid level     10^-6g/m^3
#> 772                                   14 hybrid level     10^-6g/m^3
#> 773                                   15 hybrid level     10^-6g/m^3
#> 774                                   16 hybrid level     10^-6g/m^3
#> 775                                   17 hybrid level     10^-6g/m^3
#> 776                                   18 hybrid level     10^-6g/m^3
#> 777                                   19 hybrid level     10^-6g/m^3
#> 778                                    2 hybrid level     10^-6g/m^3
#> 779                                   20 hybrid level     10^-6g/m^3
#> 780                                   21 hybrid level     10^-6g/m^3
#> 781                                   22 hybrid level     10^-6g/m^3
#> 782                                   23 hybrid level     10^-6g/m^3
#> 783                                   24 hybrid level     10^-6g/m^3
#> 784                                   25 hybrid level     10^-6g/m^3
#> 785                                   26 hybrid level     10^-6g/m^3
#> 786                                   27 hybrid level     10^-6g/m^3
#> 787                                   28 hybrid level     10^-6g/m^3
#> 788                                   29 hybrid level     10^-6g/m^3
#> 789                                    3 hybrid level     10^-6g/m^3
#> 790                                   30 hybrid level     10^-6g/m^3
#> 791                                   31 hybrid level     10^-6g/m^3
#> 792                                   32 hybrid level     10^-6g/m^3
#> 793                                   33 hybrid level     10^-6g/m^3
#> 794                                   34 hybrid level     10^-6g/m^3
#> 795                                   35 hybrid level     10^-6g/m^3
#> 796                                   36 hybrid level     10^-6g/m^3
#> 797                                   37 hybrid level     10^-6g/m^3
#> 798                                   38 hybrid level     10^-6g/m^3
#> 799                                   39 hybrid level     10^-6g/m^3
#> 800                                    4 hybrid level     10^-6g/m^3
#> 801                                   40 hybrid level     10^-6g/m^3
#> 802                                   41 hybrid level     10^-6g/m^3
#> 803                                   42 hybrid level     10^-6g/m^3
#> 804                                   43 hybrid level     10^-6g/m^3
#> 805                                   44 hybrid level     10^-6g/m^3
#> 806                                   45 hybrid level     10^-6g/m^3
#> 807                                   46 hybrid level     10^-6g/m^3
#> 808                                   47 hybrid level     10^-6g/m^3
#> 809                                   48 hybrid level     10^-6g/m^3
#> 810                                   49 hybrid level     10^-6g/m^3
#> 811                                    5 hybrid level     10^-6g/m^3
#> 812                                   50 hybrid level     10^-6g/m^3
#> 813                                    6 hybrid level     10^-6g/m^3
#> 814                                    7 hybrid level     10^-6g/m^3
#> 815                                    8 hybrid level     10^-6g/m^3
#> 816                                    9 hybrid level     10^-6g/m^3
#> 817                                  2 m above ground              K
#> 818                                           surface       kg/m^2/s
#> 819                                       0C isotherm             Pa
#> 820                                        cloud base             Pa
#> 821                                         cloud top             Pa
#> 822               highest tropospheric freezing level             Pa
#> 823                                    1 hybrid level             Pa
#> 824                                   10 hybrid level             Pa
#> 825                                   11 hybrid level             Pa
#> 826                                   12 hybrid level             Pa
#> 827                                   13 hybrid level             Pa
#> 828                                   14 hybrid level             Pa
#> 829                                   15 hybrid level             Pa
#> 830                                   16 hybrid level             Pa
#> 831                                   17 hybrid level             Pa
#> 832                                   18 hybrid level             Pa
#> 833                                   19 hybrid level             Pa
#> 834                                    2 hybrid level             Pa
#> 835                                   20 hybrid level             Pa
#> 836                                   21 hybrid level             Pa
#> 837                                   22 hybrid level             Pa
#> 838                                   23 hybrid level             Pa
#> 839                                   24 hybrid level             Pa
#> 840                                   25 hybrid level             Pa
#> 841                                   26 hybrid level             Pa
#> 842                                   27 hybrid level             Pa
#> 843                                   28 hybrid level             Pa
#> 844                                   29 hybrid level             Pa
#> 845                                    3 hybrid level             Pa
#> 846                                   30 hybrid level             Pa
#> 847                                   31 hybrid level             Pa
#> 848                                   32 hybrid level             Pa
#> 849                                   33 hybrid level             Pa
#> 850                                   34 hybrid level             Pa
#> 851                                   35 hybrid level             Pa
#> 852                                   36 hybrid level             Pa
#> 853                                   37 hybrid level             Pa
#> 854                                   38 hybrid level             Pa
#> 855                                   39 hybrid level             Pa
#> 856                                    4 hybrid level             Pa
#> 857                                   40 hybrid level             Pa
#> 858                                   41 hybrid level             Pa
#> 859                                   42 hybrid level             Pa
#> 860                                   43 hybrid level             Pa
#> 861                                   44 hybrid level             Pa
#> 862                                   45 hybrid level             Pa
#> 863                                   46 hybrid level             Pa
#> 864                                   47 hybrid level             Pa
#> 865                                   48 hybrid level             Pa
#> 866                                   49 hybrid level             Pa
#> 867                                    5 hybrid level             Pa
#> 868                                   50 hybrid level             Pa
#> 869                                    6 hybrid level             Pa
#> 870                                    7 hybrid level             Pa
#> 871                                    8 hybrid level             Pa
#> 872                                    9 hybrid level             Pa
#> 873                                           surface             Pa
#> 874  entire atmosphere (considered as a single layer)         kg/m^2
#> 875                                 entire atmosphere             dB
#> 876                               1000 m above ground             dB
#> 877                                       263 K level             dB
#> 878                               4000 m above ground             dB
#> 879                             1000-0 m above ground            1/s
#> 880                             2000-0 m above ground            1/s
#> 881                                         cloud top              m
#> 882                                 entire atmosphere              %
#> 883                                       0C isotherm              %
#> 884                                           1000 mb              %
#> 885                                            100 mb              %
#> 886                                         1013.2 mb              %
#> 887                                            125 mb              %
#> 888                                            150 mb              %
#> 889                                            175 mb              %
#> 890                                            200 mb              %
#> 891                                            225 mb              %
#> 892                                            250 mb              %
#> 893                                            275 mb              %
#> 894                                  2 m above ground              %
#> 895                                            300 mb              %
#> 896                                            325 mb              %
#> 897                                            350 mb              %
#> 898                                            375 mb              %
#> 899                                            400 mb              %
#> 900                                            425 mb              %
#> 901                                            450 mb              %
#> 902                                            475 mb              %
#> 903                                            500 mb              %
#> 904                                             50 mb              %
#> 905                                            525 mb              %
#> 906                                            550 mb              %
#> 907                                            575 mb              %
#> 908                                            600 mb              %
#> 909                                            625 mb              %
#> 910                                            650 mb              %
#> 911                                            675 mb              %
#> 912                                            700 mb              %
#> 913                                            725 mb              %
#> 914                                            750 mb              %
#> 915                                             75 mb              %
#> 916                                            775 mb              %
#> 917                                            800 mb              %
#> 918                                            825 mb              %
#> 919                                            850 mb              %
#> 920                                            875 mb              %
#> 921                                            900 mb              %
#> 922                                            925 mb              %
#> 923                                            950 mb              %
#> 924                                            975 mb              %
#> 925               highest tropospheric freezing level              %
#> 926                                           1000 mb          kg/kg
#> 927                                            100 mb          kg/kg
#> 928                                         1013.2 mb          kg/kg
#> 929                                            125 mb          kg/kg
#> 930                                            150 mb          kg/kg
#> 931                                            175 mb          kg/kg
#> 932                                            200 mb          kg/kg
#> 933                                            225 mb          kg/kg
#> 934                                            250 mb          kg/kg
#> 935                                            275 mb          kg/kg
#> 936                                            300 mb          kg/kg
#> 937                                            325 mb          kg/kg
#> 938                                            350 mb          kg/kg
#> 939                                            375 mb          kg/kg
#> 940                                            400 mb          kg/kg
#> 941                                            425 mb          kg/kg
#> 942                                            450 mb          kg/kg
#> 943                                            475 mb          kg/kg
#> 944                                            500 mb          kg/kg
#> 945                                             50 mb          kg/kg
#> 946                                            525 mb          kg/kg
#> 947                                            550 mb          kg/kg
#> 948                                            575 mb          kg/kg
#> 949                                            600 mb          kg/kg
#> 950                                            625 mb          kg/kg
#> 951                                            650 mb          kg/kg
#> 952                                            675 mb          kg/kg
#> 953                                            700 mb          kg/kg
#> 954                                            725 mb          kg/kg
#> 955                                            750 mb          kg/kg
#> 956                                             75 mb          kg/kg
#> 957                                            775 mb          kg/kg
#> 958                                            800 mb          kg/kg
#> 959                                            825 mb          kg/kg
#> 960                                            850 mb          kg/kg
#> 961                                            875 mb          kg/kg
#> 962                                            900 mb          kg/kg
#> 963                                            925 mb          kg/kg
#> 964                                            950 mb          kg/kg
#> 965                                            975 mb          kg/kg
#> 966                                    1 hybrid level          kg/kg
#> 967                                   10 hybrid level          kg/kg
#> 968                                   11 hybrid level          kg/kg
#> 969                                   12 hybrid level          kg/kg
#> 970                                   13 hybrid level          kg/kg
#> 971                                   14 hybrid level          kg/kg
#> 972                                   15 hybrid level          kg/kg
#> 973                                   16 hybrid level          kg/kg
#> 974                                   17 hybrid level          kg/kg
#> 975                                   18 hybrid level          kg/kg
#> 976                                   19 hybrid level          kg/kg
#> 977                                    2 hybrid level          kg/kg
#> 978                                   20 hybrid level          kg/kg
#> 979                                   21 hybrid level          kg/kg
#> 980                                   22 hybrid level          kg/kg
#> 981                                   23 hybrid level          kg/kg
#> 982                                   24 hybrid level          kg/kg
#> 983                                   25 hybrid level          kg/kg
#> 984                                   26 hybrid level          kg/kg
#> 985                                   27 hybrid level          kg/kg
#> 986                                   28 hybrid level          kg/kg
#> 987                                   29 hybrid level          kg/kg
#> 988                                    3 hybrid level          kg/kg
#> 989                                   30 hybrid level          kg/kg
#> 990                                   31 hybrid level          kg/kg
#> 991                                   32 hybrid level          kg/kg
#> 992                                   33 hybrid level          kg/kg
#> 993                                   34 hybrid level          kg/kg
#> 994                                   35 hybrid level          kg/kg
#> 995                                   36 hybrid level          kg/kg
#> 996                                   37 hybrid level          kg/kg
#> 997                                   38 hybrid level          kg/kg
#> 998                                   39 hybrid level          kg/kg
#> 999                                    4 hybrid level          kg/kg
#> 1000                                  40 hybrid level          kg/kg
#> 1001                                  41 hybrid level          kg/kg
#> 1002                                  42 hybrid level          kg/kg
#> 1003                                  43 hybrid level          kg/kg
#> 1004                                  44 hybrid level          kg/kg
#> 1005                                  45 hybrid level          kg/kg
#> 1006                                  46 hybrid level          kg/kg
#> 1007                                  47 hybrid level          kg/kg
#> 1008                                  48 hybrid level          kg/kg
#> 1009                                  49 hybrid level          kg/kg
#> 1010                                   5 hybrid level          kg/kg
#> 1011                                  50 hybrid level          kg/kg
#> 1012                                   6 hybrid level          kg/kg
#> 1013                                   7 hybrid level          kg/kg
#> 1014                                   8 hybrid level          kg/kg
#> 1015                                   9 hybrid level          kg/kg
#> 1016                                top of atmosphere              K
#> 1017                                top of atmosphere              K
#> 1018                                top of atmosphere              K
#> 1019                                top of atmosphere              K
#> 1020                                          surface              m
#> 1021                                          surface          W/m^2
#> 1022                                          1000 mb          kg/kg
#> 1023                                           100 mb          kg/kg
#> 1024                                        1013.2 mb          kg/kg
#> 1025                                           125 mb          kg/kg
#> 1026                                           150 mb          kg/kg
#> 1027                                           175 mb          kg/kg
#> 1028                                           200 mb          kg/kg
#> 1029                                           225 mb          kg/kg
#> 1030                                           250 mb          kg/kg
#> 1031                                           275 mb          kg/kg
#> 1032                                           300 mb          kg/kg
#> 1033                                           325 mb          kg/kg
#> 1034                                           350 mb          kg/kg
#> 1035                                           375 mb          kg/kg
#> 1036                                           400 mb          kg/kg
#> 1037                                           425 mb          kg/kg
#> 1038                                           450 mb          kg/kg
#> 1039                                           475 mb          kg/kg
#> 1040                                           500 mb          kg/kg
#> 1041                                            50 mb          kg/kg
#> 1042                                           525 mb          kg/kg
#> 1043                                           550 mb          kg/kg
#> 1044                                           575 mb          kg/kg
#> 1045                                           600 mb          kg/kg
#> 1046                                           625 mb          kg/kg
#> 1047                                           650 mb          kg/kg
#> 1048                                           675 mb          kg/kg
#> 1049                                           700 mb          kg/kg
#> 1050                                           725 mb          kg/kg
#> 1051                                           750 mb          kg/kg
#> 1052                                            75 mb          kg/kg
#> 1053                                           775 mb          kg/kg
#> 1054                                           800 mb          kg/kg
#> 1055                                           825 mb          kg/kg
#> 1056                                           850 mb          kg/kg
#> 1057                                           875 mb          kg/kg
#> 1058                                           900 mb          kg/kg
#> 1059                                           925 mb          kg/kg
#> 1060                                           950 mb          kg/kg
#> 1061                                           975 mb          kg/kg
#> 1062                                   1 hybrid level          kg/kg
#> 1063                                  10 hybrid level          kg/kg
#> 1064                                  11 hybrid level          kg/kg
#> 1065                                  12 hybrid level          kg/kg
#> 1066                                  13 hybrid level          kg/kg
#> 1067                                  14 hybrid level          kg/kg
#> 1068                                  15 hybrid level          kg/kg
#> 1069                                  16 hybrid level          kg/kg
#> 1070                                  17 hybrid level          kg/kg
#> 1071                                  18 hybrid level          kg/kg
#> 1072                                  19 hybrid level          kg/kg
#> 1073                                   2 hybrid level          kg/kg
#> 1074                                  20 hybrid level          kg/kg
#> 1075                                  21 hybrid level          kg/kg
#> 1076                                  22 hybrid level          kg/kg
#> 1077                                  23 hybrid level          kg/kg
#> 1078                                  24 hybrid level          kg/kg
#> 1079                                  25 hybrid level          kg/kg
#> 1080                                  26 hybrid level          kg/kg
#> 1081                                  27 hybrid level          kg/kg
#> 1082                                  28 hybrid level          kg/kg
#> 1083                                  29 hybrid level          kg/kg
#> 1084                                   3 hybrid level          kg/kg
#> 1085                                  30 hybrid level          kg/kg
#> 1086                                  31 hybrid level          kg/kg
#> 1087                                  32 hybrid level          kg/kg
#> 1088                                  33 hybrid level          kg/kg
#> 1089                                  34 hybrid level          kg/kg
#> 1090                                  35 hybrid level          kg/kg
#> 1091                                  36 hybrid level          kg/kg
#> 1092                                  37 hybrid level          kg/kg
#> 1093                                  38 hybrid level          kg/kg
#> 1094                                  39 hybrid level          kg/kg
#> 1095                                   4 hybrid level          kg/kg
#> 1096                                  40 hybrid level          kg/kg
#> 1097                                  41 hybrid level          kg/kg
#> 1098                                  42 hybrid level          kg/kg
#> 1099                                  43 hybrid level          kg/kg
#> 1100                                  44 hybrid level          kg/kg
#> 1101                                  45 hybrid level          kg/kg
#> 1102                                  46 hybrid level          kg/kg
#> 1103                                  47 hybrid level          kg/kg
#> 1104                                  48 hybrid level          kg/kg
#> 1105                                  49 hybrid level          kg/kg
#> 1106                                   5 hybrid level          kg/kg
#> 1107                                  50 hybrid level          kg/kg
#> 1108                                   6 hybrid level          kg/kg
#> 1109                                   7 hybrid level          kg/kg
#> 1110                                   8 hybrid level          kg/kg
#> 1111                                   9 hybrid level          kg/kg
#> 1112                                          surface              m
#> 1113                                          surface              %
#> 1114                         0.01-0.01 m below ground       Fraction
#> 1115                         0.04-0.04 m below ground       Fraction
#> 1116                           0.1-0.1 m below ground       Fraction
#> 1117                           0.3-0.3 m below ground       Fraction
#> 1118                           0.6-0.6 m below ground       Fraction
#> 1119                               0-0 m below ground       Fraction
#> 1120                           1.6-1.6 m below ground       Fraction
#> 1121                               1-1 m below ground       Fraction
#> 1122                               3-3 m below ground       Fraction
#> 1123                                          1000 mb          kg/kg
#> 1124                                           100 mb          kg/kg
#> 1125                                        1013.2 mb          kg/kg
#> 1126                                           125 mb          kg/kg
#> 1127                                           150 mb          kg/kg
#> 1128                                           175 mb          kg/kg
#> 1129                                           200 mb          kg/kg
#> 1130                                           225 mb          kg/kg
#> 1131                                           250 mb          kg/kg
#> 1132                                           275 mb          kg/kg
#> 1133                                 2 m above ground          kg/kg
#> 1134                                           300 mb          kg/kg
#> 1135                                           325 mb          kg/kg
#> 1136                                           350 mb          kg/kg
#> 1137                                           375 mb          kg/kg
#> 1138                                           400 mb          kg/kg
#> 1139                                           425 mb          kg/kg
#> 1140                                           450 mb          kg/kg
#> 1141                                           475 mb          kg/kg
#> 1142                                           500 mb          kg/kg
#> 1143                                            50 mb          kg/kg
#> 1144                                           525 mb          kg/kg
#> 1145                                           550 mb          kg/kg
#> 1146                                           575 mb          kg/kg
#> 1147                                           600 mb          kg/kg
#> 1148                                           625 mb          kg/kg
#> 1149                                           650 mb          kg/kg
#> 1150                                           675 mb          kg/kg
#> 1151                                           700 mb          kg/kg
#> 1152                                           725 mb          kg/kg
#> 1153                                           750 mb          kg/kg
#> 1154                                            75 mb          kg/kg
#> 1155                                           775 mb          kg/kg
#> 1156                                           800 mb          kg/kg
#> 1157                                           825 mb          kg/kg
#> 1158                                           850 mb          kg/kg
#> 1159                                           875 mb          kg/kg
#> 1160                                           900 mb          kg/kg
#> 1161                                           925 mb          kg/kg
#> 1162                                           950 mb          kg/kg
#> 1163                                           975 mb          kg/kg
#> 1164                                   1 hybrid level          kg/kg
#> 1165                                  10 hybrid level          kg/kg
#> 1166                                  11 hybrid level          kg/kg
#> 1167                                  12 hybrid level          kg/kg
#> 1168                                  13 hybrid level          kg/kg
#> 1169                                  14 hybrid level          kg/kg
#> 1170                                  15 hybrid level          kg/kg
#> 1171                                  16 hybrid level          kg/kg
#> 1172                                  17 hybrid level          kg/kg
#> 1173                                  18 hybrid level          kg/kg
#> 1174                                  19 hybrid level          kg/kg
#> 1175                                   2 hybrid level          kg/kg
#> 1176                                  20 hybrid level          kg/kg
#> 1177                                  21 hybrid level          kg/kg
#> 1178                                  22 hybrid level          kg/kg
#> 1179                                  23 hybrid level          kg/kg
#> 1180                                  24 hybrid level          kg/kg
#> 1181                                  25 hybrid level          kg/kg
#> 1182                                  26 hybrid level          kg/kg
#> 1183                                  27 hybrid level          kg/kg
#> 1184                                  28 hybrid level          kg/kg
#> 1185                                  29 hybrid level          kg/kg
#> 1186                                   3 hybrid level          kg/kg
#> 1187                                  30 hybrid level          kg/kg
#> 1188                                  31 hybrid level          kg/kg
#> 1189                                  32 hybrid level          kg/kg
#> 1190                                  33 hybrid level          kg/kg
#> 1191                                  34 hybrid level          kg/kg
#> 1192                                  35 hybrid level          kg/kg
#> 1193                                  36 hybrid level          kg/kg
#> 1194                                  37 hybrid level          kg/kg
#> 1195                                  38 hybrid level          kg/kg
#> 1196                                  39 hybrid level          kg/kg
#> 1197                                   4 hybrid level          kg/kg
#> 1198                                  40 hybrid level          kg/kg
#> 1199                                  41 hybrid level          kg/kg
#> 1200                                  42 hybrid level          kg/kg
#> 1201                                  43 hybrid level          kg/kg
#> 1202                                  44 hybrid level          kg/kg
#> 1203                                  45 hybrid level          kg/kg
#> 1204                                  46 hybrid level          kg/kg
#> 1205                                  47 hybrid level          kg/kg
#> 1206                                  48 hybrid level          kg/kg
#> 1207                                  49 hybrid level          kg/kg
#> 1208                                   5 hybrid level          kg/kg
#> 1209                                  50 hybrid level          kg/kg
#> 1210                                   6 hybrid level          kg/kg
#> 1211                                   7 hybrid level          kg/kg
#> 1212                                   8 hybrid level          kg/kg
#> 1213                                   9 hybrid level          kg/kg
#> 1214                                   1 hybrid level           1/kg
#> 1215                                  10 hybrid level           1/kg
#> 1216                                  11 hybrid level           1/kg
#> 1217                                  12 hybrid level           1/kg
#> 1218                                  13 hybrid level           1/kg
#> 1219                                  14 hybrid level           1/kg
#> 1220                                  15 hybrid level           1/kg
#> 1221                                  16 hybrid level           1/kg
#> 1222                                  17 hybrid level           1/kg
#> 1223                                  18 hybrid level           1/kg
#> 1224                                  19 hybrid level           1/kg
#> 1225                                   2 hybrid level           1/kg
#> 1226                                  20 hybrid level           1/kg
#> 1227                                  21 hybrid level           1/kg
#> 1228                                  22 hybrid level           1/kg
#> 1229                                  23 hybrid level           1/kg
#> 1230                                  24 hybrid level           1/kg
#> 1231                                  25 hybrid level           1/kg
#> 1232                                  26 hybrid level           1/kg
#> 1233                                  27 hybrid level           1/kg
#> 1234                                  28 hybrid level           1/kg
#> 1235                                  29 hybrid level           1/kg
#> 1236                                   3 hybrid level           1/kg
#> 1237                                  30 hybrid level           1/kg
#> 1238                                  31 hybrid level           1/kg
#> 1239                                  32 hybrid level           1/kg
#> 1240                                  33 hybrid level           1/kg
#> 1241                                  34 hybrid level           1/kg
#> 1242                                  35 hybrid level           1/kg
#> 1243                                  36 hybrid level           1/kg
#> 1244                                  37 hybrid level           1/kg
#> 1245                                  38 hybrid level           1/kg
#> 1246                                  39 hybrid level           1/kg
#> 1247                                   4 hybrid level           1/kg
#> 1248                                  40 hybrid level           1/kg
#> 1249                                  41 hybrid level           1/kg
#> 1250                                  42 hybrid level           1/kg
#> 1251                                  43 hybrid level           1/kg
#> 1252                                  44 hybrid level           1/kg
#> 1253                                  45 hybrid level           1/kg
#> 1254                                  46 hybrid level           1/kg
#> 1255                                  47 hybrid level           1/kg
#> 1256                                  48 hybrid level           1/kg
#> 1257                                  49 hybrid level           1/kg
#> 1258                                   5 hybrid level           1/kg
#> 1259                                  50 hybrid level           1/kg
#> 1260                                   6 hybrid level           1/kg
#> 1261                                   7 hybrid level           1/kg
#> 1262                                   8 hybrid level           1/kg
#> 1263                                   9 hybrid level           1/kg
#> 1264                                          surface         kg/m^2
#> 1265                       boundary layer cloud layer              %
#> 1266                                entire atmosphere              %
#> 1267 entire atmosphere (considered as a single layer)         kg/m^2
#> 1268                                   1 hybrid level           J/kg
#> 1269                                  10 hybrid level           J/kg
#> 1270                                  11 hybrid level           J/kg
#> 1271                                  12 hybrid level           J/kg
#> 1272                                  13 hybrid level           J/kg
#> 1273                                  14 hybrid level           J/kg
#> 1274                                  15 hybrid level           J/kg
#> 1275                                  16 hybrid level           J/kg
#> 1276                                  17 hybrid level           J/kg
#> 1277                                  18 hybrid level           J/kg
#> 1278                                  19 hybrid level           J/kg
#> 1279                                   2 hybrid level           J/kg
#> 1280                                  20 hybrid level           J/kg
#> 1281                                  21 hybrid level           J/kg
#> 1282                                  22 hybrid level           J/kg
#> 1283                                  23 hybrid level           J/kg
#> 1284                                  24 hybrid level           J/kg
#> 1285                                  25 hybrid level           J/kg
#> 1286                                  26 hybrid level           J/kg
#> 1287                                  27 hybrid level           J/kg
#> 1288                                  28 hybrid level           J/kg
#> 1289                                  29 hybrid level           J/kg
#> 1290                                   3 hybrid level           J/kg
#> 1291                                  30 hybrid level           J/kg
#> 1292                                  31 hybrid level           J/kg
#> 1293                                  32 hybrid level           J/kg
#> 1294                                  33 hybrid level           J/kg
#> 1295                                  34 hybrid level           J/kg
#> 1296                                  35 hybrid level           J/kg
#> 1297                                  36 hybrid level           J/kg
#> 1298                                  37 hybrid level           J/kg
#> 1299                                  38 hybrid level           J/kg
#> 1300                                  39 hybrid level           J/kg
#> 1301                                   4 hybrid level           J/kg
#> 1302                                  40 hybrid level           J/kg
#> 1303                                  41 hybrid level           J/kg
#> 1304                                  42 hybrid level           J/kg
#> 1305                                  43 hybrid level           J/kg
#> 1306                                  44 hybrid level           J/kg
#> 1307                                  45 hybrid level           J/kg
#> 1308                                  46 hybrid level           J/kg
#> 1309                                  47 hybrid level           J/kg
#> 1310                                  48 hybrid level           J/kg
#> 1311                                  49 hybrid level           J/kg
#> 1312                                   5 hybrid level           J/kg
#> 1313                                  50 hybrid level           J/kg
#> 1314                                   6 hybrid level           J/kg
#> 1315                                   7 hybrid level           J/kg
#> 1316                                   8 hybrid level           J/kg
#> 1317                                   9 hybrid level           J/kg
#> 1318                                          1000 mb              K
#> 1319                                           100 mb              K
#> 1320                                        1013.2 mb              K
#> 1321                                           125 mb              K
#> 1322                                           150 mb              K
#> 1323                                           175 mb              K
#> 1324                                           200 mb              K
#> 1325                                           225 mb              K
#> 1326                                           250 mb              K
#> 1327                                           275 mb              K
#> 1328                                 2 m above ground              K
#> 1329                                           300 mb              K
#> 1330                                           325 mb              K
#> 1331                                           350 mb              K
#> 1332                                           375 mb              K
#> 1333                                           400 mb              K
#> 1334                                           425 mb              K
#> 1335                                           450 mb              K
#> 1336                                           475 mb              K
#> 1337                                           500 mb              K
#> 1338                                            50 mb              K
#> 1339                                           525 mb              K
#> 1340                                           550 mb              K
#> 1341                                           575 mb              K
#> 1342                                           600 mb              K
#> 1343                                           625 mb              K
#> 1344                                           650 mb              K
#> 1345                                           675 mb              K
#> 1346                                           700 mb              K
#> 1347                                           725 mb              K
#> 1348                                           750 mb              K
#> 1349                                            75 mb              K
#> 1350                                           775 mb              K
#> 1351                                           800 mb              K
#> 1352                                           825 mb              K
#> 1353                                           850 mb              K
#> 1354                                           875 mb              K
#> 1355                                           900 mb              K
#> 1356                                           925 mb              K
#> 1357                                           950 mb              K
#> 1358                                           975 mb              K
#> 1359                                   1 hybrid level              K
#> 1360                                  10 hybrid level              K
#> 1361                                  11 hybrid level              K
#> 1362                                  12 hybrid level              K
#> 1363                                  13 hybrid level              K
#> 1364                                  14 hybrid level              K
#> 1365                                  15 hybrid level              K
#> 1366                                  16 hybrid level              K
#> 1367                                  17 hybrid level              K
#> 1368                                  18 hybrid level              K
#> 1369                                  19 hybrid level              K
#> 1370                                   2 hybrid level              K
#> 1371                                  20 hybrid level              K
#> 1372                                  21 hybrid level              K
#> 1373                                  22 hybrid level              K
#> 1374                                  23 hybrid level              K
#> 1375                                  24 hybrid level              K
#> 1376                                  25 hybrid level              K
#> 1377                                  26 hybrid level              K
#> 1378                                  27 hybrid level              K
#> 1379                                  28 hybrid level              K
#> 1380                                  29 hybrid level              K
#> 1381                                   3 hybrid level              K
#> 1382                                  30 hybrid level              K
#> 1383                                  31 hybrid level              K
#> 1384                                  32 hybrid level              K
#> 1385                                  33 hybrid level              K
#> 1386                                  34 hybrid level              K
#> 1387                                  35 hybrid level              K
#> 1388                                  36 hybrid level              K
#> 1389                                  37 hybrid level              K
#> 1390                                  38 hybrid level              K
#> 1391                                  39 hybrid level              K
#> 1392                                   4 hybrid level              K
#> 1393                                  40 hybrid level              K
#> 1394                                  41 hybrid level              K
#> 1395                                  42 hybrid level              K
#> 1396                                  43 hybrid level              K
#> 1397                                  44 hybrid level              K
#> 1398                                  45 hybrid level              K
#> 1399                                  46 hybrid level              K
#> 1400                                  47 hybrid level              K
#> 1401                                  48 hybrid level              K
#> 1402                                  49 hybrid level              K
#> 1403                                   5 hybrid level              K
#> 1404                                  50 hybrid level              K
#> 1405                                   6 hybrid level              K
#> 1406                                   7 hybrid level              K
#> 1407                                   8 hybrid level              K
#> 1408                                   9 hybrid level              K
#> 1409                                          surface              K
#> 1410                         0.01-0.01 m below ground              K
#> 1411                         0.04-0.04 m below ground              K
#> 1412                           0.1-0.1 m below ground              K
#> 1413                           0.3-0.3 m below ground              K
#> 1414                           0.6-0.6 m below ground              K
#> 1415                               0-0 m below ground              K
#> 1416                           1.6-1.6 m below ground              K
#> 1417                               1-1 m below ground              K
#> 1418                               3-3 m below ground              K
#> 1419                                          1000 mb            m/s
#> 1420                                           100 mb            m/s
#> 1421                                        1013.2 mb            m/s
#> 1422                                10 m above ground            m/s
#> 1423                                           125 mb            m/s
#> 1424                                           150 mb            m/s
#> 1425                                           175 mb            m/s
#> 1426                                           200 mb            m/s
#> 1427                                           225 mb            m/s
#> 1428                                           250 mb            m/s
#> 1429                                           275 mb            m/s
#> 1430                                           300 mb            m/s
#> 1431                                           325 mb            m/s
#> 1432                                           350 mb            m/s
#> 1433                                           375 mb            m/s
#> 1434                                           400 mb            m/s
#> 1435                                           425 mb            m/s
#> 1436                                           450 mb            m/s
#> 1437                                           475 mb            m/s
#> 1438                                           500 mb            m/s
#> 1439                                            50 mb            m/s
#> 1440                                           525 mb            m/s
#> 1441                                           550 mb            m/s
#> 1442                                           575 mb            m/s
#> 1443                                           600 mb            m/s
#> 1444                                           625 mb            m/s
#> 1445                                           650 mb            m/s
#> 1446                                           675 mb            m/s
#> 1447                                           700 mb            m/s
#> 1448                                           725 mb            m/s
#> 1449                                           750 mb            m/s
#> 1450                                            75 mb            m/s
#> 1451                                           775 mb            m/s
#> 1452                                           800 mb            m/s
#> 1453                                80 m above ground            m/s
#> 1454                                           825 mb            m/s
#> 1455                                           850 mb            m/s
#> 1456                                           875 mb            m/s
#> 1457                                           900 mb            m/s
#> 1458                                           925 mb            m/s
#> 1459                                           950 mb            m/s
#> 1460                                           975 mb            m/s
#> 1461                                   1 hybrid level            m/s
#> 1462                                  10 hybrid level            m/s
#> 1463                                  11 hybrid level            m/s
#> 1464                                  12 hybrid level            m/s
#> 1465                                  13 hybrid level            m/s
#> 1466                                  14 hybrid level            m/s
#> 1467                                  15 hybrid level            m/s
#> 1468                                  16 hybrid level            m/s
#> 1469                                  17 hybrid level            m/s
#> 1470                                  18 hybrid level            m/s
#> 1471                                  19 hybrid level            m/s
#> 1472                                   2 hybrid level            m/s
#> 1473                                  20 hybrid level            m/s
#> 1474                                  21 hybrid level            m/s
#> 1475                                  22 hybrid level            m/s
#> 1476                                  23 hybrid level            m/s
#> 1477                                  24 hybrid level            m/s
#> 1478                                  25 hybrid level            m/s
#> 1479                                  26 hybrid level            m/s
#> 1480                                  27 hybrid level            m/s
#> 1481                                  28 hybrid level            m/s
#> 1482                                  29 hybrid level            m/s
#> 1483                                   3 hybrid level            m/s
#> 1484                                  30 hybrid level            m/s
#> 1485                                  31 hybrid level            m/s
#> 1486                                  32 hybrid level            m/s
#> 1487                                  33 hybrid level            m/s
#> 1488                                  34 hybrid level            m/s
#> 1489                                  35 hybrid level            m/s
#> 1490                                  36 hybrid level            m/s
#> 1491                                  37 hybrid level            m/s
#> 1492                                  38 hybrid level            m/s
#> 1493                                  39 hybrid level            m/s
#> 1494                                   4 hybrid level            m/s
#> 1495                                  40 hybrid level            m/s
#> 1496                                  41 hybrid level            m/s
#> 1497                                  42 hybrid level            m/s
#> 1498                                  43 hybrid level            m/s
#> 1499                                  44 hybrid level            m/s
#> 1500                                  45 hybrid level            m/s
#> 1501                                  46 hybrid level            m/s
#> 1502                                  47 hybrid level            m/s
#> 1503                                  48 hybrid level            m/s
#> 1504                                  49 hybrid level            m/s
#> 1505                                   5 hybrid level            m/s
#> 1506                                  50 hybrid level            m/s
#> 1507                                   6 hybrid level            m/s
#> 1508                                   7 hybrid level            m/s
#> 1509                                   8 hybrid level            m/s
#> 1510                                   9 hybrid level            m/s
#> 1511                                top of atmosphere          W/m^2
#> 1512                                          surface          W/m^2
#> 1513                         5000-2000 m above ground        m^2/s^2
#> 1514                            0-6000 m above ground            m/s
#> 1515                                top of atmosphere          W/m^2
#> 1516                                          surface          W/m^2
#> 1517                                          surface          W/m^2
#> 1518                                          surface          W/m^2
#> 1519                                          surface              %
#> 1520                                          1000 mb            m/s
#> 1521                                           100 mb            m/s
#> 1522                                        1013.2 mb            m/s
#> 1523                                10 m above ground            m/s
#> 1524                                           125 mb            m/s
#> 1525                                           150 mb            m/s
#> 1526                                           175 mb            m/s
#> 1527                                           200 mb            m/s
#> 1528                                           225 mb            m/s
#> 1529                                           250 mb            m/s
#> 1530                                           275 mb            m/s
#> 1531                                           300 mb            m/s
#> 1532                                           325 mb            m/s
#> 1533                                           350 mb            m/s
#> 1534                                           375 mb            m/s
#> 1535                                           400 mb            m/s
#> 1536                                           425 mb            m/s
#> 1537                                           450 mb            m/s
#> 1538                                           475 mb            m/s
#> 1539                                           500 mb            m/s
#> 1540                                            50 mb            m/s
#> 1541                                           525 mb            m/s
#> 1542                                           550 mb            m/s
#> 1543                                           575 mb            m/s
#> 1544                                           600 mb            m/s
#> 1545                                           625 mb            m/s
#> 1546                                           650 mb            m/s
#> 1547                                           675 mb            m/s
#> 1548                                           700 mb            m/s
#> 1549                                           725 mb            m/s
#> 1550                                           750 mb            m/s
#> 1551                                            75 mb            m/s
#> 1552                                           775 mb            m/s
#> 1553                                           800 mb            m/s
#> 1554                                80 m above ground            m/s
#> 1555                                           825 mb            m/s
#> 1556                                           850 mb            m/s
#> 1557                                           875 mb            m/s
#> 1558                                           900 mb            m/s
#> 1559                                           925 mb            m/s
#> 1560                                           950 mb            m/s
#> 1561                                           975 mb            m/s
#> 1562                                   1 hybrid level            m/s
#> 1563                                  10 hybrid level            m/s
#> 1564                                  11 hybrid level            m/s
#> 1565                                  12 hybrid level            m/s
#> 1566                                  13 hybrid level            m/s
#> 1567                                  14 hybrid level            m/s
#> 1568                                  15 hybrid level            m/s
#> 1569                                  16 hybrid level            m/s
#> 1570                                  17 hybrid level            m/s
#> 1571                                  18 hybrid level            m/s
#> 1572                                  19 hybrid level            m/s
#> 1573                                   2 hybrid level            m/s
#> 1574                                  20 hybrid level            m/s
#> 1575                                  21 hybrid level            m/s
#> 1576                                  22 hybrid level            m/s
#> 1577                                  23 hybrid level            m/s
#> 1578                                  24 hybrid level            m/s
#> 1579                                  25 hybrid level            m/s
#> 1580                                  26 hybrid level            m/s
#> 1581                                  27 hybrid level            m/s
#> 1582                                  28 hybrid level            m/s
#> 1583                                  29 hybrid level            m/s
#> 1584                                   3 hybrid level            m/s
#> 1585                                  30 hybrid level            m/s
#> 1586                                  31 hybrid level            m/s
#> 1587                                  32 hybrid level            m/s
#> 1588                                  33 hybrid level            m/s
#> 1589                                  34 hybrid level            m/s
#> 1590                                  35 hybrid level            m/s
#> 1591                                  36 hybrid level            m/s
#> 1592                                  37 hybrid level            m/s
#> 1593                                  38 hybrid level            m/s
#> 1594                                  39 hybrid level            m/s
#> 1595                                   4 hybrid level            m/s
#> 1596                                  40 hybrid level            m/s
#> 1597                                  41 hybrid level            m/s
#> 1598                                  42 hybrid level            m/s
#> 1599                                  43 hybrid level            m/s
#> 1600                                  44 hybrid level            m/s
#> 1601                                  45 hybrid level            m/s
#> 1602                                  46 hybrid level            m/s
#> 1603                                  47 hybrid level            m/s
#> 1604                                  48 hybrid level            m/s
#> 1605                                  49 hybrid level            m/s
#> 1606                                   5 hybrid level            m/s
#> 1607                                  50 hybrid level            m/s
#> 1608                                   6 hybrid level            m/s
#> 1609                                   7 hybrid level            m/s
#> 1610                                   8 hybrid level            m/s
#> 1611                                   9 hybrid level            m/s
#> 1612                                          surface Integer(0- 13)
#> 1613                                entire atmosphere         kg/m^2
#> 1614                                          surface              m
#> 1615                            0-6000 m above ground            m/s
#> 1616                            0-1000 m above ground            1/s
#> 1617                            0-6000 m above ground            1/s
#> 1618                            0-1000 m above ground            1/s
#> 1619                            0-6000 m above ground            1/s
#> 1620                                          1000 mb           Pa/s
#> 1621                                           100 mb           Pa/s
#> 1622                                        1013.2 mb           Pa/s
#> 1623                                           125 mb           Pa/s
#> 1624                                           150 mb           Pa/s
#> 1625                                           175 mb           Pa/s
#> 1626                                           200 mb           Pa/s
#> 1627                                           225 mb           Pa/s
#> 1628                                           250 mb           Pa/s
#> 1629                                           275 mb           Pa/s
#> 1630                                           300 mb           Pa/s
#> 1631                                           325 mb           Pa/s
#> 1632                                           350 mb           Pa/s
#> 1633                                           375 mb           Pa/s
#> 1634                                           400 mb           Pa/s
#> 1635                                           425 mb           Pa/s
#> 1636                                           450 mb           Pa/s
#> 1637                                           475 mb           Pa/s
#> 1638                                           500 mb           Pa/s
#> 1639                                            50 mb           Pa/s
#> 1640                                           525 mb           Pa/s
#> 1641                                           550 mb           Pa/s
#> 1642                                           575 mb           Pa/s
#> 1643                                           600 mb           Pa/s
#> 1644                                           625 mb           Pa/s
#> 1645                                           650 mb           Pa/s
#> 1646                                           675 mb           Pa/s
#> 1647                                           700 mb           Pa/s
#> 1648                                           725 mb           Pa/s
#> 1649                                           750 mb           Pa/s
#> 1650                                            75 mb           Pa/s
#> 1651                                           775 mb           Pa/s
#> 1652                                           800 mb           Pa/s
#> 1653                                           825 mb           Pa/s
#> 1654                                           850 mb           Pa/s
#> 1655                                           875 mb           Pa/s
#> 1656                                           900 mb           Pa/s
#> 1657                                           925 mb           Pa/s
#> 1658                                           950 mb           Pa/s
#> 1659                                           975 mb           Pa/s
#> 1660                                   1 hybrid level           Pa/s
#> 1661                                  10 hybrid level           Pa/s
#> 1662                                  11 hybrid level           Pa/s
#> 1663                                  12 hybrid level           Pa/s
#> 1664                                  13 hybrid level           Pa/s
#> 1665                                  14 hybrid level           Pa/s
#> 1666                                  15 hybrid level           Pa/s
#> 1667                                  16 hybrid level           Pa/s
#> 1668                                  17 hybrid level           Pa/s
#> 1669                                  18 hybrid level           Pa/s
#> 1670                                  19 hybrid level           Pa/s
#> 1671                                   2 hybrid level           Pa/s
#> 1672                                  20 hybrid level           Pa/s
#> 1673                                  21 hybrid level           Pa/s
#> 1674                                  22 hybrid level           Pa/s
#> 1675                                  23 hybrid level           Pa/s
#> 1676                                  24 hybrid level           Pa/s
#> 1677                                  25 hybrid level           Pa/s
#> 1678                                  26 hybrid level           Pa/s
#> 1679                                  27 hybrid level           Pa/s
#> 1680                                  28 hybrid level           Pa/s
#> 1681                                  29 hybrid level           Pa/s
#> 1682                                   3 hybrid level           Pa/s
#> 1683                                  30 hybrid level           Pa/s
#> 1684                                  31 hybrid level           Pa/s
#> 1685                                  32 hybrid level           Pa/s
#> 1686                                  33 hybrid level           Pa/s
#> 1687                                  34 hybrid level           Pa/s
#> 1688                                  35 hybrid level           Pa/s
#> 1689                                  36 hybrid level           Pa/s
#> 1690                                  37 hybrid level           Pa/s
#> 1691                                  38 hybrid level           Pa/s
#> 1692                                  39 hybrid level           Pa/s
#> 1693                                   4 hybrid level           Pa/s
#> 1694                                  40 hybrid level           Pa/s
#> 1695                                  41 hybrid level           Pa/s
#> 1696                                  42 hybrid level           Pa/s
#> 1697                                  43 hybrid level           Pa/s
#> 1698                                  44 hybrid level           Pa/s
#> 1699                                  45 hybrid level           Pa/s
#> 1700                                  46 hybrid level           Pa/s
#> 1701                                  47 hybrid level           Pa/s
#> 1702                                  48 hybrid level           Pa/s
#> 1703                                  49 hybrid level           Pa/s
#> 1704                                   5 hybrid level           Pa/s
#> 1705                                  50 hybrid level           Pa/s
#> 1706                                   6 hybrid level           Pa/s
#> 1707                                   7 hybrid level           Pa/s
#> 1708                                   8 hybrid level           Pa/s
#> 1709                                   9 hybrid level           Pa/s
#> 1710                                          surface         kg/m^2
#> 1711                                10 m above ground            m/s
#>                                                                                                                                                      layer_name
#> 1                                                 18000-0[Pa] SPDL=Level at specified pressure difference from ground to level; Best (4 layer) Lifted Index [C]
#> 2                                                                                                    100000[Pa] ISBL=Isobaric surface; Absolute vorticity [1/s]
#> 3                                                                                                     10000[Pa] ISBL=Isobaric surface; Absolute vorticity [1/s]
#> 4                                                                                                    101320[Pa] ISBL=Isobaric surface; Absolute vorticity [1/s]
#> 5                                                                                                     12500[Pa] ISBL=Isobaric surface; Absolute vorticity [1/s]
#> 6                                                                                                     15000[Pa] ISBL=Isobaric surface; Absolute vorticity [1/s]
#> 7                                                                                                     17500[Pa] ISBL=Isobaric surface; Absolute vorticity [1/s]
#> 8                                                                                                     20000[Pa] ISBL=Isobaric surface; Absolute vorticity [1/s]
#> 9                                                                                                     22500[Pa] ISBL=Isobaric surface; Absolute vorticity [1/s]
#> 10                                                                                                    25000[Pa] ISBL=Isobaric surface; Absolute vorticity [1/s]
#> 11                                                                                                    27500[Pa] ISBL=Isobaric surface; Absolute vorticity [1/s]
#> 12                                                                                                    30000[Pa] ISBL=Isobaric surface; Absolute vorticity [1/s]
#> 13                                                                                                    32500[Pa] ISBL=Isobaric surface; Absolute vorticity [1/s]
#> 14                                                                                                    35000[Pa] ISBL=Isobaric surface; Absolute vorticity [1/s]
#> 15                                                                                                    37500[Pa] ISBL=Isobaric surface; Absolute vorticity [1/s]
#> 16                                                                                                    40000[Pa] ISBL=Isobaric surface; Absolute vorticity [1/s]
#> 17                                                                                                    42500[Pa] ISBL=Isobaric surface; Absolute vorticity [1/s]
#> 18                                                                                                    45000[Pa] ISBL=Isobaric surface; Absolute vorticity [1/s]
#> 19                                                                                                    47500[Pa] ISBL=Isobaric surface; Absolute vorticity [1/s]
#> 20                                                                                                    50000[Pa] ISBL=Isobaric surface; Absolute vorticity [1/s]
#> 21                                                                                                     5000[Pa] ISBL=Isobaric surface; Absolute vorticity [1/s]
#> 22                                                                                                    52500[Pa] ISBL=Isobaric surface; Absolute vorticity [1/s]
#> 23                                                                                                    55000[Pa] ISBL=Isobaric surface; Absolute vorticity [1/s]
#> 24                                                                                                    57500[Pa] ISBL=Isobaric surface; Absolute vorticity [1/s]
#> 25                                                                                                    60000[Pa] ISBL=Isobaric surface; Absolute vorticity [1/s]
#> 26                                                                                                    62500[Pa] ISBL=Isobaric surface; Absolute vorticity [1/s]
#> 27                                                                                                    65000[Pa] ISBL=Isobaric surface; Absolute vorticity [1/s]
#> 28                                                                                                    67500[Pa] ISBL=Isobaric surface; Absolute vorticity [1/s]
#> 29                                                                                                    70000[Pa] ISBL=Isobaric surface; Absolute vorticity [1/s]
#> 30                                                                                                    72500[Pa] ISBL=Isobaric surface; Absolute vorticity [1/s]
#> 31                                                                                                    75000[Pa] ISBL=Isobaric surface; Absolute vorticity [1/s]
#> 32                                                                                                     7500[Pa] ISBL=Isobaric surface; Absolute vorticity [1/s]
#> 33                                                                                                    77500[Pa] ISBL=Isobaric surface; Absolute vorticity [1/s]
#> 34                                                                                                    80000[Pa] ISBL=Isobaric surface; Absolute vorticity [1/s]
#> 35                                                                                                    82500[Pa] ISBL=Isobaric surface; Absolute vorticity [1/s]
#> 36                                                                                                    85000[Pa] ISBL=Isobaric surface; Absolute vorticity [1/s]
#> 37                                                                                                    87500[Pa] ISBL=Isobaric surface; Absolute vorticity [1/s]
#> 38                                                                                                    90000[Pa] ISBL=Isobaric surface; Absolute vorticity [1/s]
#> 39                                                                                                    92500[Pa] ISBL=Isobaric surface; Absolute vorticity [1/s]
#> 40                                                                                                    95000[Pa] ISBL=Isobaric surface; Absolute vorticity [1/s]
#> 41                                                                                                    97500[Pa] ISBL=Isobaric surface; Absolute vorticity [1/s]
#> 42                                                                EATM=Entire atmosphere (considered as a single layer); Atmosphere Optical Thickness [Numeric]
#> 43                                                                                                  SFC=Ground or water surface; Total precipitation [kg/(m^2)]
#> 44                                                                                                              SFC=Ground or water surface; Total snowfall [m]
#> 45                                                                                          SFC=Ground or water surface; Baseflow-groundwater runoff [kg/(m^2)]
#> 46                                                             0-3000[m] HTGL=Specified height level above ground; Convective available potential energy [J/kg]
#> 47                                   18000-0[Pa] SPDL=Level at specified pressure difference from ground to level; Convective available potential energy [J/kg]
#> 48                                   25500-0[Pa] SPDL=Level at specified pressure difference from ground to level; Convective available potential energy [J/kg]
#> 49                                    9000-0[Pa] SPDL=Level at specified pressure difference from ground to level; Convective available potential energy [J/kg]
#> 50                                                                                    SFC=Ground or water surface; Convective available potential energy [J/kg]
#> 51                                                                                          SFC=Ground or water surface; Cloud Forcing Net Solar Flux [W/(m^2)]
#> 52                                                                                         SFC=Ground or water surface; Categorical freezing rain [0=no; 1=yes]
#> 53                                                                                           SFC=Ground or water surface; Categorical ice pellets [0=no; 1=yes]
#> 54                                                                                             100000[Pa] ISBL=Isobaric surface; Cloud Ice Mixing Ratio [kg/kg]
#> 55                                                                                              10000[Pa] ISBL=Isobaric surface; Cloud Ice Mixing Ratio [kg/kg]
#> 56                                                                                             101320[Pa] ISBL=Isobaric surface; Cloud Ice Mixing Ratio [kg/kg]
#> 57                                                                                              12500[Pa] ISBL=Isobaric surface; Cloud Ice Mixing Ratio [kg/kg]
#> 58                                                                                              15000[Pa] ISBL=Isobaric surface; Cloud Ice Mixing Ratio [kg/kg]
#> 59                                                                                              17500[Pa] ISBL=Isobaric surface; Cloud Ice Mixing Ratio [kg/kg]
#> 60                                                                                              20000[Pa] ISBL=Isobaric surface; Cloud Ice Mixing Ratio [kg/kg]
#> 61                                                                                              22500[Pa] ISBL=Isobaric surface; Cloud Ice Mixing Ratio [kg/kg]
#> 62                                                                                              25000[Pa] ISBL=Isobaric surface; Cloud Ice Mixing Ratio [kg/kg]
#> 63                                                                                              27500[Pa] ISBL=Isobaric surface; Cloud Ice Mixing Ratio [kg/kg]
#> 64                                                                                              30000[Pa] ISBL=Isobaric surface; Cloud Ice Mixing Ratio [kg/kg]
#> 65                                                                                              32500[Pa] ISBL=Isobaric surface; Cloud Ice Mixing Ratio [kg/kg]
#> 66                                                                                              35000[Pa] ISBL=Isobaric surface; Cloud Ice Mixing Ratio [kg/kg]
#> 67                                                                                              37500[Pa] ISBL=Isobaric surface; Cloud Ice Mixing Ratio [kg/kg]
#> 68                                                                                              40000[Pa] ISBL=Isobaric surface; Cloud Ice Mixing Ratio [kg/kg]
#> 69                                                                                              42500[Pa] ISBL=Isobaric surface; Cloud Ice Mixing Ratio [kg/kg]
#> 70                                                                                              45000[Pa] ISBL=Isobaric surface; Cloud Ice Mixing Ratio [kg/kg]
#> 71                                                                                              47500[Pa] ISBL=Isobaric surface; Cloud Ice Mixing Ratio [kg/kg]
#> 72                                                                                              50000[Pa] ISBL=Isobaric surface; Cloud Ice Mixing Ratio [kg/kg]
#> 73                                                                                               5000[Pa] ISBL=Isobaric surface; Cloud Ice Mixing Ratio [kg/kg]
#> 74                                                                                              52500[Pa] ISBL=Isobaric surface; Cloud Ice Mixing Ratio [kg/kg]
#> 75                                                                                              55000[Pa] ISBL=Isobaric surface; Cloud Ice Mixing Ratio [kg/kg]
#> 76                                                                                              57500[Pa] ISBL=Isobaric surface; Cloud Ice Mixing Ratio [kg/kg]
#> 77                                                                                              60000[Pa] ISBL=Isobaric surface; Cloud Ice Mixing Ratio [kg/kg]
#> 78                                                                                              62500[Pa] ISBL=Isobaric surface; Cloud Ice Mixing Ratio [kg/kg]
#> 79                                                                                              65000[Pa] ISBL=Isobaric surface; Cloud Ice Mixing Ratio [kg/kg]
#> 80                                                                                              67500[Pa] ISBL=Isobaric surface; Cloud Ice Mixing Ratio [kg/kg]
#> 81                                                                                              70000[Pa] ISBL=Isobaric surface; Cloud Ice Mixing Ratio [kg/kg]
#> 82                                                                                              72500[Pa] ISBL=Isobaric surface; Cloud Ice Mixing Ratio [kg/kg]
#> 83                                                                                              75000[Pa] ISBL=Isobaric surface; Cloud Ice Mixing Ratio [kg/kg]
#> 84                                                                                               7500[Pa] ISBL=Isobaric surface; Cloud Ice Mixing Ratio [kg/kg]
#> 85                                                                                              77500[Pa] ISBL=Isobaric surface; Cloud Ice Mixing Ratio [kg/kg]
#> 86                                                                                              80000[Pa] ISBL=Isobaric surface; Cloud Ice Mixing Ratio [kg/kg]
#> 87                                                                                              82500[Pa] ISBL=Isobaric surface; Cloud Ice Mixing Ratio [kg/kg]
#> 88                                                                                              85000[Pa] ISBL=Isobaric surface; Cloud Ice Mixing Ratio [kg/kg]
#> 89                                                                                              87500[Pa] ISBL=Isobaric surface; Cloud Ice Mixing Ratio [kg/kg]
#> 90                                                                                              90000[Pa] ISBL=Isobaric surface; Cloud Ice Mixing Ratio [kg/kg]
#> 91                                                                                              92500[Pa] ISBL=Isobaric surface; Cloud Ice Mixing Ratio [kg/kg]
#> 92                                                                                              95000[Pa] ISBL=Isobaric surface; Cloud Ice Mixing Ratio [kg/kg]
#> 93                                                                                              97500[Pa] ISBL=Isobaric surface; Cloud Ice Mixing Ratio [kg/kg]
#> 94                                                                                                       1[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 95                                                                                                      10[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 96                                                                                                      11[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 97                                                                                                      12[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 98                                                                                                      13[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 99                                                                                                      14[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 100                                                                                                     15[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 101                                                                                                     16[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 102                                                                                                     17[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 103                                                                                                     18[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 104                                                                                                     19[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 105                                                                                                      2[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 106                                                                                                     20[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 107                                                                                                     21[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 108                                                                                                     22[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 109                                                                                                     23[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 110                                                                                                     24[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 111                                                                                                     25[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 112                                                                                                     26[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 113                                                                                                     27[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 114                                                                                                     28[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 115                                                                                                     29[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 116                                                                                                      3[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 117                                                                                                     30[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 118                                                                                                     31[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 119                                                                                                     32[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 120                                                                                                     33[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 121                                                                                                     34[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 122                                                                                                     35[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 123                                                                                                     36[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 124                                                                                                     37[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 125                                                                                                     38[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 126                                                                                                     39[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 127                                                                                                      4[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 128                                                                                                     40[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 129                                                                                                     41[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 130                                                                                                     42[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 131                                                                                                     43[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 132                                                                                                     44[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 133                                                                                                     45[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 134                                                                                                     46[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 135                                                                                                     47[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 136                                                                                                     48[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 137                                                                                                     49[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 138                                                                                                      5[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 139                                                                                                     50[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 140                                                                                                      6[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 141                                                                                                      7[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 142                                                                                                      8[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 143                                                                                                      9[-] HYBL=Hybrid level; Cloud Ice Mixing Ratio [kg/kg]
#> 144                                                  18000-0[Pa] SPDL=Level at specified pressure difference from ground to level; Convective inhibition [J/kg]
#> 145                                                  25500-0[Pa] SPDL=Level at specified pressure difference from ground to level; Convective inhibition [J/kg]
#> 146                                                   9000-0[Pa] SPDL=Level at specified pressure difference from ground to level; Convective inhibition [J/kg]
#> 147                                                                                                   SFC=Ground or water surface; Convective inhibition [J/kg]
#> 148                                                                                                100000[Pa] ISBL=Isobaric surface; Cloud mixing ratio [kg/kg]
#> 149                                                                                                 10000[Pa] ISBL=Isobaric surface; Cloud mixing ratio [kg/kg]
#> 150                                                                                                101320[Pa] ISBL=Isobaric surface; Cloud mixing ratio [kg/kg]
#> 151                                                                                                 12500[Pa] ISBL=Isobaric surface; Cloud mixing ratio [kg/kg]
#> 152                                                                                                 15000[Pa] ISBL=Isobaric surface; Cloud mixing ratio [kg/kg]
#> 153                                                                                                 17500[Pa] ISBL=Isobaric surface; Cloud mixing ratio [kg/kg]
#> 154                                                                                                 20000[Pa] ISBL=Isobaric surface; Cloud mixing ratio [kg/kg]
#> 155                                                                                                 22500[Pa] ISBL=Isobaric surface; Cloud mixing ratio [kg/kg]
#> 156                                                                                                 25000[Pa] ISBL=Isobaric surface; Cloud mixing ratio [kg/kg]
#> 157                                                                                                 27500[Pa] ISBL=Isobaric surface; Cloud mixing ratio [kg/kg]
#> 158                                                                                                 30000[Pa] ISBL=Isobaric surface; Cloud mixing ratio [kg/kg]
#> 159                                                                                                 32500[Pa] ISBL=Isobaric surface; Cloud mixing ratio [kg/kg]
#> 160                                                                                                 35000[Pa] ISBL=Isobaric surface; Cloud mixing ratio [kg/kg]
#> 161                                                                                                 37500[Pa] ISBL=Isobaric surface; Cloud mixing ratio [kg/kg]
#> 162                                                                                                 40000[Pa] ISBL=Isobaric surface; Cloud mixing ratio [kg/kg]
#> 163                                                                                                 42500[Pa] ISBL=Isobaric surface; Cloud mixing ratio [kg/kg]
#> 164                                                                                                 45000[Pa] ISBL=Isobaric surface; Cloud mixing ratio [kg/kg]
#> 165                                                                                                 47500[Pa] ISBL=Isobaric surface; Cloud mixing ratio [kg/kg]
#> 166                                                                                                 50000[Pa] ISBL=Isobaric surface; Cloud mixing ratio [kg/kg]
#> 167                                                                                                  5000[Pa] ISBL=Isobaric surface; Cloud mixing ratio [kg/kg]
#> 168                                                                                                 52500[Pa] ISBL=Isobaric surface; Cloud mixing ratio [kg/kg]
#> 169                                                                                                 55000[Pa] ISBL=Isobaric surface; Cloud mixing ratio [kg/kg]
#> 170                                                                                                 57500[Pa] ISBL=Isobaric surface; Cloud mixing ratio [kg/kg]
#> 171                                                                                                 60000[Pa] ISBL=Isobaric surface; Cloud mixing ratio [kg/kg]
#> 172                                                                                                 62500[Pa] ISBL=Isobaric surface; Cloud mixing ratio [kg/kg]
#> 173                                                                                                 65000[Pa] ISBL=Isobaric surface; Cloud mixing ratio [kg/kg]
#> 174                                                                                                 67500[Pa] ISBL=Isobaric surface; Cloud mixing ratio [kg/kg]
#> 175                                                                                                 70000[Pa] ISBL=Isobaric surface; Cloud mixing ratio [kg/kg]
#> 176                                                                                                 72500[Pa] ISBL=Isobaric surface; Cloud mixing ratio [kg/kg]
#> 177                                                                                                 75000[Pa] ISBL=Isobaric surface; Cloud mixing ratio [kg/kg]
#> 178                                                                                                  7500[Pa] ISBL=Isobaric surface; Cloud mixing ratio [kg/kg]
#> 179                                                                                                 77500[Pa] ISBL=Isobaric surface; Cloud mixing ratio [kg/kg]
#> 180                                                                                                 80000[Pa] ISBL=Isobaric surface; Cloud mixing ratio [kg/kg]
#> 181                                                                                                 82500[Pa] ISBL=Isobaric surface; Cloud mixing ratio [kg/kg]
#> 182                                                                                                 85000[Pa] ISBL=Isobaric surface; Cloud mixing ratio [kg/kg]
#> 183                                                                                                 87500[Pa] ISBL=Isobaric surface; Cloud mixing ratio [kg/kg]
#> 184                                                                                                 90000[Pa] ISBL=Isobaric surface; Cloud mixing ratio [kg/kg]
#> 185                                                                                                 92500[Pa] ISBL=Isobaric surface; Cloud mixing ratio [kg/kg]
#> 186                                                                                                 95000[Pa] ISBL=Isobaric surface; Cloud mixing ratio [kg/kg]
#> 187                                                                                                 97500[Pa] ISBL=Isobaric surface; Cloud mixing ratio [kg/kg]
#> 188                                                                                                          1[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 189                                                                                                         10[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 190                                                                                                         11[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 191                                                                                                         12[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 192                                                                                                         13[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 193                                                                                                         14[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 194                                                                                                         15[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 195                                                                                                         16[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 196                                                                                                         17[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 197                                                                                                         18[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 198                                                                                                         19[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 199                                                                                                          2[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 200                                                                                                         20[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 201                                                                                                         21[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 202                                                                                                         22[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 203                                                                                                         23[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 204                                                                                                         24[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 205                                                                                                         25[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 206                                                                                                         26[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 207                                                                                                         27[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 208                                                                                                         28[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 209                                                                                                         29[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 210                                                                                                          3[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 211                                                                                                         30[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 212                                                                                                         31[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 213                                                                                                         32[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 214                                                                                                         33[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 215                                                                                                         34[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 216                                                                                                         35[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 217                                                                                                         36[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 218                                                                                                         37[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 219                                                                                                         38[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 220                                                                                                         39[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 221                                                                                                          4[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 222                                                                                                         40[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 223                                                                                                         41[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 224                                                                                                         42[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 225                                                                                                         43[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 226                                                                                                         44[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 227                                                                                                         45[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 228                                                                                                         46[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 229                                                                                                         47[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 230                                                                                                         48[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 231                                                                                                         49[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 232                                                                                                          5[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 233                                                                                                         50[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 234                                                                                                          6[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 235                                                                                                          7[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 236                                                                                                          8[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 237                                                                                                          9[-] HYBL=Hybrid level; Cloud mixing ratio [kg/kg]
#> 238                                                                                          SFC=Ground or water surface; Plant canopy surface water [kg/(m^2)]
#> 239                                                            EATM=Entire atmosphere (considered as a single layer); Column-Integrated Mass Density [kg/(m^2)]
#> 240                                                                                               SFC=Ground or water surface; Percent frozen precipitation [%]
#> 241                                                                                                 SFC=Ground or water surface; Categorical rain [0=no; 1=yes]
#> 242                                                                                                 SFC=Ground or water surface; Categorical snow [0=no; 1=yes]
#> 243                                                                                    SFC=Ground or water surface; Downward long-wave radiation flux [W/(m^2)]
#> 244                                                                                                 100000[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 245                                                                                                  10000[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 246                                                                                                 101320[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 247                                                                                                  12500[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 248                                                                                                  15000[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 249                                                                                                  17500[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 250                                                                                                  20000[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 251                                                                                                  22500[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 252                                                                                                  25000[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 253                                                                                                  27500[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 254                                                                                    2[m] HTGL=Specified height level above ground; Dew point temperature [C]
#> 255                                                                                                  30000[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 256                                                                                                  32500[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 257                                                                                                  35000[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 258                                                                                                  37500[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 259                                                                                                  40000[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 260                                                                                                  42500[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 261                                                                                                  45000[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 262                                                                                                  47500[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 263                                                                                                  50000[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 264                                                                                                   5000[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 265                                                                                                  52500[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 266                                                                                                  55000[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 267                                                                                                  57500[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 268                                                                                                  60000[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 269                                                                                                  62500[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 270                                                                                                  65000[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 271                                                                                                  67500[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 272                                                                                                  70000[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 273                                                                                                  72500[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 274                                                                                                  75000[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 275                                                                                                   7500[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 276                                                                                                  77500[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 277                                                                                                  80000[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 278                                                                                                  82500[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 279                                                                                                  85000[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 280                                                                                                  87500[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 281                                                                                                  90000[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 282                                                                                                  92500[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 283                                                                                                  95000[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 284                                                                                                  97500[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 285                                                                                   SFC=Ground or water surface; Downward short-wave radiation flux [W/(m^2)]
#> 286                                                                                 0.5-0.8['sigma' value] SIGL=Sigma level; Verical velocity (geometric) [m/s]
#> 287                                                                                         70000[Pa] ISBL=Isobaric surface; Verical velocity (geometric) [m/s]
#> 288                                                                                                   1[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 289                                                                                                  10[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 290                                                                                                  11[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 291                                                                                                  12[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 292                                                                                                  13[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 293                                                                                                  14[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 294                                                                                                  15[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 295                                                                                                  16[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 296                                                                                                  17[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 297                                                                                                  18[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 298                                                                                                  19[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 299                                                                                                   2[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 300                                                                                                  20[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 301                                                                                                  21[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 302                                                                                                  22[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 303                                                                                                  23[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 304                                                                                                  24[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 305                                                                                                  25[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 306                                                                                                  26[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 307                                                                                                  27[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 308                                                                                                  28[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 309                                                                                                  29[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 310                                                                                                   3[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 311                                                                                                  30[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 312                                                                                                  31[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 313                                                                                                  32[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 314                                                                                                  33[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 315                                                                                                  34[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 316                                                                                                  35[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 317                                                                                                  36[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 318                                                                                                  37[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 319                                                                                                  38[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 320                                                                                                  39[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 321                                                                                                   4[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 322                                                                                                  40[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 323                                                                                                  41[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 324                                                                                                  42[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 325                                                                                                  43[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 326                                                                                                  44[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 327                                                                                                  45[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 328                                                                                                  46[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 329                                                                                                  47[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 330                                                                                                  48[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 331                                                                                                  49[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 332                                                                                                   5[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 333                                                                                                  50[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 334                                                                                                   6[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 335                                                                                                   7[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 336                                                                                                   8[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 337                                                                                                   9[-] HYBL=Hybrid level; Fraction of Cloud Cover [Numeric]
#> 338                                                                                                      SFC=Ground or water surface; Frictional velocity [m/s]
#> 339                                                                                                         SFC=Ground or water surface; Frozen Rain [kg/(m^2)]
#> 340                                                                                                       SFC=Ground or water surface; Freezing rain [kg/(m^2)]
#> 341                                                                                                     SFC=Ground or water surface; Ground heat flux [W/(m^2)]
#> 342                                                                                            100000[Pa] ISBL=Isobaric surface; Graupel (snow pellets) [kg/kg]
#> 343                                                                                             10000[Pa] ISBL=Isobaric surface; Graupel (snow pellets) [kg/kg]
#> 344                                                                                            101320[Pa] ISBL=Isobaric surface; Graupel (snow pellets) [kg/kg]
#> 345                                                                                             12500[Pa] ISBL=Isobaric surface; Graupel (snow pellets) [kg/kg]
#> 346                                                                                             15000[Pa] ISBL=Isobaric surface; Graupel (snow pellets) [kg/kg]
#> 347                                                                                             17500[Pa] ISBL=Isobaric surface; Graupel (snow pellets) [kg/kg]
#> 348                                                                                             20000[Pa] ISBL=Isobaric surface; Graupel (snow pellets) [kg/kg]
#> 349                                                                                             22500[Pa] ISBL=Isobaric surface; Graupel (snow pellets) [kg/kg]
#> 350                                                                                             25000[Pa] ISBL=Isobaric surface; Graupel (snow pellets) [kg/kg]
#> 351                                                                                             27500[Pa] ISBL=Isobaric surface; Graupel (snow pellets) [kg/kg]
#> 352                                                                                             30000[Pa] ISBL=Isobaric surface; Graupel (snow pellets) [kg/kg]
#> 353                                                                                             32500[Pa] ISBL=Isobaric surface; Graupel (snow pellets) [kg/kg]
#> 354                                                                                             35000[Pa] ISBL=Isobaric surface; Graupel (snow pellets) [kg/kg]
#> 355                                                                                             37500[Pa] ISBL=Isobaric surface; Graupel (snow pellets) [kg/kg]
#> 356                                                                                             40000[Pa] ISBL=Isobaric surface; Graupel (snow pellets) [kg/kg]
#> 357                                                                                             42500[Pa] ISBL=Isobaric surface; Graupel (snow pellets) [kg/kg]
#> 358                                                                                             45000[Pa] ISBL=Isobaric surface; Graupel (snow pellets) [kg/kg]
#> 359                                                                                             47500[Pa] ISBL=Isobaric surface; Graupel (snow pellets) [kg/kg]
#> 360                                                                                             50000[Pa] ISBL=Isobaric surface; Graupel (snow pellets) [kg/kg]
#> 361                                                                                              5000[Pa] ISBL=Isobaric surface; Graupel (snow pellets) [kg/kg]
#> 362                                                                                             52500[Pa] ISBL=Isobaric surface; Graupel (snow pellets) [kg/kg]
#> 363                                                                                             55000[Pa] ISBL=Isobaric surface; Graupel (snow pellets) [kg/kg]
#> 364                                                                                             57500[Pa] ISBL=Isobaric surface; Graupel (snow pellets) [kg/kg]
#> 365                                                                                             60000[Pa] ISBL=Isobaric surface; Graupel (snow pellets) [kg/kg]
#> 366                                                                                             62500[Pa] ISBL=Isobaric surface; Graupel (snow pellets) [kg/kg]
#> 367                                                                                             65000[Pa] ISBL=Isobaric surface; Graupel (snow pellets) [kg/kg]
#> 368                                                                                             67500[Pa] ISBL=Isobaric surface; Graupel (snow pellets) [kg/kg]
#> 369                                                                                             70000[Pa] ISBL=Isobaric surface; Graupel (snow pellets) [kg/kg]
#> 370                                                                                             72500[Pa] ISBL=Isobaric surface; Graupel (snow pellets) [kg/kg]
#> 371                                                                                             75000[Pa] ISBL=Isobaric surface; Graupel (snow pellets) [kg/kg]
#> 372                                                                                              7500[Pa] ISBL=Isobaric surface; Graupel (snow pellets) [kg/kg]
#> 373                                                                                             77500[Pa] ISBL=Isobaric surface; Graupel (snow pellets) [kg/kg]
#> 374                                                                                             80000[Pa] ISBL=Isobaric surface; Graupel (snow pellets) [kg/kg]
#> 375                                                                                             82500[Pa] ISBL=Isobaric surface; Graupel (snow pellets) [kg/kg]
#> 376                                                                                             85000[Pa] ISBL=Isobaric surface; Graupel (snow pellets) [kg/kg]
#> 377                                                                                             87500[Pa] ISBL=Isobaric surface; Graupel (snow pellets) [kg/kg]
#> 378                                                                                             90000[Pa] ISBL=Isobaric surface; Graupel (snow pellets) [kg/kg]
#> 379                                                                                             92500[Pa] ISBL=Isobaric surface; Graupel (snow pellets) [kg/kg]
#> 380                                                                                             95000[Pa] ISBL=Isobaric surface; Graupel (snow pellets) [kg/kg]
#> 381                                                                                             97500[Pa] ISBL=Isobaric surface; Graupel (snow pellets) [kg/kg]
#> 382                                                                                                      1[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 383                                                                                                     10[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 384                                                                                                     11[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 385                                                                                                     12[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 386                                                                                                     13[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 387                                                                                                     14[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 388                                                                                                     15[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 389                                                                                                     16[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 390                                                                                                     17[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 391                                                                                                     18[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 392                                                                                                     19[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 393                                                                                                      2[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 394                                                                                                     20[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 395                                                                                                     21[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 396                                                                                                     22[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 397                                                                                                     23[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 398                                                                                                     24[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 399                                                                                                     25[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 400                                                                                                     26[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 401                                                                                                     27[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 402                                                                                                     28[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 403                                                                                                     29[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 404                                                                                                      3[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 405                                                                                                     30[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 406                                                                                                     31[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 407                                                                                                     32[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 408                                                                                                     33[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 409                                                                                                     34[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 410                                                                                                     35[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 411                                                                                                     36[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 412                                                                                                     37[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 413                                                                                                     38[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 414                                                                                                     39[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 415                                                                                                      4[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 416                                                                                                     40[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 417                                                                                                     41[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 418                                                                                                     42[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 419                                                                                                     43[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 420                                                                                                     44[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 421                                                                                                     45[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 422                                                                                                     46[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 423                                                                                                     47[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 424                                                                                                     48[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 425                                                                                                     49[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 426                                                                                                      5[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 427                                                                                                     50[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 428                                                                                                      6[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 429                                                                                                      7[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 430                                                                                                      8[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 431                                                                                                      9[-] HYBL=Hybrid level; Graupel (snow pellets) [kg/kg]
#> 432                                                                                                        SFC=Ground or water surface; Wind speed (gust) [m/s]
#> 433                                                                                                               0.1['sigma' value] SIGL=Sigma level; Hail [m]
#> 434                                                                                                                            EATM=Entire Atmosphere; Hail [m]
#> 435                                                                                                                       SFC=Ground or water surface; Hail [m]
#> 436                                                                                                                  HCY=High cloud level; High cloud cover [%]
#> 437                                                                                                0DEG=Level of 0 degree C isotherm; Geopotential height [gpm]
#> 438                                                                                                 100000[Pa] ISBL=Isobaric surface; Geopotential height [gpm]
#> 439                                                                                                  10000[Pa] ISBL=Isobaric surface; Geopotential height [gpm]
#> 440                                                                                                 101320[Pa] ISBL=Isobaric surface; Geopotential height [gpm]
#> 441                                                                                                  12500[Pa] ISBL=Isobaric surface; Geopotential height [gpm]
#> 442                                                                                                  15000[Pa] ISBL=Isobaric surface; Geopotential height [gpm]
#> 443                                                                                                  17500[Pa] ISBL=Isobaric surface; Geopotential height [gpm]
#> 444                                                                                                  20000[Pa] ISBL=Isobaric surface; Geopotential height [gpm]
#> 445                                                                                                  22500[Pa] ISBL=Isobaric surface; Geopotential height [gpm]
#> 446                                                                                                  25000[Pa] ISBL=Isobaric surface; Geopotential height [gpm]
#> 447                                                                                                     253[K] TMPL=Isothermal level; Geopotential height [gpm]
#> 448                                                                                                     263[K] TMPL=Isothermal level; Geopotential height [gpm]
#> 449                                                                                                  27500[Pa] ISBL=Isobaric surface; Geopotential height [gpm]
#> 450                                                                                                  30000[Pa] ISBL=Isobaric surface; Geopotential height [gpm]
#> 451                                                                                                  32500[Pa] ISBL=Isobaric surface; Geopotential height [gpm]
#> 452                                                                                                  35000[Pa] ISBL=Isobaric surface; Geopotential height [gpm]
#> 453                                                                                                  37500[Pa] ISBL=Isobaric surface; Geopotential height [gpm]
#> 454                                                                                                  40000[Pa] ISBL=Isobaric surface; Geopotential height [gpm]
#> 455                                                                                                  42500[Pa] ISBL=Isobaric surface; Geopotential height [gpm]
#> 456                                                                                                  45000[Pa] ISBL=Isobaric surface; Geopotential height [gpm]
#> 457                                                                                                  47500[Pa] ISBL=Isobaric surface; Geopotential height [gpm]
#> 458                                                                                                  50000[Pa] ISBL=Isobaric surface; Geopotential height [gpm]
#> 459                                                                                                   5000[Pa] ISBL=Isobaric surface; Geopotential height [gpm]
#> 460                                                                                                  52500[Pa] ISBL=Isobaric surface; Geopotential height [gpm]
#> 461                                                                                                  55000[Pa] ISBL=Isobaric surface; Geopotential height [gpm]
#> 462                                                                                                  57500[Pa] ISBL=Isobaric surface; Geopotential height [gpm]
#> 463                                                                                                  60000[Pa] ISBL=Isobaric surface; Geopotential height [gpm]
#> 464                                                                                                  62500[Pa] ISBL=Isobaric surface; Geopotential height [gpm]
#> 465                                                                                                  65000[Pa] ISBL=Isobaric surface; Geopotential height [gpm]
#> 466                                                                                                  67500[Pa] ISBL=Isobaric surface; Geopotential height [gpm]
#> 467                                                                                                  70000[Pa] ISBL=Isobaric surface; Geopotential height [gpm]
#> 468                                                                                                  72500[Pa] ISBL=Isobaric surface; Geopotential height [gpm]
#> 469                                                                                                  75000[Pa] ISBL=Isobaric surface; Geopotential height [gpm]
#> 470                                                                                                   7500[Pa] ISBL=Isobaric surface; Geopotential height [gpm]
#> 471                                                                                                  77500[Pa] ISBL=Isobaric surface; Geopotential height [gpm]
#> 472                                                                                                  80000[Pa] ISBL=Isobaric surface; Geopotential height [gpm]
#> 473                                                                                                  82500[Pa] ISBL=Isobaric surface; Geopotential height [gpm]
#> 474                                                                                                  85000[Pa] ISBL=Isobaric surface; Geopotential height [gpm]
#> 475                                                                                                  87500[Pa] ISBL=Isobaric surface; Geopotential height [gpm]
#> 476                                                                                                  90000[Pa] ISBL=Isobaric surface; Geopotential height [gpm]
#> 477                                                                                                  92500[Pa] ISBL=Isobaric surface; Geopotential height [gpm]
#> 478                                                                                                  95000[Pa] ISBL=Isobaric surface; Geopotential height [gpm]
#> 479                                                                                                  97500[Pa] ISBL=Isobaric surface; Geopotential height [gpm]
#> 480                                                                     ADCL=Level of adiabatic condensation lifted from the surface; Geopotential height [gpm]
#> 481                                                                                                             CBL=Cloud base level; Geopotential height [gpm]
#> 482                                                                                                               CEIL=Cloud ceiling; Geopotential height [gpm]
#> 483                                                                                                          CTL=Level of cloud tops; Geopotential height [gpm]
#> 484                                                                                                           EHLT=Equilibrium level; Geopotential height [gpm]
#> 485                                                                                         HTFL=Highest tropospheric freezing level; Geopotential height [gpm]
#> 486                                                                                                           1[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 487                                                                                                          10[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 488                                                                                                          11[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 489                                                                                                          12[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 490                                                                                                          13[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 491                                                                                                          14[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 492                                                                                                          15[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 493                                                                                                          16[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 494                                                                                                          17[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 495                                                                                                          18[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 496                                                                                                          19[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 497                                                                                                           2[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 498                                                                                                          20[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 499                                                                                                          21[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 500                                                                                                          22[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 501                                                                                                          23[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 502                                                                                                          24[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 503                                                                                                          25[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 504                                                                                                          26[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 505                                                                                                          27[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 506                                                                                                          28[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 507                                                                                                          29[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 508                                                                                                           3[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 509                                                                                                          30[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 510                                                                                                          31[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 511                                                                                                          32[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 512                                                                                                          33[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 513                                                                                                          34[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 514                                                                                                          35[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 515                                                                                                          36[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 516                                                                                                          37[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 517                                                                                                          38[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 518                                                                                                          39[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 519                                                                                                           4[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 520                                                                                                          40[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 521                                                                                                          41[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 522                                                                                                          42[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 523                                                                                                          43[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 524                                                                                                          44[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 525                                                                                                          45[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 526                                                                                                          46[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 527                                                                                                          47[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 528                                                                                                          48[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 529                                                                                                          49[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 530                                                                                                           5[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 531                                                                                                          50[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 532                                                                                                           6[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 533                                                                                                           7[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 534                                                                                                           8[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 535                                                                                                           9[-] HYBL=Hybrid level; Geopotential height [gpm]
#> 536                                                                                                                  MISSING=Missing; Geopotential height [gpm]
#> 537                                                                                                      SFC=Ground or water surface; Geopotential height [gpm]
#> 538                                                                          1000-0[m] HTGL=Specified height level above ground; Storm relative helicity [J/kg]
#> 539                                                                          3000-0[m] HTGL=Specified height level above ground; Storm relative helicity [J/kg]
#> 540                                                                                            SFC=Ground or water surface; Planetary boundary layer height [m]
#> 541                                                                                                         SFC=Ground or water surface; Ice cover [Proportion]
#> 542                                                                                                      SFC=Ground or water surface; Leaf Area Index [Numeric]
#> 543                                                                                        SFC=Ground or water surface; Land cover (1=land; 2=sea) [Proportion]
#> 544                                                                                                       261-256[K] TMPL=Isothermal level; Layer Thickness [m]
#> 545                                                                                                                    LCY=Low cloud level; Low cloud cover [%]
#> 546                                                                                            50000-100000[Pa] ISBL=Isobaric surface; Surface lifted index [C]
#> 547                                                                                                 SFC=Ground or water surface; Latent heat net flux [W/(m^2)]
#> 548                                                                                                                       EATM=Entire Atmosphere; Lightning [-]
#> 549                                                            1[m] HTGL=Specified height level above ground; Lightning Potential Index (LPI) (see Note) [J/kg]
#> 550                                                            2[m] HTGL=Specified height level above ground; Lightning Potential Index (LPI) (see Note) [J/kg]
#> 551                                                                      8[m] HTGL=Specified height level above ground; Mass Density (Concentration) [kg/(m^3)]
#> 552                                                                                             1[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 553                                                                                            10[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 554                                                                                            11[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 555                                                                                            12[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 556                                                                                            13[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 557                                                                                            14[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 558                                                                                            15[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 559                                                                                            16[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 560                                                                                            17[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 561                                                                                            18[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 562                                                                                            19[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 563                                                                                             2[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 564                                                                                            20[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 565                                                                                            21[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 566                                                                                            22[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 567                                                                                            23[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 568                                                                                            24[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 569                                                                                            25[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 570                                                                                            26[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 571                                                                                            27[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 572                                                                                            28[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 573                                                                                            29[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 574                                                                                             3[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 575                                                                                            30[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 576                                                                                            31[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 577                                                                                            32[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 578                                                                                            33[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 579                                                                                            34[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 580                                                                                            35[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 581                                                                                            36[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 582                                                                                            37[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 583                                                                                            38[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 584                                                                                            39[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 585                                                                                             4[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 586                                                                                            40[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 587                                                                                            41[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 588                                                                                            42[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 589                                                                                            43[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 590                                                                                            44[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 591                                                                                            45[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 592                                                                                            46[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 593                                                                                            47[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 594                                                                                            48[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 595                                                                                            49[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 596                                                                                             5[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 597                                                                                            50[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 598                                                                                             6[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 599                                                                                             7[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 600                                                                                             8[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 601                                                                                             9[-] HYBL=Hybrid level; Mass Density (Concentration) [kg/(m^3)]
#> 602                       10000-100000[Pa] SPDL=Level at specified pressure difference from ground to level; Hourly Maximum of Downward Vertical Velocity [m/s]
#> 603                                                 1000[m] HTGL=Specified height level above ground; Hourly Maximum of Simulated Reflectivity at 1 km AGL [dB]
#> 604  10000-100000[Pa] SPDL=Level at specified pressure difference from ground to level; Hourly Maximum of Downward Vertical Velocity in the lowest 400hPa [m/s]
#> 605                                                          10[m] HTGL=Specified height level above ground; U Component of Hourly Maximum 10m Wind Speed [m/s]
#> 606                                                          10[m] HTGL=Specified height level above ground; V Component of Hourly Maximum 10m Wind Speed [m/s]
#> 607                                                                                                              MCY=Middle cloud level; Medium cloud cover [%]
#> 608                                                            2000-0[m] HTGL=Specified height level above ground; Hourly Minimum of Updraft Helicity [m^2/s^2]
#> 609                                                            3000-0[m] HTGL=Specified height level above ground; Hourly Minimum of Updraft Helicity [m^2/s^2]
#> 610                                                         5000-2000[m] HTGL=Specified height level above ground; Hourly Minimum of Updraft Helicity [m^2/s^2]
#> 611                                                                                                       MSL=Mean sea level; MSLP (MAPS System Reduction) [Pa]
#> 612                                                                                               0[m] DBLL=Depth below land surface; Moisture Availability [%]
#> 613                                 2000-0[m] HTGL=Specified height level above ground; Hourly Maximum of Updraft Helicity over Layer 2km to 5 km AGL [m^2/s^2]
#> 614                                 3000-0[m] HTGL=Specified height level above ground; Hourly Maximum of Updraft Helicity over Layer 2km to 5 km AGL [m^2/s^2]
#> 615                              5000-2000[m] HTGL=Specified height level above ground; Hourly Maximum of Updraft Helicity over Layer 2km to 5 km AGL [m^2/s^2]
#> 616                                                                                            1[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 617                                                                                           10[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 618                                                                                           11[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 619                                                                                           12[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 620                                                                                           13[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 621                                                                                           14[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 622                                                                                           15[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 623                                                                                           16[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 624                                                                                           17[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 625                                                                                           18[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 626                                                                                           19[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 627                                                                                            2[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 628                                                                                           20[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 629                                                                                           21[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 630                                                                                           22[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 631                                                                                           23[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 632                                                                                           24[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 633                                                                                           25[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 634                                                                                           26[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 635                                                                                           27[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 636                                                                                           28[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 637                                                                                           29[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 638                                                                                            3[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 639                                                                                           30[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 640                                                                                           31[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 641                                                                                           32[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 642                                                                                           33[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 643                                                                                           34[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 644                                                                                           35[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 645                                                                                           36[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 646                                                                                           37[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 647                                                                                           38[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 648                                                                                           39[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 649                                                                                            4[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 650                                                                                           40[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 651                                                                                           41[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 652                                                                                           42[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 653                                                                                           43[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 654                                                                                           44[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 655                                                                                           45[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 656                                                                                           46[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 657                                                                                           47[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 658                                                                                           48[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 659                                                                                           49[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 660                                                                                            5[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 661                                                                                           50[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 662                                                                                            6[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 663                                                                                            7[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 664                                                                                            8[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 665                                                                                            9[-] HYBL=Hybrid level; Number Concentration of Cloud Ice [1/kg]
#> 666                                                                                       1[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 667                                                                                      10[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 668                                                                                      11[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 669                                                                                      12[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 670                                                                                      13[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 671                                                                                      14[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 672                                                                                      15[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 673                                                                                      16[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 674                                                                                      17[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 675                                                                                      18[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 676                                                                                      19[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 677                                                                                       2[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 678                                                                                      20[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 679                                                                                      21[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 680                                                                                      22[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 681                                                                                      23[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 682                                                                                      24[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 683                                                                                      25[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 684                                                                                      26[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 685                                                                                      27[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 686                                                                                      28[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 687                                                                                      29[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 688                                                                                       3[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 689                                                                                      30[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 690                                                                                      31[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 691                                                                                      32[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 692                                                                                      33[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 693                                                                                      34[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 694                                                                                      35[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 695                                                                                      36[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 696                                                                                      37[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 697                                                                                      38[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 698                                                                                      39[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 699                                                                                       4[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 700                                                                                      40[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 701                                                                                      41[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 702                                                                                      42[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 703                                                                                      43[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 704                                                                                      44[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 705                                                                                      45[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 706                                                                                      46[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 707                                                                                      47[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 708                                                                                      48[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 709                                                                                      49[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 710                                                                                       5[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 711                                                                                      50[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 712                                                                                       6[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 713                                                                                       7[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 714                                                                                       8[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 715                                                                                       9[-] HYBL=Hybrid level; Number Concentration of Cloud Droplets [1/kg]
#> 716                           25500-0[Pa] SPDL=Level at specified pressure difference from ground to level; Pressure of level from which parcel was lifted [Pa]
#> 717                                                                                            1[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 718                                                                                           10[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 719                                                                                           11[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 720                                                                                           12[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 721                                                                                           13[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 722                                                                                           14[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 723                                                                                           15[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 724                                                                                           16[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 725                                                                                           17[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 726                                                                                           18[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 727                                                                                           19[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 728                                                                                            2[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 729                                                                                           20[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 730                                                                                           21[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 731                                                                                           22[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 732                                                                                           23[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 733                                                                                           24[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 734                                                                                           25[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 735                                                                                           26[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 736                                                                                           27[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 737                                                                                           28[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 738                                                                                           29[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 739                                                                                            3[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 740                                                                                           30[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 741                                                                                           31[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 742                                                                                           32[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 743                                                                                           33[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 744                                                                                           34[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 745                                                                                           35[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 746                                                                                           36[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 747                                                                                           37[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 748                                                                                           38[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 749                                                                                           39[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 750                                                                                            4[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 751                                                                                           40[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 752                                                                                           41[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 753                                                                                           42[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 754                                                                                           43[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 755                                                                                           44[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 756                                                                                           45[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 757                                                                                           46[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 758                                                                                           47[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 759                                                                                           48[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 760                                                                                           49[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 761                                                                                            5[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 762                                                                                           50[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 763                                                                                            6[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 764                                                                                            7[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 765                                                                                            8[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 766                                                                                            9[-] HYBL=Hybrid level; Particulate matter (coarse) [10^-6g/m^3]
#> 767                                                                                              1[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 768                                                                                             10[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 769                                                                                             11[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 770                                                                                             12[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 771                                                                                             13[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 772                                                                                             14[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 773                                                                                             15[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 774                                                                                             16[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 775                                                                                             17[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 776                                                                                             18[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 777                                                                                             19[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 778                                                                                              2[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 779                                                                                             20[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 780                                                                                             21[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 781                                                                                             22[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 782                                                                                             23[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 783                                                                                             24[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 784                                                                                             25[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 785                                                                                             26[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 786                                                                                             27[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 787                                                                                             28[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 788                                                                                             29[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 789                                                                                              3[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 790                                                                                             30[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 791                                                                                             31[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 792                                                                                             32[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 793                                                                                             33[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 794                                                                                             34[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 795                                                                                             35[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 796                                                                                             36[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 797                                                                                             37[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 798                                                                                             38[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 799                                                                                             39[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 800                                                                                              4[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 801                                                                                             40[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 802                                                                                             41[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 803                                                                                             42[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 804                                                                                             43[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 805                                                                                             44[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 806                                                                                             45[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 807                                                                                             46[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 808                                                                                             47[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 809                                                                                             48[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 810                                                                                             49[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 811                                                                                              5[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 812                                                                                             50[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 813                                                                                              6[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 814                                                                                              7[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 815                                                                                              8[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 816                                                                                              9[-] HYBL=Hybrid level; Particulate matter (fine) [10^-6g/m^3]
#> 817                                                                                    2[m] HTGL=Specified height level above ground; Potential temperature [C]
#> 818                                                                                                SFC=Ground or water surface; Precipitation rate [kg/(m^2 s)]
#> 819                                                                                                            0DEG=Level of 0 degree C isotherm; Pressure [Pa]
#> 820                                                                                                                         CBL=Cloud base level; Pressure [Pa]
#> 821                                                                                                                      CTL=Level of cloud tops; Pressure [Pa]
#> 822                                                                                                     HTFL=Highest tropospheric freezing level; Pressure [Pa]
#> 823                                                                                                                       1[-] HYBL=Hybrid level; Pressure [Pa]
#> 824                                                                                                                      10[-] HYBL=Hybrid level; Pressure [Pa]
#> 825                                                                                                                      11[-] HYBL=Hybrid level; Pressure [Pa]
#> 826                                                                                                                      12[-] HYBL=Hybrid level; Pressure [Pa]
#> 827                                                                                                                      13[-] HYBL=Hybrid level; Pressure [Pa]
#> 828                                                                                                                      14[-] HYBL=Hybrid level; Pressure [Pa]
#> 829                                                                                                                      15[-] HYBL=Hybrid level; Pressure [Pa]
#> 830                                                                                                                      16[-] HYBL=Hybrid level; Pressure [Pa]
#> 831                                                                                                                      17[-] HYBL=Hybrid level; Pressure [Pa]
#> 832                                                                                                                      18[-] HYBL=Hybrid level; Pressure [Pa]
#> 833                                                                                                                      19[-] HYBL=Hybrid level; Pressure [Pa]
#> 834                                                                                                                       2[-] HYBL=Hybrid level; Pressure [Pa]
#> 835                                                                                                                      20[-] HYBL=Hybrid level; Pressure [Pa]
#> 836                                                                                                                      21[-] HYBL=Hybrid level; Pressure [Pa]
#> 837                                                                                                                      22[-] HYBL=Hybrid level; Pressure [Pa]
#> 838                                                                                                                      23[-] HYBL=Hybrid level; Pressure [Pa]
#> 839                                                                                                                      24[-] HYBL=Hybrid level; Pressure [Pa]
#> 840                                                                                                                      25[-] HYBL=Hybrid level; Pressure [Pa]
#> 841                                                                                                                      26[-] HYBL=Hybrid level; Pressure [Pa]
#> 842                                                                                                                      27[-] HYBL=Hybrid level; Pressure [Pa]
#> 843                                                                                                                      28[-] HYBL=Hybrid level; Pressure [Pa]
#> 844                                                                                                                      29[-] HYBL=Hybrid level; Pressure [Pa]
#> 845                                                                                                                       3[-] HYBL=Hybrid level; Pressure [Pa]
#> 846                                                                                                                      30[-] HYBL=Hybrid level; Pressure [Pa]
#> 847                                                                                                                      31[-] HYBL=Hybrid level; Pressure [Pa]
#> 848                                                                                                                      32[-] HYBL=Hybrid level; Pressure [Pa]
#> 849                                                                                                                      33[-] HYBL=Hybrid level; Pressure [Pa]
#> 850                                                                                                                      34[-] HYBL=Hybrid level; Pressure [Pa]
#> 851                                                                                                                      35[-] HYBL=Hybrid level; Pressure [Pa]
#> 852                                                                                                                      36[-] HYBL=Hybrid level; Pressure [Pa]
#> 853                                                                                                                      37[-] HYBL=Hybrid level; Pressure [Pa]
#> 854                                                                                                                      38[-] HYBL=Hybrid level; Pressure [Pa]
#> 855                                                                                                                      39[-] HYBL=Hybrid level; Pressure [Pa]
#> 856                                                                                                                       4[-] HYBL=Hybrid level; Pressure [Pa]
#> 857                                                                                                                      40[-] HYBL=Hybrid level; Pressure [Pa]
#> 858                                                                                                                      41[-] HYBL=Hybrid level; Pressure [Pa]
#> 859                                                                                                                      42[-] HYBL=Hybrid level; Pressure [Pa]
#> 860                                                                                                                      43[-] HYBL=Hybrid level; Pressure [Pa]
#> 861                                                                                                                      44[-] HYBL=Hybrid level; Pressure [Pa]
#> 862                                                                                                                      45[-] HYBL=Hybrid level; Pressure [Pa]
#> 863                                                                                                                      46[-] HYBL=Hybrid level; Pressure [Pa]
#> 864                                                                                                                      47[-] HYBL=Hybrid level; Pressure [Pa]
#> 865                                                                                                                      48[-] HYBL=Hybrid level; Pressure [Pa]
#> 866                                                                                                                      49[-] HYBL=Hybrid level; Pressure [Pa]
#> 867                                                                                                                       5[-] HYBL=Hybrid level; Pressure [Pa]
#> 868                                                                                                                      50[-] HYBL=Hybrid level; Pressure [Pa]
#> 869                                                                                                                       6[-] HYBL=Hybrid level; Pressure [Pa]
#> 870                                                                                                                       7[-] HYBL=Hybrid level; Pressure [Pa]
#> 871                                                                                                                       8[-] HYBL=Hybrid level; Pressure [Pa]
#> 872                                                                                                                       9[-] HYBL=Hybrid level; Pressure [Pa]
#> 873                                                                                                                  SFC=Ground or water surface; Pressure [Pa]
#> 874                                                                        EATM=Entire atmosphere (considered as a single layer); Precipitable water [kg/(m^2)]
#> 875                                                                                         EATM=Entire Atmosphere; Maximum / Composite radar reflectivity [dB]
#> 876                                                                           1000[m] HTGL=Specified height level above ground; Derived radar reflectivity [dB]
#> 877                                                                                               263[K] TMPL=Isothermal level; Derived radar reflectivity [dB]
#> 878                                                                           4000[m] HTGL=Specified height level above ground; Derived radar reflectivity [dB]
#> 879                                                                                1000-0[m] HTGL=Specified height level above ground; Relative vorticity [1/s]
#> 880                                                                                2000-0[m] HTGL=Specified height level above ground; Relative vorticity [1/s]
#> 881                                                                                                                       CTL=Level of cloud tops; Echo Top [m]
#> 882                                                                            EATM=Entire Atmosphere; Relative Humidity with Respect to Precipitable Water [%]
#> 883                                                                                                    0DEG=Level of 0 degree C isotherm; Relative humidity [%]
#> 884                                                                                                     100000[Pa] ISBL=Isobaric surface; Relative humidity [%]
#> 885                                                                                                      10000[Pa] ISBL=Isobaric surface; Relative humidity [%]
#> 886                                                                                                     101320[Pa] ISBL=Isobaric surface; Relative humidity [%]
#> 887                                                                                                      12500[Pa] ISBL=Isobaric surface; Relative humidity [%]
#> 888                                                                                                      15000[Pa] ISBL=Isobaric surface; Relative humidity [%]
#> 889                                                                                                      17500[Pa] ISBL=Isobaric surface; Relative humidity [%]
#> 890                                                                                                      20000[Pa] ISBL=Isobaric surface; Relative humidity [%]
#> 891                                                                                                      22500[Pa] ISBL=Isobaric surface; Relative humidity [%]
#> 892                                                                                                      25000[Pa] ISBL=Isobaric surface; Relative humidity [%]
#> 893                                                                                                      27500[Pa] ISBL=Isobaric surface; Relative humidity [%]
#> 894                                                                                        2[m] HTGL=Specified height level above ground; Relative humidity [%]
#> 895                                                                                                      30000[Pa] ISBL=Isobaric surface; Relative humidity [%]
#> 896                                                                                                      32500[Pa] ISBL=Isobaric surface; Relative humidity [%]
#> 897                                                                                                      35000[Pa] ISBL=Isobaric surface; Relative humidity [%]
#> 898                                                                                                      37500[Pa] ISBL=Isobaric surface; Relative humidity [%]
#> 899                                                                                                      40000[Pa] ISBL=Isobaric surface; Relative humidity [%]
#> 900                                                                                                      42500[Pa] ISBL=Isobaric surface; Relative humidity [%]
#> 901                                                                                                      45000[Pa] ISBL=Isobaric surface; Relative humidity [%]
#> 902                                                                                                      47500[Pa] ISBL=Isobaric surface; Relative humidity [%]
#> 903                                                                                                      50000[Pa] ISBL=Isobaric surface; Relative humidity [%]
#> 904                                                                                                       5000[Pa] ISBL=Isobaric surface; Relative humidity [%]
#> 905                                                                                                      52500[Pa] ISBL=Isobaric surface; Relative humidity [%]
#> 906                                                                                                      55000[Pa] ISBL=Isobaric surface; Relative humidity [%]
#> 907                                                                                                      57500[Pa] ISBL=Isobaric surface; Relative humidity [%]
#> 908                                                                                                      60000[Pa] ISBL=Isobaric surface; Relative humidity [%]
#> 909                                                                                                      62500[Pa] ISBL=Isobaric surface; Relative humidity [%]
#> 910                                                                                                      65000[Pa] ISBL=Isobaric surface; Relative humidity [%]
#> 911                                                                                                      67500[Pa] ISBL=Isobaric surface; Relative humidity [%]
#> 912                                                                                                      70000[Pa] ISBL=Isobaric surface; Relative humidity [%]
#> 913                                                                                                      72500[Pa] ISBL=Isobaric surface; Relative humidity [%]
#> 914                                                                                                      75000[Pa] ISBL=Isobaric surface; Relative humidity [%]
#> 915                                                                                                       7500[Pa] ISBL=Isobaric surface; Relative humidity [%]
#> 916                                                                                                      77500[Pa] ISBL=Isobaric surface; Relative humidity [%]
#> 917                                                                                                      80000[Pa] ISBL=Isobaric surface; Relative humidity [%]
#> 918                                                                                                      82500[Pa] ISBL=Isobaric surface; Relative humidity [%]
#> 919                                                                                                      85000[Pa] ISBL=Isobaric surface; Relative humidity [%]
#> 920                                                                                                      87500[Pa] ISBL=Isobaric surface; Relative humidity [%]
#> 921                                                                                                      90000[Pa] ISBL=Isobaric surface; Relative humidity [%]
#> 922                                                                                                      92500[Pa] ISBL=Isobaric surface; Relative humidity [%]
#> 923                                                                                                      95000[Pa] ISBL=Isobaric surface; Relative humidity [%]
#> 924                                                                                                      97500[Pa] ISBL=Isobaric surface; Relative humidity [%]
#> 925                                                                                             HTFL=Highest tropospheric freezing level; Relative humidity [%]
#> 926                                                                                                 100000[Pa] ISBL=Isobaric surface; Rain mixing ratio [kg/kg]
#> 927                                                                                                  10000[Pa] ISBL=Isobaric surface; Rain mixing ratio [kg/kg]
#> 928                                                                                                 101320[Pa] ISBL=Isobaric surface; Rain mixing ratio [kg/kg]
#> 929                                                                                                  12500[Pa] ISBL=Isobaric surface; Rain mixing ratio [kg/kg]
#> 930                                                                                                  15000[Pa] ISBL=Isobaric surface; Rain mixing ratio [kg/kg]
#> 931                                                                                                  17500[Pa] ISBL=Isobaric surface; Rain mixing ratio [kg/kg]
#> 932                                                                                                  20000[Pa] ISBL=Isobaric surface; Rain mixing ratio [kg/kg]
#> 933                                                                                                  22500[Pa] ISBL=Isobaric surface; Rain mixing ratio [kg/kg]
#> 934                                                                                                  25000[Pa] ISBL=Isobaric surface; Rain mixing ratio [kg/kg]
#> 935                                                                                                  27500[Pa] ISBL=Isobaric surface; Rain mixing ratio [kg/kg]
#> 936                                                                                                  30000[Pa] ISBL=Isobaric surface; Rain mixing ratio [kg/kg]
#> 937                                                                                                  32500[Pa] ISBL=Isobaric surface; Rain mixing ratio [kg/kg]
#> 938                                                                                                  35000[Pa] ISBL=Isobaric surface; Rain mixing ratio [kg/kg]
#> 939                                                                                                  37500[Pa] ISBL=Isobaric surface; Rain mixing ratio [kg/kg]
#> 940                                                                                                  40000[Pa] ISBL=Isobaric surface; Rain mixing ratio [kg/kg]
#> 941                                                                                                  42500[Pa] ISBL=Isobaric surface; Rain mixing ratio [kg/kg]
#> 942                                                                                                  45000[Pa] ISBL=Isobaric surface; Rain mixing ratio [kg/kg]
#> 943                                                                                                  47500[Pa] ISBL=Isobaric surface; Rain mixing ratio [kg/kg]
#> 944                                                                                                  50000[Pa] ISBL=Isobaric surface; Rain mixing ratio [kg/kg]
#> 945                                                                                                   5000[Pa] ISBL=Isobaric surface; Rain mixing ratio [kg/kg]
#> 946                                                                                                  52500[Pa] ISBL=Isobaric surface; Rain mixing ratio [kg/kg]
#> 947                                                                                                  55000[Pa] ISBL=Isobaric surface; Rain mixing ratio [kg/kg]
#> 948                                                                                                  57500[Pa] ISBL=Isobaric surface; Rain mixing ratio [kg/kg]
#> 949                                                                                                  60000[Pa] ISBL=Isobaric surface; Rain mixing ratio [kg/kg]
#> 950                                                                                                  62500[Pa] ISBL=Isobaric surface; Rain mixing ratio [kg/kg]
#> 951                                                                                                  65000[Pa] ISBL=Isobaric surface; Rain mixing ratio [kg/kg]
#> 952                                                                                                  67500[Pa] ISBL=Isobaric surface; Rain mixing ratio [kg/kg]
#> 953                                                                                                  70000[Pa] ISBL=Isobaric surface; Rain mixing ratio [kg/kg]
#> 954                                                                                                  72500[Pa] ISBL=Isobaric surface; Rain mixing ratio [kg/kg]
#> 955                                                                                                  75000[Pa] ISBL=Isobaric surface; Rain mixing ratio [kg/kg]
#> 956                                                                                                   7500[Pa] ISBL=Isobaric surface; Rain mixing ratio [kg/kg]
#> 957                                                                                                  77500[Pa] ISBL=Isobaric surface; Rain mixing ratio [kg/kg]
#> 958                                                                                                  80000[Pa] ISBL=Isobaric surface; Rain mixing ratio [kg/kg]
#> 959                                                                                                  82500[Pa] ISBL=Isobaric surface; Rain mixing ratio [kg/kg]
#> 960                                                                                                  85000[Pa] ISBL=Isobaric surface; Rain mixing ratio [kg/kg]
#> 961                                                                                                  87500[Pa] ISBL=Isobaric surface; Rain mixing ratio [kg/kg]
#> 962                                                                                                  90000[Pa] ISBL=Isobaric surface; Rain mixing ratio [kg/kg]
#> 963                                                                                                  92500[Pa] ISBL=Isobaric surface; Rain mixing ratio [kg/kg]
#> 964                                                                                                  95000[Pa] ISBL=Isobaric surface; Rain mixing ratio [kg/kg]
#> 965                                                                                                  97500[Pa] ISBL=Isobaric surface; Rain mixing ratio [kg/kg]
#> 966                                                                                                           1[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 967                                                                                                          10[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 968                                                                                                          11[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 969                                                                                                          12[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 970                                                                                                          13[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 971                                                                                                          14[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 972                                                                                                          15[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 973                                                                                                          16[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 974                                                                                                          17[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 975                                                                                                          18[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 976                                                                                                          19[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 977                                                                                                           2[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 978                                                                                                          20[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 979                                                                                                          21[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 980                                                                                                          22[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 981                                                                                                          23[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 982                                                                                                          24[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 983                                                                                                          25[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 984                                                                                                          26[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 985                                                                                                          27[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 986                                                                                                          28[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 987                                                                                                          29[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 988                                                                                                           3[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 989                                                                                                          30[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 990                                                                                                          31[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 991                                                                                                          32[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 992                                                                                                          33[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 993                                                                                                          34[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 994                                                                                                          35[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 995                                                                                                          36[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 996                                                                                                          37[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 997                                                                                                          38[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 998                                                                                                          39[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 999                                                                                                           4[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 1000                                                                                                         40[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 1001                                                                                                         41[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 1002                                                                                                         42[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 1003                                                                                                         43[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 1004                                                                                                         44[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 1005                                                                                                         45[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 1006                                                                                                         46[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 1007                                                                                                         47[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 1008                                                                                                         48[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 1009                                                                                                         49[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 1010                                                                                                          5[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 1011                                                                                                         50[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 1012                                                                                                          6[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 1013                                                                                                          7[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 1014                                                                                                          8[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 1015                                                                                                          9[-] HYBL=Hybrid level; Rain mixing ratio [kg/kg]
#> 1016                                                                NTAT=Nominal top of atmosphere; Simulated Brightness Temperature for GOES 11, Channel 3 [C]
#> 1017                                                                NTAT=Nominal top of atmosphere; Simulated Brightness Temperature for GOES 11, Channel 4 [C]
#> 1018                                                                NTAT=Nominal top of atmosphere; Simulated Brightness Temperature for GOES 12, Channel 3 [C]
#> 1019                                                                NTAT=Nominal top of atmosphere; Simulated Brightness Temperature for GOES 12, Channel 4 [C]
#> 1020                                                                                                         SFC=Ground or water surface; Surface roughness [m]
#> 1021                                                                                              SFC=Ground or water surface; Sensible heat net flux [W/(m^2)]
#> 1022                                                                                                100000[Pa] ISBL=Isobaric surface; Snow mixing ratio [kg/kg]
#> 1023                                                                                                 10000[Pa] ISBL=Isobaric surface; Snow mixing ratio [kg/kg]
#> 1024                                                                                                101320[Pa] ISBL=Isobaric surface; Snow mixing ratio [kg/kg]
#> 1025                                                                                                 12500[Pa] ISBL=Isobaric surface; Snow mixing ratio [kg/kg]
#> 1026                                                                                                 15000[Pa] ISBL=Isobaric surface; Snow mixing ratio [kg/kg]
#> 1027                                                                                                 17500[Pa] ISBL=Isobaric surface; Snow mixing ratio [kg/kg]
#> 1028                                                                                                 20000[Pa] ISBL=Isobaric surface; Snow mixing ratio [kg/kg]
#> 1029                                                                                                 22500[Pa] ISBL=Isobaric surface; Snow mixing ratio [kg/kg]
#> 1030                                                                                                 25000[Pa] ISBL=Isobaric surface; Snow mixing ratio [kg/kg]
#> 1031                                                                                                 27500[Pa] ISBL=Isobaric surface; Snow mixing ratio [kg/kg]
#> 1032                                                                                                 30000[Pa] ISBL=Isobaric surface; Snow mixing ratio [kg/kg]
#> 1033                                                                                                 32500[Pa] ISBL=Isobaric surface; Snow mixing ratio [kg/kg]
#> 1034                                                                                                 35000[Pa] ISBL=Isobaric surface; Snow mixing ratio [kg/kg]
#> 1035                                                                                                 37500[Pa] ISBL=Isobaric surface; Snow mixing ratio [kg/kg]
#> 1036                                                                                                 40000[Pa] ISBL=Isobaric surface; Snow mixing ratio [kg/kg]
#> 1037                                                                                                 42500[Pa] ISBL=Isobaric surface; Snow mixing ratio [kg/kg]
#> 1038                                                                                                 45000[Pa] ISBL=Isobaric surface; Snow mixing ratio [kg/kg]
#> 1039                                                                                                 47500[Pa] ISBL=Isobaric surface; Snow mixing ratio [kg/kg]
#> 1040                                                                                                 50000[Pa] ISBL=Isobaric surface; Snow mixing ratio [kg/kg]
#> 1041                                                                                                  5000[Pa] ISBL=Isobaric surface; Snow mixing ratio [kg/kg]
#> 1042                                                                                                 52500[Pa] ISBL=Isobaric surface; Snow mixing ratio [kg/kg]
#> 1043                                                                                                 55000[Pa] ISBL=Isobaric surface; Snow mixing ratio [kg/kg]
#> 1044                                                                                                 57500[Pa] ISBL=Isobaric surface; Snow mixing ratio [kg/kg]
#> 1045                                                                                                 60000[Pa] ISBL=Isobaric surface; Snow mixing ratio [kg/kg]
#> 1046                                                                                                 62500[Pa] ISBL=Isobaric surface; Snow mixing ratio [kg/kg]
#> 1047                                                                                                 65000[Pa] ISBL=Isobaric surface; Snow mixing ratio [kg/kg]
#> 1048                                                                                                 67500[Pa] ISBL=Isobaric surface; Snow mixing ratio [kg/kg]
#> 1049                                                                                                 70000[Pa] ISBL=Isobaric surface; Snow mixing ratio [kg/kg]
#> 1050                                                                                                 72500[Pa] ISBL=Isobaric surface; Snow mixing ratio [kg/kg]
#> 1051                                                                                                 75000[Pa] ISBL=Isobaric surface; Snow mixing ratio [kg/kg]
#> 1052                                                                                                  7500[Pa] ISBL=Isobaric surface; Snow mixing ratio [kg/kg]
#> 1053                                                                                                 77500[Pa] ISBL=Isobaric surface; Snow mixing ratio [kg/kg]
#> 1054                                                                                                 80000[Pa] ISBL=Isobaric surface; Snow mixing ratio [kg/kg]
#> 1055                                                                                                 82500[Pa] ISBL=Isobaric surface; Snow mixing ratio [kg/kg]
#> 1056                                                                                                 85000[Pa] ISBL=Isobaric surface; Snow mixing ratio [kg/kg]
#> 1057                                                                                                 87500[Pa] ISBL=Isobaric surface; Snow mixing ratio [kg/kg]
#> 1058                                                                                                 90000[Pa] ISBL=Isobaric surface; Snow mixing ratio [kg/kg]
#> 1059                                                                                                 92500[Pa] ISBL=Isobaric surface; Snow mixing ratio [kg/kg]
#> 1060                                                                                                 95000[Pa] ISBL=Isobaric surface; Snow mixing ratio [kg/kg]
#> 1061                                                                                                 97500[Pa] ISBL=Isobaric surface; Snow mixing ratio [kg/kg]
#> 1062                                                                                                          1[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1063                                                                                                         10[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1064                                                                                                         11[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1065                                                                                                         12[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1066                                                                                                         13[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1067                                                                                                         14[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1068                                                                                                         15[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1069                                                                                                         16[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1070                                                                                                         17[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1071                                                                                                         18[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1072                                                                                                         19[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1073                                                                                                          2[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1074                                                                                                         20[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1075                                                                                                         21[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1076                                                                                                         22[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1077                                                                                                         23[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1078                                                                                                         24[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1079                                                                                                         25[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1080                                                                                                         26[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1081                                                                                                         27[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1082                                                                                                         28[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1083                                                                                                         29[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1084                                                                                                          3[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1085                                                                                                         30[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1086                                                                                                         31[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1087                                                                                                         32[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1088                                                                                                         33[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1089                                                                                                         34[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1090                                                                                                         35[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1091                                                                                                         36[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1092                                                                                                         37[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1093                                                                                                         38[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1094                                                                                                         39[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1095                                                                                                          4[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1096                                                                                                         40[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1097                                                                                                         41[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1098                                                                                                         42[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1099                                                                                                         43[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1100                                                                                                         44[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1101                                                                                                         45[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1102                                                                                                         46[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1103                                                                                                         47[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1104                                                                                                         48[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1105                                                                                                         49[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1106                                                                                                          5[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1107                                                                                                         50[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1108                                                                                                          6[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1109                                                                                                          7[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1110                                                                                                          8[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1111                                                                                                          9[-] HYBL=Hybrid level; Snow mixing ratio [kg/kg]
#> 1112                                                                                                                SFC=Ground or water surface; Snow depth [m]
#> 1113                                                                                                                SFC=Ground or water surface; Snow cover [%]
#> 1114                                                                    0.01-0.01[m] DBLL=Depth below land surface; Volumetric Soil Moisture Content [Fraction]
#> 1115                                                                    0.04-0.04[m] DBLL=Depth below land surface; Volumetric Soil Moisture Content [Fraction]
#> 1116                                                                      0.1-0.1[m] DBLL=Depth below land surface; Volumetric Soil Moisture Content [Fraction]
#> 1117                                                                      0.3-0.3[m] DBLL=Depth below land surface; Volumetric Soil Moisture Content [Fraction]
#> 1118                                                                      0.6-0.6[m] DBLL=Depth below land surface; Volumetric Soil Moisture Content [Fraction]
#> 1119                                                                          0-0[m] DBLL=Depth below land surface; Volumetric Soil Moisture Content [Fraction]
#> 1120                                                                      1.6-1.6[m] DBLL=Depth below land surface; Volumetric Soil Moisture Content [Fraction]
#> 1121                                                                          1-1[m] DBLL=Depth below land surface; Volumetric Soil Moisture Content [Fraction]
#> 1122                                                                          3-3[m] DBLL=Depth below land surface; Volumetric Soil Moisture Content [Fraction]
#> 1123                                                                                                100000[Pa] ISBL=Isobaric surface; Specific humidity [kg/kg]
#> 1124                                                                                                 10000[Pa] ISBL=Isobaric surface; Specific humidity [kg/kg]
#> 1125                                                                                                101320[Pa] ISBL=Isobaric surface; Specific humidity [kg/kg]
#> 1126                                                                                                 12500[Pa] ISBL=Isobaric surface; Specific humidity [kg/kg]
#> 1127                                                                                                 15000[Pa] ISBL=Isobaric surface; Specific humidity [kg/kg]
#> 1128                                                                                                 17500[Pa] ISBL=Isobaric surface; Specific humidity [kg/kg]
#> 1129                                                                                                 20000[Pa] ISBL=Isobaric surface; Specific humidity [kg/kg]
#> 1130                                                                                                 22500[Pa] ISBL=Isobaric surface; Specific humidity [kg/kg]
#> 1131                                                                                                 25000[Pa] ISBL=Isobaric surface; Specific humidity [kg/kg]
#> 1132                                                                                                 27500[Pa] ISBL=Isobaric surface; Specific humidity [kg/kg]
#> 1133                                                                                   2[m] HTGL=Specified height level above ground; Specific humidity [kg/kg]
#> 1134                                                                                                 30000[Pa] ISBL=Isobaric surface; Specific humidity [kg/kg]
#> 1135                                                                                                 32500[Pa] ISBL=Isobaric surface; Specific humidity [kg/kg]
#> 1136                                                                                                 35000[Pa] ISBL=Isobaric surface; Specific humidity [kg/kg]
#> 1137                                                                                                 37500[Pa] ISBL=Isobaric surface; Specific humidity [kg/kg]
#> 1138                                                                                                 40000[Pa] ISBL=Isobaric surface; Specific humidity [kg/kg]
#> 1139                                                                                                 42500[Pa] ISBL=Isobaric surface; Specific humidity [kg/kg]
#> 1140                                                                                                 45000[Pa] ISBL=Isobaric surface; Specific humidity [kg/kg]
#> 1141                                                                                                 47500[Pa] ISBL=Isobaric surface; Specific humidity [kg/kg]
#> 1142                                                                                                 50000[Pa] ISBL=Isobaric surface; Specific humidity [kg/kg]
#> 1143                                                                                                  5000[Pa] ISBL=Isobaric surface; Specific humidity [kg/kg]
#> 1144                                                                                                 52500[Pa] ISBL=Isobaric surface; Specific humidity [kg/kg]
#> 1145                                                                                                 55000[Pa] ISBL=Isobaric surface; Specific humidity [kg/kg]
#> 1146                                                                                                 57500[Pa] ISBL=Isobaric surface; Specific humidity [kg/kg]
#> 1147                                                                                                 60000[Pa] ISBL=Isobaric surface; Specific humidity [kg/kg]
#> 1148                                                                                                 62500[Pa] ISBL=Isobaric surface; Specific humidity [kg/kg]
#> 1149                                                                                                 65000[Pa] ISBL=Isobaric surface; Specific humidity [kg/kg]
#> 1150                                                                                                 67500[Pa] ISBL=Isobaric surface; Specific humidity [kg/kg]
#> 1151                                                                                                 70000[Pa] ISBL=Isobaric surface; Specific humidity [kg/kg]
#> 1152                                                                                                 72500[Pa] ISBL=Isobaric surface; Specific humidity [kg/kg]
#> 1153                                                                                                 75000[Pa] ISBL=Isobaric surface; Specific humidity [kg/kg]
#> 1154                                                                                                  7500[Pa] ISBL=Isobaric surface; Specific humidity [kg/kg]
#> 1155                                                                                                 77500[Pa] ISBL=Isobaric surface; Specific humidity [kg/kg]
#> 1156                                                                                                 80000[Pa] ISBL=Isobaric surface; Specific humidity [kg/kg]
#> 1157                                                                                                 82500[Pa] ISBL=Isobaric surface; Specific humidity [kg/kg]
#> 1158                                                                                                 85000[Pa] ISBL=Isobaric surface; Specific humidity [kg/kg]
#> 1159                                                                                                 87500[Pa] ISBL=Isobaric surface; Specific humidity [kg/kg]
#> 1160                                                                                                 90000[Pa] ISBL=Isobaric surface; Specific humidity [kg/kg]
#> 1161                                                                                                 92500[Pa] ISBL=Isobaric surface; Specific humidity [kg/kg]
#> 1162                                                                                                 95000[Pa] ISBL=Isobaric surface; Specific humidity [kg/kg]
#> 1163                                                                                                 97500[Pa] ISBL=Isobaric surface; Specific humidity [kg/kg]
#> 1164                                                                                                          1[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1165                                                                                                         10[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1166                                                                                                         11[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1167                                                                                                         12[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1168                                                                                                         13[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1169                                                                                                         14[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1170                                                                                                         15[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1171                                                                                                         16[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1172                                                                                                         17[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1173                                                                                                         18[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1174                                                                                                         19[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1175                                                                                                          2[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1176                                                                                                         20[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1177                                                                                                         21[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1178                                                                                                         22[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1179                                                                                                         23[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1180                                                                                                         24[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1181                                                                                                         25[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1182                                                                                                         26[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1183                                                                                                         27[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1184                                                                                                         28[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1185                                                                                                         29[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1186                                                                                                          3[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1187                                                                                                         30[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1188                                                                                                         31[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1189                                                                                                         32[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1190                                                                                                         33[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1191                                                                                                         34[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1192                                                                                                         35[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1193                                                                                                         36[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1194                                                                                                         37[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1195                                                                                                         38[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1196                                                                                                         39[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1197                                                                                                          4[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1198                                                                                                         40[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1199                                                                                                         41[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1200                                                                                                         42[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1201                                                                                                         43[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1202                                                                                                         44[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1203                                                                                                         45[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1204                                                                                                         46[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1205                                                                                                         47[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1206                                                                                                         48[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1207                                                                                                         49[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1208                                                                                                          5[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1209                                                                                                         50[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1210                                                                                                          6[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1211                                                                                                          7[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1212                                                                                                          8[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1213                                                                                                          9[-] HYBL=Hybrid level; Specific humidity [kg/kg]
#> 1214                                                                                      1[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1215                                                                                     10[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1216                                                                                     11[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1217                                                                                     12[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1218                                                                                     13[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1219                                                                                     14[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1220                                                                                     15[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1221                                                                                     16[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1222                                                                                     17[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1223                                                                                     18[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1224                                                                                     19[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1225                                                                                      2[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1226                                                                                     20[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1227                                                                                     21[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1228                                                                                     22[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1229                                                                                     23[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1230                                                                                     24[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1231                                                                                     25[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1232                                                                                     26[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1233                                                                                     27[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1234                                                                                     28[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1235                                                                                     29[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1236                                                                                      3[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1237                                                                                     30[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1238                                                                                     31[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1239                                                                                     32[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1240                                                                                     33[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1241                                                                                     34[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1242                                                                                     35[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1243                                                                                     36[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1244                                                                                     37[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1245                                                                                     38[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1246                                                                                     39[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1247                                                                                      4[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1248                                                                                     40[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1249                                                                                     41[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1250                                                                                     42[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1251                                                                                     43[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1252                                                                                     44[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1253                                                                                     45[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1254                                                                                     46[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1255                                                                                     47[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1256                                                                                     48[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1257                                                                                     49[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1258                                                                                      5[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1259                                                                                     50[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1260                                                                                      6[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1261                                                                                      7[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1262                                                                                      8[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1263                                                                                      9[-] HYBL=Hybrid level; Specific Number Concentration of Rain [kg^-1]
#> 1264                                                                                               SFC=Ground or water surface; Storm surface runoff [kg/(m^2)]
#> 1265                                                                                                      BCY=Boundary layer cloud level; Total cloud cover [%]
#> 1266                                                                                                              EATM=Entire Atmosphere; Total cloud cover [%]
#> 1267                                                             EATM=Entire atmosphere (considered as a single layer); Total Column Integrate Graupel [kg/m^2]
#> 1268                                                                                                    1[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1269                                                                                                   10[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1270                                                                                                   11[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1271                                                                                                   12[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1272                                                                                                   13[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1273                                                                                                   14[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1274                                                                                                   15[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1275                                                                                                   16[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1276                                                                                                   17[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1277                                                                                                   18[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1278                                                                                                   19[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1279                                                                                                    2[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1280                                                                                                   20[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1281                                                                                                   21[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1282                                                                                                   22[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1283                                                                                                   23[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1284                                                                                                   24[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1285                                                                                                   25[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1286                                                                                                   26[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1287                                                                                                   27[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1288                                                                                                   28[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1289                                                                                                   29[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1290                                                                                                    3[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1291                                                                                                   30[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1292                                                                                                   31[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1293                                                                                                   32[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1294                                                                                                   33[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1295                                                                                                   34[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1296                                                                                                   35[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1297                                                                                                   36[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1298                                                                                                   37[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1299                                                                                                   38[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1300                                                                                                   39[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1301                                                                                                    4[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1302                                                                                                   40[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1303                                                                                                   41[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1304                                                                                                   42[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1305                                                                                                   43[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1306                                                                                                   44[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1307                                                                                                   45[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1308                                                                                                   46[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1309                                                                                                   47[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1310                                                                                                   48[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1311                                                                                                   49[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1312                                                                                                    5[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1313                                                                                                   50[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1314                                                                                                    6[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1315                                                                                                    7[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1316                                                                                                    8[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1317                                                                                                    9[-] HYBL=Hybrid level; Turbulent kinetic energy [J/kg]
#> 1318                                                                                                          100000[Pa] ISBL=Isobaric surface; Temperature [C]
#> 1319                                                                                                           10000[Pa] ISBL=Isobaric surface; Temperature [C]
#> 1320                                                                                                          101320[Pa] ISBL=Isobaric surface; Temperature [C]
#> 1321                                                                                                           12500[Pa] ISBL=Isobaric surface; Temperature [C]
#> 1322                                                                                                           15000[Pa] ISBL=Isobaric surface; Temperature [C]
#> 1323                                                                                                           17500[Pa] ISBL=Isobaric surface; Temperature [C]
#> 1324                                                                                                           20000[Pa] ISBL=Isobaric surface; Temperature [C]
#> 1325                                                                                                           22500[Pa] ISBL=Isobaric surface; Temperature [C]
#> 1326                                                                                                           25000[Pa] ISBL=Isobaric surface; Temperature [C]
#> 1327                                                                                                           27500[Pa] ISBL=Isobaric surface; Temperature [C]
#> 1328                                                                                             2[m] HTGL=Specified height level above ground; Temperature [C]
#> 1329                                                                                                           30000[Pa] ISBL=Isobaric surface; Temperature [C]
#> 1330                                                                                                           32500[Pa] ISBL=Isobaric surface; Temperature [C]
#> 1331                                                                                                           35000[Pa] ISBL=Isobaric surface; Temperature [C]
#> 1332                                                                                                           37500[Pa] ISBL=Isobaric surface; Temperature [C]
#> 1333                                                                                                           40000[Pa] ISBL=Isobaric surface; Temperature [C]
#> 1334                                                                                                           42500[Pa] ISBL=Isobaric surface; Temperature [C]
#> 1335                                                                                                           45000[Pa] ISBL=Isobaric surface; Temperature [C]
#> 1336                                                                                                           47500[Pa] ISBL=Isobaric surface; Temperature [C]
#> 1337                                                                                                           50000[Pa] ISBL=Isobaric surface; Temperature [C]
#> 1338                                                                                                            5000[Pa] ISBL=Isobaric surface; Temperature [C]
#> 1339                                                                                                           52500[Pa] ISBL=Isobaric surface; Temperature [C]
#> 1340                                                                                                           55000[Pa] ISBL=Isobaric surface; Temperature [C]
#> 1341                                                                                                           57500[Pa] ISBL=Isobaric surface; Temperature [C]
#> 1342                                                                                                           60000[Pa] ISBL=Isobaric surface; Temperature [C]
#> 1343                                                                                                           62500[Pa] ISBL=Isobaric surface; Temperature [C]
#> 1344                                                                                                           65000[Pa] ISBL=Isobaric surface; Temperature [C]
#> 1345                                                                                                           67500[Pa] ISBL=Isobaric surface; Temperature [C]
#> 1346                                                                                                           70000[Pa] ISBL=Isobaric surface; Temperature [C]
#> 1347                                                                                                           72500[Pa] ISBL=Isobaric surface; Temperature [C]
#> 1348                                                                                                           75000[Pa] ISBL=Isobaric surface; Temperature [C]
#> 1349                                                                                                            7500[Pa] ISBL=Isobaric surface; Temperature [C]
#> 1350                                                                                                           77500[Pa] ISBL=Isobaric surface; Temperature [C]
#> 1351                                                                                                           80000[Pa] ISBL=Isobaric surface; Temperature [C]
#> 1352                                                                                                           82500[Pa] ISBL=Isobaric surface; Temperature [C]
#> 1353                                                                                                           85000[Pa] ISBL=Isobaric surface; Temperature [C]
#> 1354                                                                                                           87500[Pa] ISBL=Isobaric surface; Temperature [C]
#> 1355                                                                                                           90000[Pa] ISBL=Isobaric surface; Temperature [C]
#> 1356                                                                                                           92500[Pa] ISBL=Isobaric surface; Temperature [C]
#> 1357                                                                                                           95000[Pa] ISBL=Isobaric surface; Temperature [C]
#> 1358                                                                                                           97500[Pa] ISBL=Isobaric surface; Temperature [C]
#> 1359                                                                                                                    1[-] HYBL=Hybrid level; Temperature [C]
#> 1360                                                                                                                   10[-] HYBL=Hybrid level; Temperature [C]
#> 1361                                                                                                                   11[-] HYBL=Hybrid level; Temperature [C]
#> 1362                                                                                                                   12[-] HYBL=Hybrid level; Temperature [C]
#> 1363                                                                                                                   13[-] HYBL=Hybrid level; Temperature [C]
#> 1364                                                                                                                   14[-] HYBL=Hybrid level; Temperature [C]
#> 1365                                                                                                                   15[-] HYBL=Hybrid level; Temperature [C]
#> 1366                                                                                                                   16[-] HYBL=Hybrid level; Temperature [C]
#> 1367                                                                                                                   17[-] HYBL=Hybrid level; Temperature [C]
#> 1368                                                                                                                   18[-] HYBL=Hybrid level; Temperature [C]
#> 1369                                                                                                                   19[-] HYBL=Hybrid level; Temperature [C]
#> 1370                                                                                                                    2[-] HYBL=Hybrid level; Temperature [C]
#> 1371                                                                                                                   20[-] HYBL=Hybrid level; Temperature [C]
#> 1372                                                                                                                   21[-] HYBL=Hybrid level; Temperature [C]
#> 1373                                                                                                                   22[-] HYBL=Hybrid level; Temperature [C]
#> 1374                                                                                                                   23[-] HYBL=Hybrid level; Temperature [C]
#> 1375                                                                                                                   24[-] HYBL=Hybrid level; Temperature [C]
#> 1376                                                                                                                   25[-] HYBL=Hybrid level; Temperature [C]
#> 1377                                                                                                                   26[-] HYBL=Hybrid level; Temperature [C]
#> 1378                                                                                                                   27[-] HYBL=Hybrid level; Temperature [C]
#> 1379                                                                                                                   28[-] HYBL=Hybrid level; Temperature [C]
#> 1380                                                                                                                   29[-] HYBL=Hybrid level; Temperature [C]
#> 1381                                                                                                                    3[-] HYBL=Hybrid level; Temperature [C]
#> 1382                                                                                                                   30[-] HYBL=Hybrid level; Temperature [C]
#> 1383                                                                                                                   31[-] HYBL=Hybrid level; Temperature [C]
#> 1384                                                                                                                   32[-] HYBL=Hybrid level; Temperature [C]
#> 1385                                                                                                                   33[-] HYBL=Hybrid level; Temperature [C]
#> 1386                                                                                                                   34[-] HYBL=Hybrid level; Temperature [C]
#> 1387                                                                                                                   35[-] HYBL=Hybrid level; Temperature [C]
#> 1388                                                                                                                   36[-] HYBL=Hybrid level; Temperature [C]
#> 1389                                                                                                                   37[-] HYBL=Hybrid level; Temperature [C]
#> 1390                                                                                                                   38[-] HYBL=Hybrid level; Temperature [C]
#> 1391                                                                                                                   39[-] HYBL=Hybrid level; Temperature [C]
#> 1392                                                                                                                    4[-] HYBL=Hybrid level; Temperature [C]
#> 1393                                                                                                                   40[-] HYBL=Hybrid level; Temperature [C]
#> 1394                                                                                                                   41[-] HYBL=Hybrid level; Temperature [C]
#> 1395                                                                                                                   42[-] HYBL=Hybrid level; Temperature [C]
#> 1396                                                                                                                   43[-] HYBL=Hybrid level; Temperature [C]
#> 1397                                                                                                                   44[-] HYBL=Hybrid level; Temperature [C]
#> 1398                                                                                                                   45[-] HYBL=Hybrid level; Temperature [C]
#> 1399                                                                                                                   46[-] HYBL=Hybrid level; Temperature [C]
#> 1400                                                                                                                   47[-] HYBL=Hybrid level; Temperature [C]
#> 1401                                                                                                                   48[-] HYBL=Hybrid level; Temperature [C]
#> 1402                                                                                                                   49[-] HYBL=Hybrid level; Temperature [C]
#> 1403                                                                                                                    5[-] HYBL=Hybrid level; Temperature [C]
#> 1404                                                                                                                   50[-] HYBL=Hybrid level; Temperature [C]
#> 1405                                                                                                                    6[-] HYBL=Hybrid level; Temperature [C]
#> 1406                                                                                                                    7[-] HYBL=Hybrid level; Temperature [C]
#> 1407                                                                                                                    8[-] HYBL=Hybrid level; Temperature [C]
#> 1408                                                                                                                    9[-] HYBL=Hybrid level; Temperature [C]
#> 1409                                                                                                               SFC=Ground or water surface; Temperature [C]
#> 1410                                                                                           0.01-0.01[m] DBLL=Depth below land surface; Soil temperature [C]
#> 1411                                                                                           0.04-0.04[m] DBLL=Depth below land surface; Soil temperature [C]
#> 1412                                                                                             0.1-0.1[m] DBLL=Depth below land surface; Soil temperature [C]
#> 1413                                                                                             0.3-0.3[m] DBLL=Depth below land surface; Soil temperature [C]
#> 1414                                                                                             0.6-0.6[m] DBLL=Depth below land surface; Soil temperature [C]
#> 1415                                                                                                 0-0[m] DBLL=Depth below land surface; Soil temperature [C]
#> 1416                                                                                             1.6-1.6[m] DBLL=Depth below land surface; Soil temperature [C]
#> 1417                                                                                                 1-1[m] DBLL=Depth below land surface; Soil temperature [C]
#> 1418                                                                                                 3-3[m] DBLL=Depth below land surface; Soil temperature [C]
#> 1419                                                                                                100000[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 1420                                                                                                 10000[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 1421                                                                                                101320[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 1422                                                                                  10[m] HTGL=Specified height level above ground; u-component of wind [m/s]
#> 1423                                                                                                 12500[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 1424                                                                                                 15000[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 1425                                                                                                 17500[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 1426                                                                                                 20000[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 1427                                                                                                 22500[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 1428                                                                                                 25000[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 1429                                                                                                 27500[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 1430                                                                                                 30000[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 1431                                                                                                 32500[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 1432                                                                                                 35000[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 1433                                                                                                 37500[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 1434                                                                                                 40000[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 1435                                                                                                 42500[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 1436                                                                                                 45000[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 1437                                                                                                 47500[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 1438                                                                                                 50000[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 1439                                                                                                  5000[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 1440                                                                                                 52500[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 1441                                                                                                 55000[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 1442                                                                                                 57500[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 1443                                                                                                 60000[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 1444                                                                                                 62500[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 1445                                                                                                 65000[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 1446                                                                                                 67500[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 1447                                                                                                 70000[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 1448                                                                                                 72500[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 1449                                                                                                 75000[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 1450                                                                                                  7500[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 1451                                                                                                 77500[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 1452                                                                                                 80000[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 1453                                                                                  80[m] HTGL=Specified height level above ground; u-component of wind [m/s]
#> 1454                                                                                                 82500[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 1455                                                                                                 85000[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 1456                                                                                                 87500[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 1457                                                                                                 90000[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 1458                                                                                                 92500[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 1459                                                                                                 95000[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 1460                                                                                                 97500[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 1461                                                                                                          1[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1462                                                                                                         10[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1463                                                                                                         11[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1464                                                                                                         12[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1465                                                                                                         13[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1466                                                                                                         14[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1467                                                                                                         15[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1468                                                                                                         16[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1469                                                                                                         17[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1470                                                                                                         18[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1471                                                                                                         19[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1472                                                                                                          2[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1473                                                                                                         20[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1474                                                                                                         21[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1475                                                                                                         22[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1476                                                                                                         23[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1477                                                                                                         24[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1478                                                                                                         25[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1479                                                                                                         26[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1480                                                                                                         27[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1481                                                                                                         28[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1482                                                                                                         29[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1483                                                                                                          3[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1484                                                                                                         30[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1485                                                                                                         31[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1486                                                                                                         32[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1487                                                                                                         33[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1488                                                                                                         34[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1489                                                                                                         35[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1490                                                                                                         36[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1491                                                                                                         37[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1492                                                                                                         38[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1493                                                                                                         39[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1494                                                                                                          4[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1495                                                                                                         40[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1496                                                                                                         41[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1497                                                                                                         42[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1498                                                                                                         43[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1499                                                                                                         44[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1500                                                                                                         45[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1501                                                                                                         46[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1502                                                                                                         47[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1503                                                                                                         48[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1504                                                                                                         49[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1505                                                                                                          5[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1506                                                                                                         50[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1507                                                                                                          6[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1508                                                                                                          7[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1509                                                                                                          8[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1510                                                                                                          9[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 1511                                                                                  NTAT=Nominal top of atmosphere; Upward long-wave radiation flux [W/(m^2)]
#> 1512                                                                                     SFC=Ground or water surface; Upward long-wave radiation flux [W/(m^2)]
#> 1513                                                                          5000-2000[m] HTGL=Specified height level above ground; Updraft Helicity [m^2/s^2]
#> 1514                                                                         0-6000[m] HTGL=Specified height level above ground; U-component storm motion [m/s]
#> 1515                                                                                 NTAT=Nominal top of atmosphere; Upward short-wave radiation flux [W/(m^2)]
#> 1516                                                                                    SFC=Ground or water surface; Upward short-wave radiation flux [W/(m^2)]
#> 1517                                                                                    SFC=Ground or water surface; Visible Beam Downward Solar Flux [W/(m^2)]
#> 1518                                                                                 SFC=Ground or water surface; Visible Diffuse Downward Solar Flux [W/(m^2)]
#> 1519                                                                                                                SFC=Ground or water surface; Vegetation [%]
#> 1520                                                                                                100000[Pa] ISBL=Isobaric surface; v-component of wind [m/s]
#> 1521                                                                                                 10000[Pa] ISBL=Isobaric surface; v-component of wind [m/s]
#> 1522                                                                                                101320[Pa] ISBL=Isobaric surface; v-component of wind [m/s]
#> 1523                                                                                  10[m] HTGL=Specified height level above ground; v-component of wind [m/s]
#> 1524                                                                                                 12500[Pa] ISBL=Isobaric surface; v-component of wind [m/s]
#> 1525                                                                                                 15000[Pa] ISBL=Isobaric surface; v-component of wind [m/s]
#> 1526                                                                                                 17500[Pa] ISBL=Isobaric surface; v-component of wind [m/s]
#> 1527                                                                                                 20000[Pa] ISBL=Isobaric surface; v-component of wind [m/s]
#> 1528                                                                                                 22500[Pa] ISBL=Isobaric surface; v-component of wind [m/s]
#> 1529                                                                                                 25000[Pa] ISBL=Isobaric surface; v-component of wind [m/s]
#> 1530                                                                                                 27500[Pa] ISBL=Isobaric surface; v-component of wind [m/s]
#> 1531                                                                                                 30000[Pa] ISBL=Isobaric surface; v-component of wind [m/s]
#> 1532                                                                                                 32500[Pa] ISBL=Isobaric surface; v-component of wind [m/s]
#> 1533                                                                                                 35000[Pa] ISBL=Isobaric surface; v-component of wind [m/s]
#> 1534                                                                                                 37500[Pa] ISBL=Isobaric surface; v-component of wind [m/s]
#> 1535                                                                                                 40000[Pa] ISBL=Isobaric surface; v-component of wind [m/s]
#> 1536                                                                                                 42500[Pa] ISBL=Isobaric surface; v-component of wind [m/s]
#> 1537                                                                                                 45000[Pa] ISBL=Isobaric surface; v-component of wind [m/s]
#> 1538                                                                                                 47500[Pa] ISBL=Isobaric surface; v-component of wind [m/s]
#> 1539                                                                                                 50000[Pa] ISBL=Isobaric surface; v-component of wind [m/s]
#> 1540                                                                                                  5000[Pa] ISBL=Isobaric surface; v-component of wind [m/s]
#> 1541                                                                                                 52500[Pa] ISBL=Isobaric surface; v-component of wind [m/s]
#> 1542                                                                                                 55000[Pa] ISBL=Isobaric surface; v-component of wind [m/s]
#> 1543                                                                                                 57500[Pa] ISBL=Isobaric surface; v-component of wind [m/s]
#> 1544                                                                                                 60000[Pa] ISBL=Isobaric surface; v-component of wind [m/s]
#> 1545                                                                                                 62500[Pa] ISBL=Isobaric surface; v-component of wind [m/s]
#> 1546                                                                                                 65000[Pa] ISBL=Isobaric surface; v-component of wind [m/s]
#> 1547                                                                                                 67500[Pa] ISBL=Isobaric surface; v-component of wind [m/s]
#> 1548                                                                                                 70000[Pa] ISBL=Isobaric surface; v-component of wind [m/s]
#> 1549                                                                                                 72500[Pa] ISBL=Isobaric surface; v-component of wind [m/s]
#> 1550                                                                                                 75000[Pa] ISBL=Isobaric surface; v-component of wind [m/s]
#> 1551                                                                                                  7500[Pa] ISBL=Isobaric surface; v-component of wind [m/s]
#> 1552                                                                                                 77500[Pa] ISBL=Isobaric surface; v-component of wind [m/s]
#> 1553                                                                                                 80000[Pa] ISBL=Isobaric surface; v-component of wind [m/s]
#> 1554                                                                                  80[m] HTGL=Specified height level above ground; v-component of wind [m/s]
#> 1555                                                                                                 82500[Pa] ISBL=Isobaric surface; v-component of wind [m/s]
#> 1556                                                                                                 85000[Pa] ISBL=Isobaric surface; v-component of wind [m/s]
#> 1557                                                                                                 87500[Pa] ISBL=Isobaric surface; v-component of wind [m/s]
#> 1558                                                                                                 90000[Pa] ISBL=Isobaric surface; v-component of wind [m/s]
#> 1559                                                                                                 92500[Pa] ISBL=Isobaric surface; v-component of wind [m/s]
#> 1560                                                                                                 95000[Pa] ISBL=Isobaric surface; v-component of wind [m/s]
#> 1561                                                                                                 97500[Pa] ISBL=Isobaric surface; v-component of wind [m/s]
#> 1562                                                                                                          1[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1563                                                                                                         10[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1564                                                                                                         11[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1565                                                                                                         12[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1566                                                                                                         13[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1567                                                                                                         14[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1568                                                                                                         15[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1569                                                                                                         16[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1570                                                                                                         17[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1571                                                                                                         18[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1572                                                                                                         19[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1573                                                                                                          2[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1574                                                                                                         20[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1575                                                                                                         21[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1576                                                                                                         22[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1577                                                                                                         23[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1578                                                                                                         24[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1579                                                                                                         25[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1580                                                                                                         26[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1581                                                                                                         27[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1582                                                                                                         28[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1583                                                                                                         29[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1584                                                                                                          3[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1585                                                                                                         30[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1586                                                                                                         31[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1587                                                                                                         32[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1588                                                                                                         33[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1589                                                                                                         34[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1590                                                                                                         35[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1591                                                                                                         36[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1592                                                                                                         37[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1593                                                                                                         38[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1594                                                                                                         39[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1595                                                                                                          4[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1596                                                                                                         40[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1597                                                                                                         41[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1598                                                                                                         42[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1599                                                                                                         43[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1600                                                                                                         44[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1601                                                                                                         45[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1602                                                                                                         46[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1603                                                                                                         47[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1604                                                                                                         48[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1605                                                                                                         49[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1606                                                                                                          5[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1607                                                                                                         50[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1608                                                                                                          6[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1609                                                                                                          7[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1610                                                                                                          8[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1611                                                                                                          9[-] HYBL=Hybrid level; v-component of wind [m/s]
#> 1612                                                                                                       SFC=Ground or water surface; Vegetation Type [0..13]
#> 1613                                                                                                EATM=Entire Atmosphere; Vertically-integrated liquid [kg/m]
#> 1614                                                                                                                SFC=Ground or water surface; Visibility [m]
#> 1615                                                                         0-6000[m] HTGL=Specified height level above ground; V-component storm motion [m/s]
#> 1616                                                                       0-1000[m] HTGL=Specified height level above ground; Vertical u-component shear [1/s]
#> 1617                                                                       0-6000[m] HTGL=Specified height level above ground; Vertical u-component shear [1/s]
#> 1618                                                                       0-1000[m] HTGL=Specified height level above ground; Vertical v-component shear [1/s]
#> 1619                                                                       0-6000[m] HTGL=Specified height level above ground; Vertical v-component shear [1/s]
#> 1620                                                                                      100000[Pa] ISBL=Isobaric surface; Vertical velocity (pressure) [Pa/s]
#> 1621                                                                                       10000[Pa] ISBL=Isobaric surface; Vertical velocity (pressure) [Pa/s]
#> 1622                                                                                      101320[Pa] ISBL=Isobaric surface; Vertical velocity (pressure) [Pa/s]
#> 1623                                                                                       12500[Pa] ISBL=Isobaric surface; Vertical velocity (pressure) [Pa/s]
#> 1624                                                                                       15000[Pa] ISBL=Isobaric surface; Vertical velocity (pressure) [Pa/s]
#> 1625                                                                                       17500[Pa] ISBL=Isobaric surface; Vertical velocity (pressure) [Pa/s]
#> 1626                                                                                       20000[Pa] ISBL=Isobaric surface; Vertical velocity (pressure) [Pa/s]
#> 1627                                                                                       22500[Pa] ISBL=Isobaric surface; Vertical velocity (pressure) [Pa/s]
#> 1628                                                                                       25000[Pa] ISBL=Isobaric surface; Vertical velocity (pressure) [Pa/s]
#> 1629                                                                                       27500[Pa] ISBL=Isobaric surface; Vertical velocity (pressure) [Pa/s]
#> 1630                                                                                       30000[Pa] ISBL=Isobaric surface; Vertical velocity (pressure) [Pa/s]
#> 1631                                                                                       32500[Pa] ISBL=Isobaric surface; Vertical velocity (pressure) [Pa/s]
#> 1632                                                                                       35000[Pa] ISBL=Isobaric surface; Vertical velocity (pressure) [Pa/s]
#> 1633                                                                                       37500[Pa] ISBL=Isobaric surface; Vertical velocity (pressure) [Pa/s]
#> 1634                                                                                       40000[Pa] ISBL=Isobaric surface; Vertical velocity (pressure) [Pa/s]
#> 1635                                                                                       42500[Pa] ISBL=Isobaric surface; Vertical velocity (pressure) [Pa/s]
#> 1636                                                                                       45000[Pa] ISBL=Isobaric surface; Vertical velocity (pressure) [Pa/s]
#> 1637                                                                                       47500[Pa] ISBL=Isobaric surface; Vertical velocity (pressure) [Pa/s]
#> 1638                                                                                       50000[Pa] ISBL=Isobaric surface; Vertical velocity (pressure) [Pa/s]
#> 1639                                                                                        5000[Pa] ISBL=Isobaric surface; Vertical velocity (pressure) [Pa/s]
#> 1640                                                                                       52500[Pa] ISBL=Isobaric surface; Vertical velocity (pressure) [Pa/s]
#> 1641                                                                                       55000[Pa] ISBL=Isobaric surface; Vertical velocity (pressure) [Pa/s]
#> 1642                                                                                       57500[Pa] ISBL=Isobaric surface; Vertical velocity (pressure) [Pa/s]
#> 1643                                                                                       60000[Pa] ISBL=Isobaric surface; Vertical velocity (pressure) [Pa/s]
#> 1644                                                                                       62500[Pa] ISBL=Isobaric surface; Vertical velocity (pressure) [Pa/s]
#> 1645                                                                                       65000[Pa] ISBL=Isobaric surface; Vertical velocity (pressure) [Pa/s]
#> 1646                                                                                       67500[Pa] ISBL=Isobaric surface; Vertical velocity (pressure) [Pa/s]
#> 1647                                                                                       70000[Pa] ISBL=Isobaric surface; Vertical velocity (pressure) [Pa/s]
#> 1648                                                                                       72500[Pa] ISBL=Isobaric surface; Vertical velocity (pressure) [Pa/s]
#> 1649                                                                                       75000[Pa] ISBL=Isobaric surface; Vertical velocity (pressure) [Pa/s]
#> 1650                                                                                        7500[Pa] ISBL=Isobaric surface; Vertical velocity (pressure) [Pa/s]
#> 1651                                                                                       77500[Pa] ISBL=Isobaric surface; Vertical velocity (pressure) [Pa/s]
#> 1652                                                                                       80000[Pa] ISBL=Isobaric surface; Vertical velocity (pressure) [Pa/s]
#> 1653                                                                                       82500[Pa] ISBL=Isobaric surface; Vertical velocity (pressure) [Pa/s]
#> 1654                                                                                       85000[Pa] ISBL=Isobaric surface; Vertical velocity (pressure) [Pa/s]
#> 1655                                                                                       87500[Pa] ISBL=Isobaric surface; Vertical velocity (pressure) [Pa/s]
#> 1656                                                                                       90000[Pa] ISBL=Isobaric surface; Vertical velocity (pressure) [Pa/s]
#> 1657                                                                                       92500[Pa] ISBL=Isobaric surface; Vertical velocity (pressure) [Pa/s]
#> 1658                                                                                       95000[Pa] ISBL=Isobaric surface; Vertical velocity (pressure) [Pa/s]
#> 1659                                                                                       97500[Pa] ISBL=Isobaric surface; Vertical velocity (pressure) [Pa/s]
#> 1660                                                                                                1[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1661                                                                                               10[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1662                                                                                               11[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1663                                                                                               12[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1664                                                                                               13[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1665                                                                                               14[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1666                                                                                               15[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1667                                                                                               16[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1668                                                                                               17[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1669                                                                                               18[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1670                                                                                               19[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1671                                                                                                2[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1672                                                                                               20[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1673                                                                                               21[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1674                                                                                               22[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1675                                                                                               23[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1676                                                                                               24[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1677                                                                                               25[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1678                                                                                               26[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1679                                                                                               27[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1680                                                                                               28[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1681                                                                                               29[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1682                                                                                                3[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1683                                                                                               30[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1684                                                                                               31[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1685                                                                                               32[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1686                                                                                               33[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1687                                                                                               34[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1688                                                                                               35[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1689                                                                                               36[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1690                                                                                               37[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1691                                                                                               38[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1692                                                                                               39[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1693                                                                                                4[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1694                                                                                               40[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1695                                                                                               41[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1696                                                                                               42[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1697                                                                                               43[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1698                                                                                               44[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1699                                                                                               45[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1700                                                                                               46[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1701                                                                                               47[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1702                                                                                               48[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1703                                                                                               49[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1704                                                                                                5[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1705                                                                                               50[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1706                                                                                                6[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1707                                                                                                7[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1708                                                                                                8[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1709                                                                                                9[-] HYBL=Hybrid level; Vertical velocity (pressure) [Pa/s]
#> 1710                                                                         SFC=Ground or water surface; Water equivalent of accumulated snow depth [kg/(m^2)]
#> 1711                                                                                           10[m] HTGL=Specified height level above ground; Wind speed [m/s]
#>              products
#> 1         prs;nat;sfc
#> 2                 prs
#> 3                 prs
#> 4                 prs
#> 5                 prs
#> 6                 prs
#> 7                 prs
#> 8                 prs
#> 9                 prs
#> 10                prs
#> 11                prs
#> 12                prs
#> 13                prs
#> 14                prs
#> 15                prs
#> 16                prs
#> 17                prs
#> 18                prs
#> 19                prs
#> 20                prs
#> 21                prs
#> 22                prs
#> 23                prs
#> 24                prs
#> 25                prs
#> 26                prs
#> 27                prs
#> 28                prs
#> 29                prs
#> 30                prs
#> 31                prs
#> 32                prs
#> 33                prs
#> 34                prs
#> 35                prs
#> 36                prs
#> 37                prs
#> 38                prs
#> 39                prs
#> 40                prs
#> 41                prs
#> 42        prs;nat;sfc
#> 43   prs;nat;sfc;subh
#> 44        prs;nat;sfc
#> 45        prs;nat;sfc
#> 46        prs;nat;sfc
#> 47        prs;nat;sfc
#> 48        prs;nat;sfc
#> 49        prs;nat;sfc
#> 50        prs;nat;sfc
#> 51        prs;nat;sfc
#> 52   prs;nat;sfc;subh
#> 53   prs;nat;sfc;subh
#> 54                prs
#> 55                prs
#> 56                prs
#> 57                prs
#> 58                prs
#> 59                prs
#> 60                prs
#> 61                prs
#> 62                prs
#> 63                prs
#> 64                prs
#> 65                prs
#> 66                prs
#> 67                prs
#> 68                prs
#> 69                prs
#> 70                prs
#> 71                prs
#> 72                prs
#> 73                prs
#> 74                prs
#> 75                prs
#> 76                prs
#> 77                prs
#> 78                prs
#> 79                prs
#> 80                prs
#> 81                prs
#> 82                prs
#> 83                prs
#> 84                prs
#> 85                prs
#> 86                prs
#> 87                prs
#> 88                prs
#> 89                prs
#> 90                prs
#> 91                prs
#> 92                prs
#> 93                prs
#> 94                nat
#> 95                nat
#> 96                nat
#> 97                nat
#> 98                nat
#> 99                nat
#> 100               nat
#> 101               nat
#> 102               nat
#> 103               nat
#> 104               nat
#> 105               nat
#> 106               nat
#> 107               nat
#> 108               nat
#> 109               nat
#> 110               nat
#> 111               nat
#> 112               nat
#> 113               nat
#> 114               nat
#> 115               nat
#> 116               nat
#> 117               nat
#> 118               nat
#> 119               nat
#> 120               nat
#> 121               nat
#> 122               nat
#> 123               nat
#> 124               nat
#> 125               nat
#> 126               nat
#> 127               nat
#> 128               nat
#> 129               nat
#> 130               nat
#> 131               nat
#> 132               nat
#> 133               nat
#> 134               nat
#> 135               nat
#> 136               nat
#> 137               nat
#> 138               nat
#> 139               nat
#> 140               nat
#> 141               nat
#> 142               nat
#> 143               nat
#> 144       prs;nat;sfc
#> 145       prs;nat;sfc
#> 146       prs;nat;sfc
#> 147       prs;nat;sfc
#> 148               prs
#> 149               prs
#> 150               prs
#> 151               prs
#> 152               prs
#> 153               prs
#> 154               prs
#> 155               prs
#> 156               prs
#> 157               prs
#> 158               prs
#> 159               prs
#> 160               prs
#> 161               prs
#> 162               prs
#> 163               prs
#> 164               prs
#> 165               prs
#> 166               prs
#> 167               prs
#> 168               prs
#> 169               prs
#> 170               prs
#> 171               prs
#> 172               prs
#> 173               prs
#> 174               prs
#> 175               prs
#> 176               prs
#> 177               prs
#> 178               prs
#> 179               prs
#> 180               prs
#> 181               prs
#> 182               prs
#> 183               prs
#> 184               prs
#> 185               prs
#> 186               prs
#> 187               prs
#> 188               nat
#> 189               nat
#> 190               nat
#> 191               nat
#> 192               nat
#> 193               nat
#> 194               nat
#> 195               nat
#> 196               nat
#> 197               nat
#> 198               nat
#> 199               nat
#> 200               nat
#> 201               nat
#> 202               nat
#> 203               nat
#> 204               nat
#> 205               nat
#> 206               nat
#> 207               nat
#> 208               nat
#> 209               nat
#> 210               nat
#> 211               nat
#> 212               nat
#> 213               nat
#> 214               nat
#> 215               nat
#> 216               nat
#> 217               nat
#> 218               nat
#> 219               nat
#> 220               nat
#> 221               nat
#> 222               nat
#> 223               nat
#> 224               nat
#> 225               nat
#> 226               nat
#> 227               nat
#> 228               nat
#> 229               nat
#> 230               nat
#> 231               nat
#> 232               nat
#> 233               nat
#> 234               nat
#> 235               nat
#> 236               nat
#> 237               nat
#> 238       prs;nat;sfc
#> 239       prs;nat;sfc
#> 240  prs;nat;sfc;subh
#> 241  prs;nat;sfc;subh
#> 242  prs;nat;sfc;subh
#> 243  prs;nat;sfc;subh
#> 244           prs;sfc
#> 245               prs
#> 246               prs
#> 247               prs
#> 248               prs
#> 249               prs
#> 250               prs
#> 251               prs
#> 252               prs
#> 253               prs
#> 254  prs;nat;sfc;subh
#> 255               prs
#> 256               prs
#> 257               prs
#> 258               prs
#> 259               prs
#> 260               prs
#> 261               prs
#> 262               prs
#> 263           prs;sfc
#> 264               prs
#> 265               prs
#> 266               prs
#> 267               prs
#> 268               prs
#> 269               prs
#> 270               prs
#> 271               prs
#> 272           prs;sfc
#> 273               prs
#> 274               prs
#> 275               prs
#> 276               prs
#> 277               prs
#> 278               prs
#> 279           prs;sfc
#> 280               prs
#> 281               prs
#> 282           prs;sfc
#> 283               prs
#> 284               prs
#> 285  prs;nat;sfc;subh
#> 286       prs;nat;sfc
#> 287               sfc
#> 288               nat
#> 289               nat
#> 290               nat
#> 291               nat
#> 292               nat
#> 293               nat
#> 294               nat
#> 295               nat
#> 296               nat
#> 297               nat
#> 298               nat
#> 299               nat
#> 300               nat
#> 301               nat
#> 302               nat
#> 303               nat
#> 304               nat
#> 305               nat
#> 306               nat
#> 307               nat
#> 308               nat
#> 309               nat
#> 310               nat
#> 311               nat
#> 312               nat
#> 313               nat
#> 314               nat
#> 315               nat
#> 316               nat
#> 317               nat
#> 318               nat
#> 319               nat
#> 320               nat
#> 321               nat
#> 322               nat
#> 323               nat
#> 324               nat
#> 325               nat
#> 326               nat
#> 327               nat
#> 328               nat
#> 329               nat
#> 330               nat
#> 331               nat
#> 332               nat
#> 333               nat
#> 334               nat
#> 335               nat
#> 336               nat
#> 337               nat
#> 338       prs;nat;sfc
#> 339  prs;nat;sfc;subh
#> 340       prs;nat;sfc
#> 341       prs;nat;sfc
#> 342               prs
#> 343               prs
#> 344               prs
#> 345               prs
#> 346               prs
#> 347               prs
#> 348               prs
#> 349               prs
#> 350               prs
#> 351               prs
#> 352               prs
#> 353               prs
#> 354               prs
#> 355               prs
#> 356               prs
#> 357               prs
#> 358               prs
#> 359               prs
#> 360               prs
#> 361               prs
#> 362               prs
#> 363               prs
#> 364               prs
#> 365               prs
#> 366               prs
#> 367               prs
#> 368               prs
#> 369               prs
#> 370               prs
#> 371               prs
#> 372               prs
#> 373               prs
#> 374               prs
#> 375               prs
#> 376               prs
#> 377               prs
#> 378               prs
#> 379               prs
#> 380               prs
#> 381               prs
#> 382               nat
#> 383               nat
#> 384               nat
#> 385               nat
#> 386               nat
#> 387               nat
#> 388               nat
#> 389               nat
#> 390               nat
#> 391               nat
#> 392               nat
#> 393               nat
#> 394               nat
#> 395               nat
#> 396               nat
#> 397               nat
#> 398               nat
#> 399               nat
#> 400               nat
#> 401               nat
#> 402               nat
#> 403               nat
#> 404               nat
#> 405               nat
#> 406               nat
#> 407               nat
#> 408               nat
#> 409               nat
#> 410               nat
#> 411               nat
#> 412               nat
#> 413               nat
#> 414               nat
#> 415               nat
#> 416               nat
#> 417               nat
#> 418               nat
#> 419               nat
#> 420               nat
#> 421               nat
#> 422               nat
#> 423               nat
#> 424               nat
#> 425               nat
#> 426               nat
#> 427               nat
#> 428               nat
#> 429               nat
#> 430               nat
#> 431               nat
#> 432  prs;nat;sfc;subh
#> 433       prs;nat;sfc
#> 434       prs;nat;sfc
#> 435               sfc
#> 436       prs;nat;sfc
#> 437       prs;nat;sfc
#> 438       prs;nat;sfc
#> 439               prs
#> 440               prs
#> 441               prs
#> 442               prs
#> 443               prs
#> 444               prs
#> 445               prs
#> 446               prs
#> 447       prs;nat;sfc
#> 448       prs;nat;sfc
#> 449               prs
#> 450               prs
#> 451               prs
#> 452               prs
#> 453               prs
#> 454               prs
#> 455               prs
#> 456               prs
#> 457               prs
#> 458           prs;sfc
#> 459               prs
#> 460               prs
#> 461               prs
#> 462               prs
#> 463               prs
#> 464               prs
#> 465               prs
#> 466               prs
#> 467           prs;sfc
#> 468               prs
#> 469               prs
#> 470               prs
#> 471               prs
#> 472               prs
#> 473               prs
#> 474           prs;sfc
#> 475               prs
#> 476               prs
#> 477               prs
#> 478               prs
#> 479               prs
#> 480       prs;nat;sfc
#> 481  prs;nat;sfc;subh
#> 482  prs;nat;sfc;subh
#> 483  prs;nat;sfc;subh
#> 484       prs;nat;sfc
#> 485       prs;nat;sfc
#> 486               nat
#> 487               nat
#> 488               nat
#> 489               nat
#> 490               nat
#> 491               nat
#> 492               nat
#> 493               nat
#> 494               nat
#> 495               nat
#> 496               nat
#> 497               nat
#> 498               nat
#> 499               nat
#> 500               nat
#> 501               nat
#> 502               nat
#> 503               nat
#> 504               nat
#> 505               nat
#> 506               nat
#> 507               nat
#> 508               nat
#> 509               nat
#> 510               nat
#> 511               nat
#> 512               nat
#> 513               nat
#> 514               nat
#> 515               nat
#> 516               nat
#> 517               nat
#> 518               nat
#> 519               nat
#> 520               nat
#> 521               nat
#> 522               nat
#> 523               nat
#> 524               nat
#> 525               nat
#> 526               nat
#> 527               nat
#> 528               nat
#> 529               nat
#> 530               nat
#> 531               nat
#> 532               nat
#> 533               nat
#> 534               nat
#> 535               nat
#> 536       prs;nat;sfc
#> 537  prs;nat;sfc;subh
#> 538       prs;nat;sfc
#> 539       prs;nat;sfc
#> 540       prs;nat;sfc
#> 541       prs;nat;sfc
#> 542               sfc
#> 543       prs;nat;sfc
#> 544       prs;nat;sfc
#> 545       prs;nat;sfc
#> 546       prs;nat;sfc
#> 547       prs;nat;sfc
#> 548       prs;nat;sfc
#> 549               sfc
#> 550               sfc
#> 551       prs;nat;sfc
#> 552               nat
#> 553               nat
#> 554               nat
#> 555               nat
#> 556               nat
#> 557               nat
#> 558               nat
#> 559               nat
#> 560               nat
#> 561               nat
#> 562               nat
#> 563               nat
#> 564               nat
#> 565               nat
#> 566               nat
#> 567               nat
#> 568               nat
#> 569               nat
#> 570               nat
#> 571               nat
#> 572               nat
#> 573               nat
#> 574               nat
#> 575               nat
#> 576               nat
#> 577               nat
#> 578               nat
#> 579               nat
#> 580               nat
#> 581               nat
#> 582               nat
#> 583               nat
#> 584               nat
#> 585               nat
#> 586               nat
#> 587               nat
#> 588               nat
#> 589               nat
#> 590               nat
#> 591               nat
#> 592               nat
#> 593               nat
#> 594               nat
#> 595               nat
#> 596               nat
#> 597               nat
#> 598               nat
#> 599               nat
#> 600               nat
#> 601               nat
#> 602       prs;nat;sfc
#> 603       prs;nat;sfc
#> 604       prs;nat;sfc
#> 605       prs;nat;sfc
#> 606       prs;nat;sfc
#> 607       prs;nat;sfc
#> 608       prs;nat;sfc
#> 609       prs;nat;sfc
#> 610       prs;nat;sfc
#> 611       prs;nat;sfc
#> 612       prs;nat;sfc
#> 613       prs;nat;sfc
#> 614       prs;nat;sfc
#> 615       prs;nat;sfc
#> 616               nat
#> 617               nat
#> 618               nat
#> 619               nat
#> 620               nat
#> 621               nat
#> 622               nat
#> 623               nat
#> 624               nat
#> 625               nat
#> 626               nat
#> 627               nat
#> 628               nat
#> 629               nat
#> 630               nat
#> 631               nat
#> 632               nat
#> 633               nat
#> 634               nat
#> 635               nat
#> 636               nat
#> 637               nat
#> 638               nat
#> 639               nat
#> 640               nat
#> 641               nat
#> 642               nat
#> 643               nat
#> 644               nat
#> 645               nat
#> 646               nat
#> 647               nat
#> 648               nat
#> 649               nat
#> 650               nat
#> 651               nat
#> 652               nat
#> 653               nat
#> 654               nat
#> 655               nat
#> 656               nat
#> 657               nat
#> 658               nat
#> 659               nat
#> 660               nat
#> 661               nat
#> 662               nat
#> 663               nat
#> 664               nat
#> 665               nat
#> 666               nat
#> 667               nat
#> 668               nat
#> 669               nat
#> 670               nat
#> 671               nat
#> 672               nat
#> 673               nat
#> 674               nat
#> 675               nat
#> 676               nat
#> 677               nat
#> 678               nat
#> 679               nat
#> 680               nat
#> 681               nat
#> 682               nat
#> 683               nat
#> 684               nat
#> 685               nat
#> 686               nat
#> 687               nat
#> 688               nat
#> 689               nat
#> 690               nat
#> 691               nat
#> 692               nat
#> 693               nat
#> 694               nat
#> 695               nat
#> 696               nat
#> 697               nat
#> 698               nat
#> 699               nat
#> 700               nat
#> 701               nat
#> 702               nat
#> 703               nat
#> 704               nat
#> 705               nat
#> 706               nat
#> 707               nat
#> 708               nat
#> 709               nat
#> 710               nat
#> 711               nat
#> 712               nat
#> 713               nat
#> 714               nat
#> 715               nat
#> 716       prs;nat;sfc
#> 717               nat
#> 718               nat
#> 719               nat
#> 720               nat
#> 721               nat
#> 722               nat
#> 723               nat
#> 724               nat
#> 725               nat
#> 726               nat
#> 727               nat
#> 728               nat
#> 729               nat
#> 730               nat
#> 731               nat
#> 732               nat
#> 733               nat
#> 734               nat
#> 735               nat
#> 736               nat
#> 737               nat
#> 738               nat
#> 739               nat
#> 740               nat
#> 741               nat
#> 742               nat
#> 743               nat
#> 744               nat
#> 745               nat
#> 746               nat
#> 747               nat
#> 748               nat
#> 749               nat
#> 750               nat
#> 751               nat
#> 752               nat
#> 753               nat
#> 754               nat
#> 755               nat
#> 756               nat
#> 757               nat
#> 758               nat
#> 759               nat
#> 760               nat
#> 761               nat
#> 762               nat
#> 763               nat
#> 764               nat
#> 765               nat
#> 766               nat
#> 767               nat
#> 768               nat
#> 769               nat
#> 770               nat
#> 771               nat
#> 772               nat
#> 773               nat
#> 774               nat
#> 775               nat
#> 776               nat
#> 777               nat
#> 778               nat
#> 779               nat
#> 780               nat
#> 781               nat
#> 782               nat
#> 783               nat
#> 784               nat
#> 785               nat
#> 786               nat
#> 787               nat
#> 788               nat
#> 789               nat
#> 790               nat
#> 791               nat
#> 792               nat
#> 793               nat
#> 794               nat
#> 795               nat
#> 796               nat
#> 797               nat
#> 798               nat
#> 799               nat
#> 800               nat
#> 801               nat
#> 802               nat
#> 803               nat
#> 804               nat
#> 805               nat
#> 806               nat
#> 807               nat
#> 808               nat
#> 809               nat
#> 810               nat
#> 811               nat
#> 812               nat
#> 813               nat
#> 814               nat
#> 815               nat
#> 816               nat
#> 817       prs;nat;sfc
#> 818  prs;nat;sfc;subh
#> 819       prs;nat;sfc
#> 820       prs;nat;sfc
#> 821       prs;nat;sfc
#> 822       prs;nat;sfc
#> 823               nat
#> 824               nat
#> 825               nat
#> 826               nat
#> 827               nat
#> 828               nat
#> 829               nat
#> 830               nat
#> 831               nat
#> 832               nat
#> 833               nat
#> 834               nat
#> 835               nat
#> 836               nat
#> 837               nat
#> 838               nat
#> 839               nat
#> 840               nat
#> 841               nat
#> 842               nat
#> 843               nat
#> 844               nat
#> 845               nat
#> 846               nat
#> 847               nat
#> 848               nat
#> 849               nat
#> 850               nat
#> 851               nat
#> 852               nat
#> 853               nat
#> 854               nat
#> 855               nat
#> 856               nat
#> 857               nat
#> 858               nat
#> 859               nat
#> 860               nat
#> 861               nat
#> 862               nat
#> 863               nat
#> 864               nat
#> 865               nat
#> 866               nat
#> 867               nat
#> 868               nat
#> 869               nat
#> 870               nat
#> 871               nat
#> 872               nat
#> 873  prs;nat;sfc;subh
#> 874       prs;nat;sfc
#> 875  prs;nat;sfc;subh
#> 876  prs;nat;sfc;subh
#> 877       prs;nat;sfc
#> 878  prs;nat;sfc;subh
#> 879       prs;nat;sfc
#> 880       prs;nat;sfc
#> 881  prs;nat;sfc;subh
#> 882       prs;nat;sfc
#> 883       prs;nat;sfc
#> 884               prs
#> 885               prs
#> 886               prs
#> 887               prs
#> 888               prs
#> 889               prs
#> 890               prs
#> 891               prs
#> 892               prs
#> 893               prs
#> 894       prs;nat;sfc
#> 895               prs
#> 896               prs
#> 897               prs
#> 898               prs
#> 899               prs
#> 900               prs
#> 901               prs
#> 902               prs
#> 903               prs
#> 904               prs
#> 905               prs
#> 906               prs
#> 907               prs
#> 908               prs
#> 909               prs
#> 910               prs
#> 911               prs
#> 912               prs
#> 913               prs
#> 914               prs
#> 915               prs
#> 916               prs
#> 917               prs
#> 918               prs
#> 919               prs
#> 920               prs
#> 921               prs
#> 922               prs
#> 923               prs
#> 924               prs
#> 925       prs;nat;sfc
#> 926               prs
#> 927               prs
#> 928               prs
#> 929               prs
#> 930               prs
#> 931               prs
#> 932               prs
#> 933               prs
#> 934               prs
#> 935               prs
#> 936               prs
#> 937               prs
#> 938               prs
#> 939               prs
#> 940               prs
#> 941               prs
#> 942               prs
#> 943               prs
#> 944               prs
#> 945               prs
#> 946               prs
#> 947               prs
#> 948               prs
#> 949               prs
#> 950               prs
#> 951               prs
#> 952               prs
#> 953               prs
#> 954               prs
#> 955               prs
#> 956               prs
#> 957               prs
#> 958               prs
#> 959               prs
#> 960               prs
#> 961               prs
#> 962               prs
#> 963               prs
#> 964               prs
#> 965               prs
#> 966               nat
#> 967               nat
#> 968               nat
#> 969               nat
#> 970               nat
#> 971               nat
#> 972               nat
#> 973               nat
#> 974               nat
#> 975               nat
#> 976               nat
#> 977               nat
#> 978               nat
#> 979               nat
#> 980               nat
#> 981               nat
#> 982               nat
#> 983               nat
#> 984               nat
#> 985               nat
#> 986               nat
#> 987               nat
#> 988               nat
#> 989               nat
#> 990               nat
#> 991               nat
#> 992               nat
#> 993               nat
#> 994               nat
#> 995               nat
#> 996               nat
#> 997               nat
#> 998               nat
#> 999               nat
#> 1000              nat
#> 1001              nat
#> 1002              nat
#> 1003              nat
#> 1004              nat
#> 1005              nat
#> 1006              nat
#> 1007              nat
#> 1008              nat
#> 1009              nat
#> 1010              nat
#> 1011              nat
#> 1012              nat
#> 1013              nat
#> 1014              nat
#> 1015              nat
#> 1016 prs;nat;sfc;subh
#> 1017 prs;nat;sfc;subh
#> 1018 prs;nat;sfc;subh
#> 1019 prs;nat;sfc;subh
#> 1020      prs;nat;sfc
#> 1021      prs;nat;sfc
#> 1022              prs
#> 1023              prs
#> 1024              prs
#> 1025              prs
#> 1026              prs
#> 1027              prs
#> 1028              prs
#> 1029              prs
#> 1030              prs
#> 1031              prs
#> 1032              prs
#> 1033              prs
#> 1034              prs
#> 1035              prs
#> 1036              prs
#> 1037              prs
#> 1038              prs
#> 1039              prs
#> 1040              prs
#> 1041              prs
#> 1042              prs
#> 1043              prs
#> 1044              prs
#> 1045              prs
#> 1046              prs
#> 1047              prs
#> 1048              prs
#> 1049              prs
#> 1050              prs
#> 1051              prs
#> 1052              prs
#> 1053              prs
#> 1054              prs
#> 1055              prs
#> 1056              prs
#> 1057              prs
#> 1058              prs
#> 1059              prs
#> 1060              prs
#> 1061              prs
#> 1062              nat
#> 1063              nat
#> 1064              nat
#> 1065              nat
#> 1066              nat
#> 1067              nat
#> 1068              nat
#> 1069              nat
#> 1070              nat
#> 1071              nat
#> 1072              nat
#> 1073              nat
#> 1074              nat
#> 1075              nat
#> 1076              nat
#> 1077              nat
#> 1078              nat
#> 1079              nat
#> 1080              nat
#> 1081              nat
#> 1082              nat
#> 1083              nat
#> 1084              nat
#> 1085              nat
#> 1086              nat
#> 1087              nat
#> 1088              nat
#> 1089              nat
#> 1090              nat
#> 1091              nat
#> 1092              nat
#> 1093              nat
#> 1094              nat
#> 1095              nat
#> 1096              nat
#> 1097              nat
#> 1098              nat
#> 1099              nat
#> 1100              nat
#> 1101              nat
#> 1102              nat
#> 1103              nat
#> 1104              nat
#> 1105              nat
#> 1106              nat
#> 1107              nat
#> 1108              nat
#> 1109              nat
#> 1110              nat
#> 1111              nat
#> 1112      prs;nat;sfc
#> 1113      prs;nat;sfc
#> 1114          prs;nat
#> 1115              prs
#> 1116              prs
#> 1117              prs
#> 1118              prs
#> 1119          prs;nat
#> 1120              prs
#> 1121              prs
#> 1122              prs
#> 1123              prs
#> 1124              prs
#> 1125              prs
#> 1126              prs
#> 1127              prs
#> 1128              prs
#> 1129              prs
#> 1130              prs
#> 1131              prs
#> 1132              prs
#> 1133 prs;nat;sfc;subh
#> 1134              prs
#> 1135              prs
#> 1136              prs
#> 1137              prs
#> 1138              prs
#> 1139              prs
#> 1140              prs
#> 1141              prs
#> 1142              prs
#> 1143              prs
#> 1144              prs
#> 1145              prs
#> 1146              prs
#> 1147              prs
#> 1148              prs
#> 1149              prs
#> 1150              prs
#> 1151              prs
#> 1152              prs
#> 1153              prs
#> 1154              prs
#> 1155              prs
#> 1156              prs
#> 1157              prs
#> 1158              prs
#> 1159              prs
#> 1160              prs
#> 1161              prs
#> 1162              prs
#> 1163              prs
#> 1164              nat
#> 1165              nat
#> 1166              nat
#> 1167              nat
#> 1168              nat
#> 1169              nat
#> 1170              nat
#> 1171              nat
#> 1172              nat
#> 1173              nat
#> 1174              nat
#> 1175              nat
#> 1176              nat
#> 1177              nat
#> 1178              nat
#> 1179              nat
#> 1180              nat
#> 1181              nat
#> 1182              nat
#> 1183              nat
#> 1184              nat
#> 1185              nat
#> 1186              nat
#> 1187              nat
#> 1188              nat
#> 1189              nat
#> 1190              nat
#> 1191              nat
#> 1192              nat
#> 1193              nat
#> 1194              nat
#> 1195              nat
#> 1196              nat
#> 1197              nat
#> 1198              nat
#> 1199              nat
#> 1200              nat
#> 1201              nat
#> 1202              nat
#> 1203              nat
#> 1204              nat
#> 1205              nat
#> 1206              nat
#> 1207              nat
#> 1208              nat
#> 1209              nat
#> 1210              nat
#> 1211              nat
#> 1212              nat
#> 1213              nat
#> 1214              nat
#> 1215              nat
#> 1216              nat
#> 1217              nat
#> 1218              nat
#> 1219              nat
#> 1220              nat
#> 1221              nat
#> 1222              nat
#> 1223              nat
#> 1224              nat
#> 1225              nat
#> 1226              nat
#> 1227              nat
#> 1228              nat
#> 1229              nat
#> 1230              nat
#> 1231              nat
#> 1232              nat
#> 1233              nat
#> 1234              nat
#> 1235              nat
#> 1236              nat
#> 1237              nat
#> 1238              nat
#> 1239              nat
#> 1240              nat
#> 1241              nat
#> 1242              nat
#> 1243              nat
#> 1244              nat
#> 1245              nat
#> 1246              nat
#> 1247              nat
#> 1248              nat
#> 1249              nat
#> 1250              nat
#> 1251              nat
#> 1252              nat
#> 1253              nat
#> 1254              nat
#> 1255              nat
#> 1256              nat
#> 1257              nat
#> 1258              nat
#> 1259              nat
#> 1260              nat
#> 1261              nat
#> 1262              nat
#> 1263              nat
#> 1264      prs;nat;sfc
#> 1265              sfc
#> 1266      prs;nat;sfc
#> 1267      prs;nat;sfc
#> 1268              nat
#> 1269              nat
#> 1270              nat
#> 1271              nat
#> 1272              nat
#> 1273              nat
#> 1274              nat
#> 1275              nat
#> 1276              nat
#> 1277              nat
#> 1278              nat
#> 1279              nat
#> 1280              nat
#> 1281              nat
#> 1282              nat
#> 1283              nat
#> 1284              nat
#> 1285              nat
#> 1286              nat
#> 1287              nat
#> 1288              nat
#> 1289              nat
#> 1290              nat
#> 1291              nat
#> 1292              nat
#> 1293              nat
#> 1294              nat
#> 1295              nat
#> 1296              nat
#> 1297              nat
#> 1298              nat
#> 1299              nat
#> 1300              nat
#> 1301              nat
#> 1302              nat
#> 1303              nat
#> 1304              nat
#> 1305              nat
#> 1306              nat
#> 1307              nat
#> 1308              nat
#> 1309              nat
#> 1310              nat
#> 1311              nat
#> 1312              nat
#> 1313              nat
#> 1314              nat
#> 1315              nat
#> 1316              nat
#> 1317              nat
#> 1318          prs;sfc
#> 1319              prs
#> 1320              prs
#> 1321              prs
#> 1322              prs
#> 1323              prs
#> 1324              prs
#> 1325              prs
#> 1326              prs
#> 1327              prs
#> 1328 prs;nat;sfc;subh
#> 1329              prs
#> 1330              prs
#> 1331              prs
#> 1332              prs
#> 1333              prs
#> 1334              prs
#> 1335              prs
#> 1336              prs
#> 1337          prs;sfc
#> 1338              prs
#> 1339              prs
#> 1340              prs
#> 1341              prs
#> 1342              prs
#> 1343              prs
#> 1344              prs
#> 1345              prs
#> 1346          prs;sfc
#> 1347              prs
#> 1348              prs
#> 1349              prs
#> 1350              prs
#> 1351              prs
#> 1352              prs
#> 1353          prs;sfc
#> 1354              prs
#> 1355              prs
#> 1356          prs;sfc
#> 1357              prs
#> 1358              prs
#> 1359              nat
#> 1360              nat
#> 1361              nat
#> 1362              nat
#> 1363              nat
#> 1364              nat
#> 1365              nat
#> 1366              nat
#> 1367              nat
#> 1368              nat
#> 1369              nat
#> 1370              nat
#> 1371              nat
#> 1372              nat
#> 1373              nat
#> 1374              nat
#> 1375              nat
#> 1376              nat
#> 1377              nat
#> 1378              nat
#> 1379              nat
#> 1380              nat
#> 1381              nat
#> 1382              nat
#> 1383              nat
#> 1384              nat
#> 1385              nat
#> 1386              nat
#> 1387              nat
#> 1388              nat
#> 1389              nat
#> 1390              nat
#> 1391              nat
#> 1392              nat
#> 1393              nat
#> 1394              nat
#> 1395              nat
#> 1396              nat
#> 1397              nat
#> 1398              nat
#> 1399              nat
#> 1400              nat
#> 1401              nat
#> 1402              nat
#> 1403              nat
#> 1404              nat
#> 1405              nat
#> 1406              nat
#> 1407              nat
#> 1408              nat
#> 1409      prs;nat;sfc
#> 1410              prs
#> 1411              prs
#> 1412              prs
#> 1413              prs
#> 1414              prs
#> 1415              prs
#> 1416              prs
#> 1417              prs
#> 1418              prs
#> 1419          prs;sfc
#> 1420              prs
#> 1421              prs
#> 1422 prs;nat;sfc;subh
#> 1423              prs
#> 1424              prs
#> 1425              prs
#> 1426              prs
#> 1427              prs
#> 1428          prs;sfc
#> 1429              prs
#> 1430          prs;sfc
#> 1431              prs
#> 1432              prs
#> 1433              prs
#> 1434              prs
#> 1435              prs
#> 1436              prs
#> 1437              prs
#> 1438          prs;sfc
#> 1439              prs
#> 1440              prs
#> 1441              prs
#> 1442              prs
#> 1443              prs
#> 1444              prs
#> 1445              prs
#> 1446              prs
#> 1447          prs;sfc
#> 1448              prs
#> 1449              prs
#> 1450              prs
#> 1451              prs
#> 1452              prs
#> 1453 prs;nat;sfc;subh
#> 1454              prs
#> 1455          prs;sfc
#> 1456              prs
#> 1457              prs
#> 1458          prs;sfc
#> 1459              prs
#> 1460              prs
#> 1461              nat
#> 1462              nat
#> 1463              nat
#> 1464              nat
#> 1465              nat
#> 1466              nat
#> 1467              nat
#> 1468              nat
#> 1469              nat
#> 1470              nat
#> 1471              nat
#> 1472              nat
#> 1473              nat
#> 1474              nat
#> 1475              nat
#> 1476              nat
#> 1477              nat
#> 1478              nat
#> 1479              nat
#> 1480              nat
#> 1481              nat
#> 1482              nat
#> 1483              nat
#> 1484              nat
#> 1485              nat
#> 1486              nat
#> 1487              nat
#> 1488              nat
#> 1489              nat
#> 1490              nat
#> 1491              nat
#> 1492              nat
#> 1493              nat
#> 1494              nat
#> 1495              nat
#> 1496              nat
#> 1497              nat
#> 1498              nat
#> 1499              nat
#> 1500              nat
#> 1501              nat
#> 1502              nat
#> 1503              nat
#> 1504              nat
#> 1505              nat
#> 1506              nat
#> 1507              nat
#> 1508              nat
#> 1509              nat
#> 1510              nat
#> 1511 prs;nat;sfc;subh
#> 1512 prs;nat;sfc;subh
#> 1513             subh
#> 1514      prs;nat;sfc
#> 1515 prs;nat;sfc;subh
#> 1516 prs;nat;sfc;subh
#> 1517 prs;nat;sfc;subh
#> 1518 prs;nat;sfc;subh
#> 1519              sfc
#> 1520          prs;sfc
#> 1521              prs
#> 1522              prs
#> 1523 prs;nat;sfc;subh
#> 1524              prs
#> 1525              prs
#> 1526              prs
#> 1527              prs
#> 1528              prs
#> 1529          prs;sfc
#> 1530              prs
#> 1531          prs;sfc
#> 1532              prs
#> 1533              prs
#> 1534              prs
#> 1535              prs
#> 1536              prs
#> 1537              prs
#> 1538              prs
#> 1539          prs;sfc
#> 1540              prs
#> 1541              prs
#> 1542              prs
#> 1543              prs
#> 1544              prs
#> 1545              prs
#> 1546              prs
#> 1547              prs
#> 1548          prs;sfc
#> 1549              prs
#> 1550              prs
#> 1551              prs
#> 1552              prs
#> 1553              prs
#> 1554 prs;nat;sfc;subh
#> 1555              prs
#> 1556          prs;sfc
#> 1557              prs
#> 1558              prs
#> 1559          prs;sfc
#> 1560              prs
#> 1561              prs
#> 1562              nat
#> 1563              nat
#> 1564              nat
#> 1565              nat
#> 1566              nat
#> 1567              nat
#> 1568              nat
#> 1569              nat
#> 1570              nat
#> 1571              nat
#> 1572              nat
#> 1573              nat
#> 1574              nat
#> 1575              nat
#> 1576              nat
#> 1577              nat
#> 1578              nat
#> 1579              nat
#> 1580              nat
#> 1581              nat
#> 1582              nat
#> 1583              nat
#> 1584              nat
#> 1585              nat
#> 1586              nat
#> 1587              nat
#> 1588              nat
#> 1589              nat
#> 1590              nat
#> 1591              nat
#> 1592              nat
#> 1593              nat
#> 1594              nat
#> 1595              nat
#> 1596              nat
#> 1597              nat
#> 1598              nat
#> 1599              nat
#> 1600              nat
#> 1601              nat
#> 1602              nat
#> 1603              nat
#> 1604              nat
#> 1605              nat
#> 1606              nat
#> 1607              nat
#> 1608              nat
#> 1609              nat
#> 1610              nat
#> 1611              nat
#> 1612      prs;nat;sfc
#> 1613 prs;nat;sfc;subh
#> 1614 prs;nat;sfc;subh
#> 1615      prs;nat;sfc
#> 1616      prs;nat;sfc
#> 1617      prs;nat;sfc
#> 1618      prs;nat;sfc
#> 1619      prs;nat;sfc
#> 1620              prs
#> 1621              prs
#> 1622              prs
#> 1623              prs
#> 1624              prs
#> 1625              prs
#> 1626              prs
#> 1627              prs
#> 1628              prs
#> 1629              prs
#> 1630              prs
#> 1631              prs
#> 1632              prs
#> 1633              prs
#> 1634              prs
#> 1635              prs
#> 1636              prs
#> 1637              prs
#> 1638              prs
#> 1639              prs
#> 1640              prs
#> 1641              prs
#> 1642              prs
#> 1643              prs
#> 1644              prs
#> 1645              prs
#> 1646              prs
#> 1647              prs
#> 1648              prs
#> 1649              prs
#> 1650              prs
#> 1651              prs
#> 1652              prs
#> 1653              prs
#> 1654              prs
#> 1655              prs
#> 1656              prs
#> 1657              prs
#> 1658              prs
#> 1659              prs
#> 1660              nat
#> 1661              nat
#> 1662              nat
#> 1663              nat
#> 1664              nat
#> 1665              nat
#> 1666              nat
#> 1667              nat
#> 1668              nat
#> 1669              nat
#> 1670              nat
#> 1671              nat
#> 1672              nat
#> 1673              nat
#> 1674              nat
#> 1675              nat
#> 1676              nat
#> 1677              nat
#> 1678              nat
#> 1679              nat
#> 1680              nat
#> 1681              nat
#> 1682              nat
#> 1683              nat
#> 1684              nat
#> 1685              nat
#> 1686              nat
#> 1687              nat
#> 1688              nat
#> 1689              nat
#> 1690              nat
#> 1691              nat
#> 1692              nat
#> 1693              nat
#> 1694              nat
#> 1695              nat
#> 1696              nat
#> 1697              nat
#> 1698              nat
#> 1699              nat
#> 1700              nat
#> 1701              nat
#> 1702              nat
#> 1703              nat
#> 1704              nat
#> 1705              nat
#> 1706              nat
#> 1707              nat
#> 1708              nat
#> 1709              nat
#> 1710 prs;nat;sfc;subh
#> 1711 prs;nat;sfc;subh
metadata_hrrr(c("TMP", "DPT", "UGRD"))
#>        short_name variable             long_name             level units
#> 1      TMP_1000MB      TMP           Temperature           1000 mb     K
#> 2       TMP_100MB      TMP           Temperature            100 mb     K
#> 3    TMP_1013P2MB      TMP           Temperature         1013.2 mb     K
#> 4       TMP_125MB      TMP           Temperature            125 mb     K
#> 5       TMP_150MB      TMP           Temperature            150 mb     K
#> 6       TMP_175MB      TMP           Temperature            175 mb     K
#> 7       TMP_200MB      TMP           Temperature            200 mb     K
#> 8       TMP_225MB      TMP           Temperature            225 mb     K
#> 9       TMP_250MB      TMP           Temperature            250 mb     K
#> 10      TMP_275MB      TMP           Temperature            275 mb     K
#> 11      TMP_2MAGL      TMP           Temperature  2 m above ground     K
#> 12      TMP_300MB      TMP           Temperature            300 mb     K
#> 13      TMP_325MB      TMP           Temperature            325 mb     K
#> 14      TMP_350MB      TMP           Temperature            350 mb     K
#> 15      TMP_375MB      TMP           Temperature            375 mb     K
#> 16      TMP_400MB      TMP           Temperature            400 mb     K
#> 17      TMP_425MB      TMP           Temperature            425 mb     K
#> 18      TMP_450MB      TMP           Temperature            450 mb     K
#> 19      TMP_475MB      TMP           Temperature            475 mb     K
#> 20      TMP_500MB      TMP           Temperature            500 mb     K
#> 21       TMP_50MB      TMP           Temperature             50 mb     K
#> 22      TMP_525MB      TMP           Temperature            525 mb     K
#> 23      TMP_550MB      TMP           Temperature            550 mb     K
#> 24      TMP_575MB      TMP           Temperature            575 mb     K
#> 25      TMP_600MB      TMP           Temperature            600 mb     K
#> 26      TMP_625MB      TMP           Temperature            625 mb     K
#> 27      TMP_650MB      TMP           Temperature            650 mb     K
#> 28      TMP_675MB      TMP           Temperature            675 mb     K
#> 29      TMP_700MB      TMP           Temperature            700 mb     K
#> 30      TMP_725MB      TMP           Temperature            725 mb     K
#> 31      TMP_750MB      TMP           Temperature            750 mb     K
#> 32       TMP_75MB      TMP           Temperature             75 mb     K
#> 33      TMP_775MB      TMP           Temperature            775 mb     K
#> 34      TMP_800MB      TMP           Temperature            800 mb     K
#> 35      TMP_825MB      TMP           Temperature            825 mb     K
#> 36      TMP_850MB      TMP           Temperature            850 mb     K
#> 37      TMP_875MB      TMP           Temperature            875 mb     K
#> 38      TMP_900MB      TMP           Temperature            900 mb     K
#> 39      TMP_925MB      TMP           Temperature            925 mb     K
#> 40      TMP_950MB      TMP           Temperature            950 mb     K
#> 41      TMP_975MB      TMP           Temperature            975 mb     K
#> 42    TMP_HYBRID1      TMP           Temperature    1 hybrid level     K
#> 43   TMP_HYBRID10      TMP           Temperature   10 hybrid level     K
#> 44   TMP_HYBRID11      TMP           Temperature   11 hybrid level     K
#> 45   TMP_HYBRID12      TMP           Temperature   12 hybrid level     K
#> 46   TMP_HYBRID13      TMP           Temperature   13 hybrid level     K
#> 47   TMP_HYBRID14      TMP           Temperature   14 hybrid level     K
#> 48   TMP_HYBRID15      TMP           Temperature   15 hybrid level     K
#> 49   TMP_HYBRID16      TMP           Temperature   16 hybrid level     K
#> 50   TMP_HYBRID17      TMP           Temperature   17 hybrid level     K
#> 51   TMP_HYBRID18      TMP           Temperature   18 hybrid level     K
#> 52   TMP_HYBRID19      TMP           Temperature   19 hybrid level     K
#> 53    TMP_HYBRID2      TMP           Temperature    2 hybrid level     K
#> 54   TMP_HYBRID20      TMP           Temperature   20 hybrid level     K
#> 55   TMP_HYBRID21      TMP           Temperature   21 hybrid level     K
#> 56   TMP_HYBRID22      TMP           Temperature   22 hybrid level     K
#> 57   TMP_HYBRID23      TMP           Temperature   23 hybrid level     K
#> 58   TMP_HYBRID24      TMP           Temperature   24 hybrid level     K
#> 59   TMP_HYBRID25      TMP           Temperature   25 hybrid level     K
#> 60   TMP_HYBRID26      TMP           Temperature   26 hybrid level     K
#> 61   TMP_HYBRID27      TMP           Temperature   27 hybrid level     K
#> 62   TMP_HYBRID28      TMP           Temperature   28 hybrid level     K
#> 63   TMP_HYBRID29      TMP           Temperature   29 hybrid level     K
#> 64    TMP_HYBRID3      TMP           Temperature    3 hybrid level     K
#> 65   TMP_HYBRID30      TMP           Temperature   30 hybrid level     K
#> 66   TMP_HYBRID31      TMP           Temperature   31 hybrid level     K
#> 67   TMP_HYBRID32      TMP           Temperature   32 hybrid level     K
#> 68   TMP_HYBRID33      TMP           Temperature   33 hybrid level     K
#> 69   TMP_HYBRID34      TMP           Temperature   34 hybrid level     K
#> 70   TMP_HYBRID35      TMP           Temperature   35 hybrid level     K
#> 71   TMP_HYBRID36      TMP           Temperature   36 hybrid level     K
#> 72   TMP_HYBRID37      TMP           Temperature   37 hybrid level     K
#> 73   TMP_HYBRID38      TMP           Temperature   38 hybrid level     K
#> 74   TMP_HYBRID39      TMP           Temperature   39 hybrid level     K
#> 75    TMP_HYBRID4      TMP           Temperature    4 hybrid level     K
#> 76   TMP_HYBRID40      TMP           Temperature   40 hybrid level     K
#> 77   TMP_HYBRID41      TMP           Temperature   41 hybrid level     K
#> 78   TMP_HYBRID42      TMP           Temperature   42 hybrid level     K
#> 79   TMP_HYBRID43      TMP           Temperature   43 hybrid level     K
#> 80   TMP_HYBRID44      TMP           Temperature   44 hybrid level     K
#> 81   TMP_HYBRID45      TMP           Temperature   45 hybrid level     K
#> 82   TMP_HYBRID46      TMP           Temperature   46 hybrid level     K
#> 83   TMP_HYBRID47      TMP           Temperature   47 hybrid level     K
#> 84   TMP_HYBRID48      TMP           Temperature   48 hybrid level     K
#> 85   TMP_HYBRID49      TMP           Temperature   49 hybrid level     K
#> 86    TMP_HYBRID5      TMP           Temperature    5 hybrid level     K
#> 87   TMP_HYBRID50      TMP           Temperature   50 hybrid level     K
#> 88    TMP_HYBRID6      TMP           Temperature    6 hybrid level     K
#> 89    TMP_HYBRID7      TMP           Temperature    7 hybrid level     K
#> 90    TMP_HYBRID8      TMP           Temperature    8 hybrid level     K
#> 91    TMP_HYBRID9      TMP           Temperature    9 hybrid level     K
#> 92        TMP_SFC      TMP           Temperature           surface     K
#> 93     DPT_1000MB      DPT Dew Point Temperature           1000 mb     K
#> 94      DPT_100MB      DPT Dew Point Temperature            100 mb     K
#> 95   DPT_1013P2MB      DPT Dew Point Temperature         1013.2 mb     K
#> 96      DPT_125MB      DPT Dew Point Temperature            125 mb     K
#> 97      DPT_150MB      DPT Dew Point Temperature            150 mb     K
#> 98      DPT_175MB      DPT Dew Point Temperature            175 mb     K
#> 99      DPT_200MB      DPT Dew Point Temperature            200 mb     K
#> 100     DPT_225MB      DPT Dew Point Temperature            225 mb     K
#> 101     DPT_250MB      DPT Dew Point Temperature            250 mb     K
#> 102     DPT_275MB      DPT Dew Point Temperature            275 mb     K
#> 103     DPT_2MAGL      DPT Dew Point Temperature  2 m above ground     K
#> 104     DPT_300MB      DPT Dew Point Temperature            300 mb     K
#> 105     DPT_325MB      DPT Dew Point Temperature            325 mb     K
#> 106     DPT_350MB      DPT Dew Point Temperature            350 mb     K
#> 107     DPT_375MB      DPT Dew Point Temperature            375 mb     K
#> 108     DPT_400MB      DPT Dew Point Temperature            400 mb     K
#> 109     DPT_425MB      DPT Dew Point Temperature            425 mb     K
#> 110     DPT_450MB      DPT Dew Point Temperature            450 mb     K
#> 111     DPT_475MB      DPT Dew Point Temperature            475 mb     K
#> 112     DPT_500MB      DPT Dew Point Temperature            500 mb     K
#> 113      DPT_50MB      DPT Dew Point Temperature             50 mb     K
#> 114     DPT_525MB      DPT Dew Point Temperature            525 mb     K
#> 115     DPT_550MB      DPT Dew Point Temperature            550 mb     K
#> 116     DPT_575MB      DPT Dew Point Temperature            575 mb     K
#> 117     DPT_600MB      DPT Dew Point Temperature            600 mb     K
#> 118     DPT_625MB      DPT Dew Point Temperature            625 mb     K
#> 119     DPT_650MB      DPT Dew Point Temperature            650 mb     K
#> 120     DPT_675MB      DPT Dew Point Temperature            675 mb     K
#> 121     DPT_700MB      DPT Dew Point Temperature            700 mb     K
#> 122     DPT_725MB      DPT Dew Point Temperature            725 mb     K
#> 123     DPT_750MB      DPT Dew Point Temperature            750 mb     K
#> 124      DPT_75MB      DPT Dew Point Temperature             75 mb     K
#> 125     DPT_775MB      DPT Dew Point Temperature            775 mb     K
#> 126     DPT_800MB      DPT Dew Point Temperature            800 mb     K
#> 127     DPT_825MB      DPT Dew Point Temperature            825 mb     K
#> 128     DPT_850MB      DPT Dew Point Temperature            850 mb     K
#> 129     DPT_875MB      DPT Dew Point Temperature            875 mb     K
#> 130     DPT_900MB      DPT Dew Point Temperature            900 mb     K
#> 131     DPT_925MB      DPT Dew Point Temperature            925 mb     K
#> 132     DPT_950MB      DPT Dew Point Temperature            950 mb     K
#> 133     DPT_975MB      DPT Dew Point Temperature            975 mb     K
#> 134   UGRD_1000MB     UGRD   U-Component of Wind           1000 mb   m/s
#> 135    UGRD_100MB     UGRD   U-Component of Wind            100 mb   m/s
#> 136 UGRD_1013P2MB     UGRD   U-Component of Wind         1013.2 mb   m/s
#> 137   UGRD_10MAGL     UGRD   U-Component of Wind 10 m above ground   m/s
#> 138    UGRD_125MB     UGRD   U-Component of Wind            125 mb   m/s
#> 139    UGRD_150MB     UGRD   U-Component of Wind            150 mb   m/s
#> 140    UGRD_175MB     UGRD   U-Component of Wind            175 mb   m/s
#> 141    UGRD_200MB     UGRD   U-Component of Wind            200 mb   m/s
#> 142    UGRD_225MB     UGRD   U-Component of Wind            225 mb   m/s
#> 143    UGRD_250MB     UGRD   U-Component of Wind            250 mb   m/s
#> 144    UGRD_275MB     UGRD   U-Component of Wind            275 mb   m/s
#> 145    UGRD_300MB     UGRD   U-Component of Wind            300 mb   m/s
#> 146    UGRD_325MB     UGRD   U-Component of Wind            325 mb   m/s
#> 147    UGRD_350MB     UGRD   U-Component of Wind            350 mb   m/s
#> 148    UGRD_375MB     UGRD   U-Component of Wind            375 mb   m/s
#> 149    UGRD_400MB     UGRD   U-Component of Wind            400 mb   m/s
#> 150    UGRD_425MB     UGRD   U-Component of Wind            425 mb   m/s
#> 151    UGRD_450MB     UGRD   U-Component of Wind            450 mb   m/s
#> 152    UGRD_475MB     UGRD   U-Component of Wind            475 mb   m/s
#> 153    UGRD_500MB     UGRD   U-Component of Wind            500 mb   m/s
#> 154     UGRD_50MB     UGRD   U-Component of Wind             50 mb   m/s
#> 155    UGRD_525MB     UGRD   U-Component of Wind            525 mb   m/s
#> 156    UGRD_550MB     UGRD   U-Component of Wind            550 mb   m/s
#> 157    UGRD_575MB     UGRD   U-Component of Wind            575 mb   m/s
#> 158    UGRD_600MB     UGRD   U-Component of Wind            600 mb   m/s
#> 159    UGRD_625MB     UGRD   U-Component of Wind            625 mb   m/s
#> 160    UGRD_650MB     UGRD   U-Component of Wind            650 mb   m/s
#> 161    UGRD_675MB     UGRD   U-Component of Wind            675 mb   m/s
#> 162    UGRD_700MB     UGRD   U-Component of Wind            700 mb   m/s
#> 163    UGRD_725MB     UGRD   U-Component of Wind            725 mb   m/s
#> 164    UGRD_750MB     UGRD   U-Component of Wind            750 mb   m/s
#> 165     UGRD_75MB     UGRD   U-Component of Wind             75 mb   m/s
#> 166    UGRD_775MB     UGRD   U-Component of Wind            775 mb   m/s
#> 167    UGRD_800MB     UGRD   U-Component of Wind            800 mb   m/s
#> 168   UGRD_80MAGL     UGRD   U-Component of Wind 80 m above ground   m/s
#> 169    UGRD_825MB     UGRD   U-Component of Wind            825 mb   m/s
#> 170    UGRD_850MB     UGRD   U-Component of Wind            850 mb   m/s
#> 171    UGRD_875MB     UGRD   U-Component of Wind            875 mb   m/s
#> 172    UGRD_900MB     UGRD   U-Component of Wind            900 mb   m/s
#> 173    UGRD_925MB     UGRD   U-Component of Wind            925 mb   m/s
#> 174    UGRD_950MB     UGRD   U-Component of Wind            950 mb   m/s
#> 175    UGRD_975MB     UGRD   U-Component of Wind            975 mb   m/s
#> 176  UGRD_HYBRID1     UGRD   U-Component of Wind    1 hybrid level   m/s
#> 177 UGRD_HYBRID10     UGRD   U-Component of Wind   10 hybrid level   m/s
#> 178 UGRD_HYBRID11     UGRD   U-Component of Wind   11 hybrid level   m/s
#> 179 UGRD_HYBRID12     UGRD   U-Component of Wind   12 hybrid level   m/s
#> 180 UGRD_HYBRID13     UGRD   U-Component of Wind   13 hybrid level   m/s
#> 181 UGRD_HYBRID14     UGRD   U-Component of Wind   14 hybrid level   m/s
#> 182 UGRD_HYBRID15     UGRD   U-Component of Wind   15 hybrid level   m/s
#> 183 UGRD_HYBRID16     UGRD   U-Component of Wind   16 hybrid level   m/s
#> 184 UGRD_HYBRID17     UGRD   U-Component of Wind   17 hybrid level   m/s
#> 185 UGRD_HYBRID18     UGRD   U-Component of Wind   18 hybrid level   m/s
#> 186 UGRD_HYBRID19     UGRD   U-Component of Wind   19 hybrid level   m/s
#> 187  UGRD_HYBRID2     UGRD   U-Component of Wind    2 hybrid level   m/s
#> 188 UGRD_HYBRID20     UGRD   U-Component of Wind   20 hybrid level   m/s
#> 189 UGRD_HYBRID21     UGRD   U-Component of Wind   21 hybrid level   m/s
#> 190 UGRD_HYBRID22     UGRD   U-Component of Wind   22 hybrid level   m/s
#> 191 UGRD_HYBRID23     UGRD   U-Component of Wind   23 hybrid level   m/s
#> 192 UGRD_HYBRID24     UGRD   U-Component of Wind   24 hybrid level   m/s
#> 193 UGRD_HYBRID25     UGRD   U-Component of Wind   25 hybrid level   m/s
#> 194 UGRD_HYBRID26     UGRD   U-Component of Wind   26 hybrid level   m/s
#> 195 UGRD_HYBRID27     UGRD   U-Component of Wind   27 hybrid level   m/s
#> 196 UGRD_HYBRID28     UGRD   U-Component of Wind   28 hybrid level   m/s
#> 197 UGRD_HYBRID29     UGRD   U-Component of Wind   29 hybrid level   m/s
#> 198  UGRD_HYBRID3     UGRD   U-Component of Wind    3 hybrid level   m/s
#> 199 UGRD_HYBRID30     UGRD   U-Component of Wind   30 hybrid level   m/s
#> 200 UGRD_HYBRID31     UGRD   U-Component of Wind   31 hybrid level   m/s
#> 201 UGRD_HYBRID32     UGRD   U-Component of Wind   32 hybrid level   m/s
#> 202 UGRD_HYBRID33     UGRD   U-Component of Wind   33 hybrid level   m/s
#> 203 UGRD_HYBRID34     UGRD   U-Component of Wind   34 hybrid level   m/s
#> 204 UGRD_HYBRID35     UGRD   U-Component of Wind   35 hybrid level   m/s
#> 205 UGRD_HYBRID36     UGRD   U-Component of Wind   36 hybrid level   m/s
#> 206 UGRD_HYBRID37     UGRD   U-Component of Wind   37 hybrid level   m/s
#> 207 UGRD_HYBRID38     UGRD   U-Component of Wind   38 hybrid level   m/s
#> 208 UGRD_HYBRID39     UGRD   U-Component of Wind   39 hybrid level   m/s
#> 209  UGRD_HYBRID4     UGRD   U-Component of Wind    4 hybrid level   m/s
#> 210 UGRD_HYBRID40     UGRD   U-Component of Wind   40 hybrid level   m/s
#> 211 UGRD_HYBRID41     UGRD   U-Component of Wind   41 hybrid level   m/s
#> 212 UGRD_HYBRID42     UGRD   U-Component of Wind   42 hybrid level   m/s
#> 213 UGRD_HYBRID43     UGRD   U-Component of Wind   43 hybrid level   m/s
#> 214 UGRD_HYBRID44     UGRD   U-Component of Wind   44 hybrid level   m/s
#> 215 UGRD_HYBRID45     UGRD   U-Component of Wind   45 hybrid level   m/s
#> 216 UGRD_HYBRID46     UGRD   U-Component of Wind   46 hybrid level   m/s
#> 217 UGRD_HYBRID47     UGRD   U-Component of Wind   47 hybrid level   m/s
#> 218 UGRD_HYBRID48     UGRD   U-Component of Wind   48 hybrid level   m/s
#> 219 UGRD_HYBRID49     UGRD   U-Component of Wind   49 hybrid level   m/s
#> 220  UGRD_HYBRID5     UGRD   U-Component of Wind    5 hybrid level   m/s
#> 221 UGRD_HYBRID50     UGRD   U-Component of Wind   50 hybrid level   m/s
#> 222  UGRD_HYBRID6     UGRD   U-Component of Wind    6 hybrid level   m/s
#> 223  UGRD_HYBRID7     UGRD   U-Component of Wind    7 hybrid level   m/s
#> 224  UGRD_HYBRID8     UGRD   U-Component of Wind    8 hybrid level   m/s
#> 225  UGRD_HYBRID9     UGRD   U-Component of Wind    9 hybrid level   m/s
#>                                                                    layer_name
#> 1                           100000[Pa] ISBL=Isobaric surface; Temperature [C]
#> 2                            10000[Pa] ISBL=Isobaric surface; Temperature [C]
#> 3                           101320[Pa] ISBL=Isobaric surface; Temperature [C]
#> 4                            12500[Pa] ISBL=Isobaric surface; Temperature [C]
#> 5                            15000[Pa] ISBL=Isobaric surface; Temperature [C]
#> 6                            17500[Pa] ISBL=Isobaric surface; Temperature [C]
#> 7                            20000[Pa] ISBL=Isobaric surface; Temperature [C]
#> 8                            22500[Pa] ISBL=Isobaric surface; Temperature [C]
#> 9                            25000[Pa] ISBL=Isobaric surface; Temperature [C]
#> 10                           27500[Pa] ISBL=Isobaric surface; Temperature [C]
#> 11             2[m] HTGL=Specified height level above ground; Temperature [C]
#> 12                           30000[Pa] ISBL=Isobaric surface; Temperature [C]
#> 13                           32500[Pa] ISBL=Isobaric surface; Temperature [C]
#> 14                           35000[Pa] ISBL=Isobaric surface; Temperature [C]
#> 15                           37500[Pa] ISBL=Isobaric surface; Temperature [C]
#> 16                           40000[Pa] ISBL=Isobaric surface; Temperature [C]
#> 17                           42500[Pa] ISBL=Isobaric surface; Temperature [C]
#> 18                           45000[Pa] ISBL=Isobaric surface; Temperature [C]
#> 19                           47500[Pa] ISBL=Isobaric surface; Temperature [C]
#> 20                           50000[Pa] ISBL=Isobaric surface; Temperature [C]
#> 21                            5000[Pa] ISBL=Isobaric surface; Temperature [C]
#> 22                           52500[Pa] ISBL=Isobaric surface; Temperature [C]
#> 23                           55000[Pa] ISBL=Isobaric surface; Temperature [C]
#> 24                           57500[Pa] ISBL=Isobaric surface; Temperature [C]
#> 25                           60000[Pa] ISBL=Isobaric surface; Temperature [C]
#> 26                           62500[Pa] ISBL=Isobaric surface; Temperature [C]
#> 27                           65000[Pa] ISBL=Isobaric surface; Temperature [C]
#> 28                           67500[Pa] ISBL=Isobaric surface; Temperature [C]
#> 29                           70000[Pa] ISBL=Isobaric surface; Temperature [C]
#> 30                           72500[Pa] ISBL=Isobaric surface; Temperature [C]
#> 31                           75000[Pa] ISBL=Isobaric surface; Temperature [C]
#> 32                            7500[Pa] ISBL=Isobaric surface; Temperature [C]
#> 33                           77500[Pa] ISBL=Isobaric surface; Temperature [C]
#> 34                           80000[Pa] ISBL=Isobaric surface; Temperature [C]
#> 35                           82500[Pa] ISBL=Isobaric surface; Temperature [C]
#> 36                           85000[Pa] ISBL=Isobaric surface; Temperature [C]
#> 37                           87500[Pa] ISBL=Isobaric surface; Temperature [C]
#> 38                           90000[Pa] ISBL=Isobaric surface; Temperature [C]
#> 39                           92500[Pa] ISBL=Isobaric surface; Temperature [C]
#> 40                           95000[Pa] ISBL=Isobaric surface; Temperature [C]
#> 41                           97500[Pa] ISBL=Isobaric surface; Temperature [C]
#> 42                                    1[-] HYBL=Hybrid level; Temperature [C]
#> 43                                   10[-] HYBL=Hybrid level; Temperature [C]
#> 44                                   11[-] HYBL=Hybrid level; Temperature [C]
#> 45                                   12[-] HYBL=Hybrid level; Temperature [C]
#> 46                                   13[-] HYBL=Hybrid level; Temperature [C]
#> 47                                   14[-] HYBL=Hybrid level; Temperature [C]
#> 48                                   15[-] HYBL=Hybrid level; Temperature [C]
#> 49                                   16[-] HYBL=Hybrid level; Temperature [C]
#> 50                                   17[-] HYBL=Hybrid level; Temperature [C]
#> 51                                   18[-] HYBL=Hybrid level; Temperature [C]
#> 52                                   19[-] HYBL=Hybrid level; Temperature [C]
#> 53                                    2[-] HYBL=Hybrid level; Temperature [C]
#> 54                                   20[-] HYBL=Hybrid level; Temperature [C]
#> 55                                   21[-] HYBL=Hybrid level; Temperature [C]
#> 56                                   22[-] HYBL=Hybrid level; Temperature [C]
#> 57                                   23[-] HYBL=Hybrid level; Temperature [C]
#> 58                                   24[-] HYBL=Hybrid level; Temperature [C]
#> 59                                   25[-] HYBL=Hybrid level; Temperature [C]
#> 60                                   26[-] HYBL=Hybrid level; Temperature [C]
#> 61                                   27[-] HYBL=Hybrid level; Temperature [C]
#> 62                                   28[-] HYBL=Hybrid level; Temperature [C]
#> 63                                   29[-] HYBL=Hybrid level; Temperature [C]
#> 64                                    3[-] HYBL=Hybrid level; Temperature [C]
#> 65                                   30[-] HYBL=Hybrid level; Temperature [C]
#> 66                                   31[-] HYBL=Hybrid level; Temperature [C]
#> 67                                   32[-] HYBL=Hybrid level; Temperature [C]
#> 68                                   33[-] HYBL=Hybrid level; Temperature [C]
#> 69                                   34[-] HYBL=Hybrid level; Temperature [C]
#> 70                                   35[-] HYBL=Hybrid level; Temperature [C]
#> 71                                   36[-] HYBL=Hybrid level; Temperature [C]
#> 72                                   37[-] HYBL=Hybrid level; Temperature [C]
#> 73                                   38[-] HYBL=Hybrid level; Temperature [C]
#> 74                                   39[-] HYBL=Hybrid level; Temperature [C]
#> 75                                    4[-] HYBL=Hybrid level; Temperature [C]
#> 76                                   40[-] HYBL=Hybrid level; Temperature [C]
#> 77                                   41[-] HYBL=Hybrid level; Temperature [C]
#> 78                                   42[-] HYBL=Hybrid level; Temperature [C]
#> 79                                   43[-] HYBL=Hybrid level; Temperature [C]
#> 80                                   44[-] HYBL=Hybrid level; Temperature [C]
#> 81                                   45[-] HYBL=Hybrid level; Temperature [C]
#> 82                                   46[-] HYBL=Hybrid level; Temperature [C]
#> 83                                   47[-] HYBL=Hybrid level; Temperature [C]
#> 84                                   48[-] HYBL=Hybrid level; Temperature [C]
#> 85                                   49[-] HYBL=Hybrid level; Temperature [C]
#> 86                                    5[-] HYBL=Hybrid level; Temperature [C]
#> 87                                   50[-] HYBL=Hybrid level; Temperature [C]
#> 88                                    6[-] HYBL=Hybrid level; Temperature [C]
#> 89                                    7[-] HYBL=Hybrid level; Temperature [C]
#> 90                                    8[-] HYBL=Hybrid level; Temperature [C]
#> 91                                    9[-] HYBL=Hybrid level; Temperature [C]
#> 92                               SFC=Ground or water surface; Temperature [C]
#> 93                100000[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 94                 10000[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 95                101320[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 96                 12500[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 97                 15000[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 98                 17500[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 99                 20000[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 100                22500[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 101                25000[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 102                27500[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 103  2[m] HTGL=Specified height level above ground; Dew point temperature [C]
#> 104                30000[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 105                32500[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 106                35000[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 107                37500[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 108                40000[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 109                42500[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 110                45000[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 111                47500[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 112                50000[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 113                 5000[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 114                52500[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 115                55000[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 116                57500[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 117                60000[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 118                62500[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 119                65000[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 120                67500[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 121                70000[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 122                72500[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 123                75000[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 124                 7500[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 125                77500[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 126                80000[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 127                82500[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 128                85000[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 129                87500[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 130                90000[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 131                92500[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 132                95000[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 133                97500[Pa] ISBL=Isobaric surface; Dew point temperature [C]
#> 134               100000[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 135                10000[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 136               101320[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 137 10[m] HTGL=Specified height level above ground; u-component of wind [m/s]
#> 138                12500[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 139                15000[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 140                17500[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 141                20000[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 142                22500[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 143                25000[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 144                27500[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 145                30000[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 146                32500[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 147                35000[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 148                37500[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 149                40000[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 150                42500[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 151                45000[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 152                47500[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 153                50000[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 154                 5000[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 155                52500[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 156                55000[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 157                57500[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 158                60000[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 159                62500[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 160                65000[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 161                67500[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 162                70000[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 163                72500[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 164                75000[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 165                 7500[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 166                77500[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 167                80000[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 168 80[m] HTGL=Specified height level above ground; u-component of wind [m/s]
#> 169                82500[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 170                85000[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 171                87500[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 172                90000[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 173                92500[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 174                95000[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 175                97500[Pa] ISBL=Isobaric surface; u-component of wind [m/s]
#> 176                         1[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 177                        10[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 178                        11[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 179                        12[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 180                        13[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 181                        14[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 182                        15[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 183                        16[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 184                        17[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 185                        18[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 186                        19[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 187                         2[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 188                        20[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 189                        21[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 190                        22[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 191                        23[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 192                        24[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 193                        25[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 194                        26[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 195                        27[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 196                        28[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 197                        29[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 198                         3[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 199                        30[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 200                        31[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 201                        32[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 202                        33[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 203                        34[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 204                        35[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 205                        36[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 206                        37[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 207                        38[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 208                        39[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 209                         4[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 210                        40[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 211                        41[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 212                        42[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 213                        43[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 214                        44[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 215                        45[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 216                        46[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 217                        47[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 218                        48[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 219                        49[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 220                         5[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 221                        50[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 222                         6[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 223                         7[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 224                         8[-] HYBL=Hybrid level; u-component of wind [m/s]
#> 225                         9[-] HYBL=Hybrid level; u-component of wind [m/s]
#>             products
#> 1            prs;sfc
#> 2                prs
#> 3                prs
#> 4                prs
#> 5                prs
#> 6                prs
#> 7                prs
#> 8                prs
#> 9                prs
#> 10               prs
#> 11  prs;nat;sfc;subh
#> 12               prs
#> 13               prs
#> 14               prs
#> 15               prs
#> 16               prs
#> 17               prs
#> 18               prs
#> 19               prs
#> 20           prs;sfc
#> 21               prs
#> 22               prs
#> 23               prs
#> 24               prs
#> 25               prs
#> 26               prs
#> 27               prs
#> 28               prs
#> 29           prs;sfc
#> 30               prs
#> 31               prs
#> 32               prs
#> 33               prs
#> 34               prs
#> 35               prs
#> 36           prs;sfc
#> 37               prs
#> 38               prs
#> 39           prs;sfc
#> 40               prs
#> 41               prs
#> 42               nat
#> 43               nat
#> 44               nat
#> 45               nat
#> 46               nat
#> 47               nat
#> 48               nat
#> 49               nat
#> 50               nat
#> 51               nat
#> 52               nat
#> 53               nat
#> 54               nat
#> 55               nat
#> 56               nat
#> 57               nat
#> 58               nat
#> 59               nat
#> 60               nat
#> 61               nat
#> 62               nat
#> 63               nat
#> 64               nat
#> 65               nat
#> 66               nat
#> 67               nat
#> 68               nat
#> 69               nat
#> 70               nat
#> 71               nat
#> 72               nat
#> 73               nat
#> 74               nat
#> 75               nat
#> 76               nat
#> 77               nat
#> 78               nat
#> 79               nat
#> 80               nat
#> 81               nat
#> 82               nat
#> 83               nat
#> 84               nat
#> 85               nat
#> 86               nat
#> 87               nat
#> 88               nat
#> 89               nat
#> 90               nat
#> 91               nat
#> 92       prs;nat;sfc
#> 93           prs;sfc
#> 94               prs
#> 95               prs
#> 96               prs
#> 97               prs
#> 98               prs
#> 99               prs
#> 100              prs
#> 101              prs
#> 102              prs
#> 103 prs;nat;sfc;subh
#> 104              prs
#> 105              prs
#> 106              prs
#> 107              prs
#> 108              prs
#> 109              prs
#> 110              prs
#> 111              prs
#> 112          prs;sfc
#> 113              prs
#> 114              prs
#> 115              prs
#> 116              prs
#> 117              prs
#> 118              prs
#> 119              prs
#> 120              prs
#> 121          prs;sfc
#> 122              prs
#> 123              prs
#> 124              prs
#> 125              prs
#> 126              prs
#> 127              prs
#> 128          prs;sfc
#> 129              prs
#> 130              prs
#> 131          prs;sfc
#> 132              prs
#> 133              prs
#> 134          prs;sfc
#> 135              prs
#> 136              prs
#> 137 prs;nat;sfc;subh
#> 138              prs
#> 139              prs
#> 140              prs
#> 141              prs
#> 142              prs
#> 143          prs;sfc
#> 144              prs
#> 145          prs;sfc
#> 146              prs
#> 147              prs
#> 148              prs
#> 149              prs
#> 150              prs
#> 151              prs
#> 152              prs
#> 153          prs;sfc
#> 154              prs
#> 155              prs
#> 156              prs
#> 157              prs
#> 158              prs
#> 159              prs
#> 160              prs
#> 161              prs
#> 162          prs;sfc
#> 163              prs
#> 164              prs
#> 165              prs
#> 166              prs
#> 167              prs
#> 168 prs;nat;sfc;subh
#> 169              prs
#> 170          prs;sfc
#> 171              prs
#> 172              prs
#> 173          prs;sfc
#> 174              prs
#> 175              prs
#> 176              nat
#> 177              nat
#> 178              nat
#> 179              nat
#> 180              nat
#> 181              nat
#> 182              nat
#> 183              nat
#> 184              nat
#> 185              nat
#> 186              nat
#> 187              nat
#> 188              nat
#> 189              nat
#> 190              nat
#> 191              nat
#> 192              nat
#> 193              nat
#> 194              nat
#> 195              nat
#> 196              nat
#> 197              nat
#> 198              nat
#> 199              nat
#> 200              nat
#> 201              nat
#> 202              nat
#> 203              nat
#> 204              nat
#> 205              nat
#> 206              nat
#> 207              nat
#> 208              nat
#> 209              nat
#> 210              nat
#> 211              nat
#> 212              nat
#> 213              nat
#> 214              nat
#> 215              nat
#> 216              nat
#> 217              nat
#> 218              nat
#> 219              nat
#> 220              nat
#> 221              nat
#> 222              nat
#> 223              nat
#> 224              nat
#> 225              nat
metadata_hrrr(c("TMP_2MAGL", "TMP_SFC", "TMP_850MB"))
#>   short_name variable   long_name            level units
#> 1  TMP_2MAGL      TMP Temperature 2 m above ground     K
#> 2    TMP_SFC      TMP Temperature          surface     K
#> 3  TMP_850MB      TMP Temperature           850 mb     K
#>                                                       layer_name
#> 1 2[m] HTGL=Specified height level above ground; Temperature [C]
#> 2                   SFC=Ground or water surface; Temperature [C]
#> 3               85000[Pa] ISBL=Isobaric surface; Temperature [C]
#>           products
#> 1 prs;nat;sfc;subh
#> 2      prs;nat;sfc
#> 3          prs;sfc
metadata_hrrr("TMP", level = "850 mb")
#>   short_name variable   long_name  level units
#> 1  TMP_850MB      TMP Temperature 850 mb     K
#>                                         layer_name products
#> 1 85000[Pa] ISBL=Isobaric surface; Temperature [C]  prs;sfc
metadata_hrrr("APCP_SFC", accumulation = 1)
#>   short_name variable           long_name   level  units
#> 1   APCP_SFC     APCP Total Precipitation surface kg/m^2
#>                                                          layer_name
#> 1 SFC=Ground or water surface; 01 hr Total precipitation [kg/(m^2)]
#>           products
#> 1 prs;nat;sfc;subh

# Resolve a unique short name to its full reference layer name.
temperature <- metadata_hrrr("tmp_2magl")
temperature[, c("short_name", "long_name", "level")]
#>   short_name   long_name            level
#> 1  TMP_2MAGL Temperature 2 m above ground
layer_names <- c(
  "2[m] HTGL=Specified height level above ground; Temperature [C]",
  "2[m] HTGL=Specified height level above ground; Dew point temperature [C]",
  "85000[Pa] ISBL=Isobaric surface; Temperature [C]"
)
which(layer_names %in% temperature$layer_name)
#> [1] 1
paste0(temperature$short_name, "_20210504_0200")
#> [1] "TMP_2MAGL_20210504_0200"

# Access the standalone CSV directly.
system.file("extdata", "df_hrrr.csv", package = "amadeus")
#> [1] "/home/runner/work/_temp/Library/amadeus/extdata/df_hrrr.csv"
```
