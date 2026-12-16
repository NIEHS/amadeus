# Heat exposure request inputs

Heat metrics are an optional extension to ordinary daily observations. The qualified heat profiles use daily maximum temperature: gridMET `tmmx` and PRISM `tmax`. Other ordinary variables do not automatically become heat metric inputs.

## User-supplied request fields

| Field | Requirement / default | Example | Restriction |
| --- | --- | --- | --- |
| `profile` | Required | `gridmet-tmax-reference-review-v1` or `prism-tmax-reference-review-v1` | Selects a qualified dataset/Tmax profile; variable and native interpretation come from the profile |
| `target_date` | Required | `2025-02-05` | Valid date, year 2021 or later under the current profiles; matching target observations must be available |
| `sites_csv` | Required | `sites.csv` | Site IDs and coordinates must match the request and supplied observations |
| `metrics` | Required, nonempty selection | `["selected_prior_year", "historical_average", "percentile"]` | Select one or more supported metric names without duplicates |
| `reference_year` | Required for `selected_prior_year`; no default | `2021` | Earlier than the target year; gridMET year at least 1979, PRISM at least 1981; omit when this metric is not selected |
| `historical_baseline_start_year` | Optional with `historical_average`; default 1991 | `2001` | Supply together with end year; inclusive first year |
| `historical_baseline_end_year` | Optional with `historical_average`; default 2020 | `2020` | Supply together with start year; inclusive last year |

Selected historical-average years must be integers, form a continuous interval of at least two years, and precede the target year. The first year must be within source support: 1979 or later for gridMET, 1981 or later for PRISM. Omit both historical-baseline fields when `historical_average` is not selected. Incomplete reference observations are rejected under the qualified policy. Omitted baseline fields resolve to 1991–2020 only when that period satisfies the target-year and availability requirements.

## Metric meaning and calculation

| Metric | Interpretation | Reference selection | SQL implementation |
| --- | --- | --- | --- |
| `selected_prior_year` | Target daily Tmax minus Tmax on the same calendar date at the same site in the chosen prior year | User `reference_year` | `integration/contracts/target-minus-single-year.sql` |
| `historical_average` | Target daily Tmax minus the arithmetic mean of same-calendar-date Tmax at the same site across all selected reference years | User start/end years, or the valid profile default | `integration/contracts/target-minus-reference.sql` |
| `percentile` | Whether target daily Tmax meets or exceeds a reference-distribution P90/P95 threshold | Fixed qualified profile described below | `integration/contracts/percentile-threshold.sql` |

The schema defines and constrains request/result structure and scientific policy. `integration/R/reference_policy.R` resolves reference periods; `integration/R/metrics.R` executes the SQL in DuckDB. The storage boundary validates the resulting instance and relationships before acceptance. Values are obtained from native execution or verified accepted observations; the request does not ask users to type target temperatures.

## Profile-controlled percentile settings

The current request schemas do **not** expose editable percentile probabilities, percentile baseline years, calendar-window width or quantile method. Selecting `percentile` uses:

- Reference years: **1991–2020**.
- Calendar window: **±15 days**, including the target calendar day.
- Probabilities: **0.90 and 0.95**.
- Quantile method: continuous linear interpolation, **type 7**.
- Event rule: target temperature **greater than or equal to** its threshold.

Changing the historical-average years does not change these percentile settings. Alternative percentile definitions require a reviewed profile/contract change and new qualification, rather than extra fields in a user request. Unknown request fields are rejected by the generated schemas.

## Example

```json
{
  "profile": "gridmet-tmax-reference-review-v1",
  "target_date": "2025-02-05",
  "sites_csv": "sites.csv",
  "metrics": ["selected_prior_year", "historical_average", "percentile"],
  "reference_year": 2021,
  "historical_baseline_start_year": 2001,
  "historical_baseline_end_year": 2020
}
```

For PRISM, select `prism-tmax-reference-review-v1` and provide compatible PRISM observations/reference inputs. Existing examples are in `integration/examples/`. Scientific approval of metric definitions, reference choices and acceptance policies remains pending.
