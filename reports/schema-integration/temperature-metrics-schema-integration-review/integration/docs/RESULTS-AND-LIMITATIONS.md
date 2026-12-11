# Results, review decisions and limitations

## Tested scope

Four current accepted runs use one frozen runtime digest: gridMET default 1991–2020 and fresh selected 2001–2020 average; PRISM explicit 1991–2020 and 2001–2020 average. Each includes selected-year, historical-average and percentile metrics at Raleigh and Denver on 2025-02-05. Selected reference year: 2021. The percentile distribution independently remains 1991–2020 ±15 days, type-7 P90/P95, inclusive >=.

Each run has 1,864 observations, four comparison results and four percentile results. There are 930 percentile dates/site across 30 years. The mean uses 30 or 20 same-calendar-date observations/site. Both all-metric requests retain the full percentile workload, so shortening the mean period does not reduce that source requirement.

## Mean comparisons

All means and differences below are displayed in Celsius; interval differences have the same numeric magnitude in K. These are within-dataset comparisons. Different products and daily intervals are not expected to yield equal temperatures across datasets.

| Dataset | Site | 1991–2020 mean | 2001–2020 mean | Target minus 30-year mean | Target minus 20-year mean |
|---|---|---:|---:|---:|---:|
| gridmet | Denver | 7.9267 | 7.2350 | +17.0233 | +17.7150 |
| gridmet | Raleigh | 11.2000 | 11.5900 | -3.0500 | -3.4400 |
| prism | Denver | 7.7164 | 7.3297 | -2.6531 | -2.2664 |
| prism | Raleigh | 11.6927 | 11.5174 | +13.8236 | +13.9989 |

Positive differences mean warmer than the selected reference. Percentile flags describe relative ambient warmth under the review definition, not independently approved clinical heat risk or a multi-day heatwave. Native controls establish extraction/contract consistency, not independent provider measurement truth.

## Validation evidence

| Check | gridMET | PRISM |
|---|---|---|
| Same runtime | Default/custom match the frozen shared contract | Both periods match that identical contract |
| Mean period | Exact dates, 30-versus-20 counts and independent arithmetic passed | Same |
| Percentile independence | Thresholds, flags and selected-year results unchanged | Same |
| Source identity | Same 62 cached scientific source assets; ordinary result files identical | Same 932 actual daily grids; native/control and conversion evidence checked for all observations |
| Semantic rejection | 37 targeted rule mutations and eight native-context edge cases passed per period | Same |
| Quantile and integrity | Four independent R quantile checks, ties, JSON cases and all publication guards passed per period | Same |
| Independent paired audit | 3,778 checks, mostly repeated unit/interval checks | 66 checks including full reference membership, source identity, conversions and intervals |
| Additional tests | Shared 17-case period-policy test; original implementation's eight metric outputs remain equivalent | 15 invalid-request/source cases rejected; six same-year daily-identity checks passed |

Audit counts are not counts of distinct scientific validation capabilities. The native-identity tests, source controls and mutation tests have their stated scope; they do not prove absence of every possible error. All four snapshots reference technically accepted complete local publications. Original snapshots/manifests were preserved during packaging, with selected retained files verified against those identities.

## Resource observations

The saved monitor measured PRISM cached-source user workflows at 190.0 s / 1179.6 MiB and 193.3 s / 887.6 MiB. These include native work, recording, normalization, metric SQL, validation and query creation; they exclude provider acquisition and the separate developer rejection suite. RSS is the Linux wait4 maximum for a subprocess or largest waited descendant, not summed simultaneous memory.

These single-host observations do not isolate schema overhead, establish a speedup, or support a cross-dataset performance comparison. Source hashing/readback and many row checks scan data. Quantile calculation needs reference values. Site counts, source counts, retained JSON/provenance, batch size and native extraction/controls need controlled scaling tests. No hidden reference cache or new optimization behavior was introduced during packaging.

## Remaining decisions and gaps

- Approve source unit/time authority, target/reference interpretation, the proposed percentile settings, missingness/acceptance policy and scientific exposure interpretation. Technical pass is not scientific approval.
- PRISM catalog is a local review proposal; raw gridMET producer catalog/shared-model alignment and model/version governance remain unresolved. Validating a metric publication does not prove complete catalog conformity to the shared model. The consolidation did not populate heat definitions into the raw producer JSON automatically.
- Native evidence is daily Tmax at two interior points in one calendar window. Current profiles accept targets from 2021. Leap-day targets, windows containing Feb 29 and cross-year windows reject. Polygons, weighted extractions, additional variables and broad calendar/spatial coverage are unqualified.
- This is the tested DuckDB path, not proof of Sedona/Arrow backend equivalence or SQL portability. Ordinary gridMET target/prior-year calls and cached reference decoding are explicitly different from PRISM's per-day native reference operations.
- Cross-host/package replay, cache relocation/cross-version policy, robust failure/interruption recording, concurrency and recovery need further qualification. PRISM currently requires acquisition receipt and replay Amadeus versions to match. Successful provenance is demonstrated; complete operational failure history is not established by these tests.
- Approval/version rules and production packaging/API adoption need human agreement. The candidate has not been installed into every Amadeus workflow or package namespace.

Recommended next step: review this exact bundle, resolve catalog/scientific/version decisions, obtain an independent supported-host replay, and then qualify failure/recovery and controlled scale. Future reusable reference products must be keyed by source, location/extraction, policy and code identity with explicit invalidation and equivalent tests; they are not implemented here.

AI assisted development, test execution/review and documentation. Deterministic code performs calculations and technical acceptance. Human scientific and release decisions remain pending.
