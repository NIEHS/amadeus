# Branch compatibility and acceptance review

The metrics addition was applied to an isolated checkout of the actual pushed `gridmet-catalog-schema-integration-review` branch at `e4d0a52ec0e67182bd3b8d822fa0a519fe8f85da`. Amadeus 2.1.2 was installed from that source and used for fresh ordinary science and all three request scenarios. All declared Imports/minimum versions passed after an isolated update to the branch's existing mirai dependency. No package source or existing tracked review file changed.

| Evidence | Outcome |
|---|---|
| All three metric families, two sites | 8 derived outputs accepted technically |
| New target date, one site, comparison families only | 2 outputs accepted technically |
| One-site percentile-only request | 2 flags accepted technically; comparison collections empty |
| Semantic SQL | 30 positive rules and 30 targeted rejection cases passed |
| Independent arithmetic | Four R type-7 quantile oracles and three inclusive-threshold cases passed |
| Structural checks | Valid instance plus three invalid type/required-field outcomes passed |
| Identity and request failures | Nine rejected requests/source/runtime identities; no acceptance record |
| Publication guard | Intact accepted; changed Parquet/instance and missing file rejected |
| Numerical continuity | All 8 results matched earlier qualified values within 1e-8; flags identical |
| Existing catalog review | Original integrity/consistency verification passed unchanged |

See evidence/request-summary.csv, evidence/BRANCH-QUALIFICATION.json and evidence/qualification/. Technical acceptance is specific to this scope. It is not scientific/production approval, a full Amadeus package check, or a live-download/backend/scaling qualification.

The branch contains a frozen wider review, not every runtime helper used by that prior experiment. Therefore this addition supplies a separate scoped metrics context/boundary. It has been qualified alongside the existing review and against the branch's actual Amadeus code, not as a rerun of all earlier full-publication paths.

This update contains only new metrics sources, contracts, examples, documentation and fresh selected evidence. It does not include previous-pilot bundles, caches, installed libraries, failed runs or complete database/Parquet publications. Selected acceptance snapshots refer to full runs retained separately and must not be treated as standalone executable publications. Keep those full runs and configured annual inputs in durable evidence storage.

Next: review human scientific/model/version decisions, inspect this exact folder, then manually update the existing branch. No staging, commit or push has been performed.
