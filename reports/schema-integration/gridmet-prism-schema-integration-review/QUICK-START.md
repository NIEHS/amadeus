# Quick start

## Saved replay

Run from the `reports/schema-integration/gridmet-prism-schema-integration-review` directory in a repository checkout.

R and the packages `jsonlite`, `digest`, `DBI` and `duckdb` are required. Check availability:

```bash
Rscript -e 'p<-c("jsonlite","digest","DBI","duckdb"); ok<-setNames(vapply(p,requireNamespace,logical(1),quietly=TRUE),p); print(ok); stopifnot(all(ok))'
```

Install missing packages in a supported R library, then run:

```bash
Rscript tools/replay_saved.R replays/quick-start
```

Use a new output directory for each replay. A successful run ends with `SAVED REPLAY PASS` and creates `replays/quick-start/replay-summary.csv` and `replay-receipt.json`.

| Dataset | Ordinary records | Historical-average / prior-year results | Percentile results | Ordinary SQL rules | Heat SQL rules |
| --- | ---: | ---: | ---: | ---: | ---: |
| gridMET | 32 | 4 | 4 | 20 | 37 |
| PRISM | 14 | 4 | 4 | 20 | 37 |

Both datasets should report successful publication guards and queries. Every rule in each output `ordinary-rules.csv` and `heat-rules.csv` should have zero violations. The replay receipt records R and package versions.

## Execution modes

| Mode | Inputs | Work performed | Evidence established |
| --- | --- | --- | --- |
| Saved replay | Included complete publication archives | Verify publication identities, rerun stored positive SQL, query accepted databases | Integrity and query compatibility of saved evidence |
| Fresh native execution | Request, sites, accessible source files and verified source index | Run native Amadeus processing/calculation, record observed calls, validate and store ordinary observations | New execution and acceptance evidence for the selected request |
| Fresh heat derivation | Heat request, accepted target observations and accessible verified reference inputs | Bind target/references, calculate selected metrics, validate and publish derived results | New derivation and acceptance evidence; reused observations retain their original history |

Saved replay does not perform acquisition or repeat native extraction. Fresh native execution needs the Amadeus/spatial dependencies listed in [execution instructions](USER-TESTING.md). Fresh heat derivation needs complete reference observations and any source assets required by the selected import/extraction mode; the saved archives do not include the full external raw source cache.

## Next actions

- Follow [one record per dataset](RECORD-WALKTHROUGH.md) from request to query, including an expected rejection.
- Follow [USER-TESTING.md](USER-TESTING.md) for source-index requirements and native execution commands.
- Consult [METRIC-INPUTS.md](METRIC-INPUTS.md) for supported heat request fields and fixed profile settings.
- Record outcomes using [TEST-REPORT-TEMPLATE.md](TEST-REPORT-TEMPLATE.md).
- Review [VALIDATION-STATUS.md](VALIDATION-STATUS.md) for coverage and pending scientific approvals.
