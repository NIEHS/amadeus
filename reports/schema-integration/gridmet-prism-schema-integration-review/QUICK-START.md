# Quick start

## Saved user testing

Run from the `reports/schema-integration/gridmet-prism-schema-integration-review` directory in a repository checkout, or the extracted `gridmet-prism-schema-integration-review` directory in a standalone testing archive.

R and the packages `jsonlite`, `digest`, `DBI` and `duckdb` are required. The helper checks availability, captures logs and writes a result report. It does not install packages or download data. Run:

```bash
Rscript tools/user_test.R saved replays/quick-start user-01
```

Use a new output directory each time. A successful run ends with `USER TEST PASS`. Start with `replays/quick-start/USER-TEST-RESULTS.md`, then open `test-summary.csv`, `checkpoint-results.csv`, `rejection-results.csv` and `user-test-receipt.json` in the same directory. The optional final argument identifies the tester; it does not automatically establish independent testing.

`user-test-report.tar.gz` collects compact diagnostics for review. Raw grids, databases and deliberately modified publications are excluded. Review the report before sharing it and complete the human assessment in `TEST-REPORT-TEMPLATE.md`.

| Dataset | Ordinary records | Historical-average / prior-year results | Percentile results | Ordinary SQL rules | Heat SQL rules |
| --- | ---: | ---: | ---: | ---: | ---: |
| gridMET | 32 | 4 | 4 | 20 | 37 |
| PRISM | 14 | 4 | 4 | 20 | 37 |

Both datasets should report successful publication guards and queries. Every rule in each output `saved/<dataset>/ordinary-rules.csv` and `heat-rules.csv` should have zero violations. All four rejection demonstrations should report `passed=TRUE`, meaning deliberately invalid copies were detected. Package versions, execution identity and stage logs are captured automatically. If dependencies are missing, open the failure report and `package-versions.csv` before retrying in a new directory.

The helper calls the existing saved replay, which remains available directly as `Rscript tools/replay_saved.R NEW_OUTPUT`. Expanded saved publications and their query files are below `replays/quick-start/saved/`.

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
