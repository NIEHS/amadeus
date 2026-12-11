# Read evidence or create a new complete publication

## Dependencies and scope

Ordinary users do not need to edit YAML, curate catalogs, build LinkML or run developer mutation suites. The current demonstration uses a request JSON, sites CSV and one R runner; metric/reference choices remain scientific user input.

The tested host used R 4.3.2 and Amadeus 2.1.2. Runtime dependencies include terra, ncdf4, sf, xml2, jsonlite, jsonvalidate, digest, DBI and DuckDB; see `evidence/shared/observed-spatial-environment.json` from the package root for observed versions/libraries. These observations are not a universal minimum-version guarantee. Use an Amadeus installation with the tested native capabilities. Cloning this review branch does not itself install that package. A different underlying package version requires appropriate qualification.

Python/LinkML are developer build tools. Python utilities below are optional maintainer QA, not dependencies of the R user workflow. No AI service is called by the implementation.

## Read the saved review evidence

Open the two datasets' `results.csv`, `inputs/request.json`, `inputs/effective-reference-periods.json`, `schema-instance.json` and qualification summaries under the package's `evidence/` directory. Inspect Parquet as selected evidence, not as proof of semantic validity by file typing alone.

These reduced snapshots omit databases and some owned input/science files. Their original acceptance snapshots/manifests are retained unchanged. Do not run `query_store.R` on a reduced snapshot. Each dataset's `ORIGINAL-RUNS.json` identifies original complete local publications for the current host; these paths are observational references, not portable user dependencies.

## Run gridMET from a verified cache

From `integration/`, provide cached Tmax sources covering the target/prior year and requested reference dates. The qualification used two annual files plus 60 bounded reference subsets, whose acquisition history was not invented. The raw sources are not distributed here. The indexer does not download files.

```bash
Rscript tools/index_cache.R gridmet-cache-index.csv /absolute/path/to/gridmet/cache
echo '{"cache_index":"gridmet-cache-index.csv"}' > gridmet-config.json
Rscript R/run_request.R --request examples/all-metrics.json --config gridmet-config.json --output-root outputs/gridmet
Rscript R/run_request.R --request examples/gridmet-custom-2001-2020.json --config gridmet-config.json --output-root outputs/gridmet
```

The first request tests default 1991–2020 average years. The second selects 2001–2020 explicitly. Both retain the independent percentile reference. Use a dedicated output folder for each qualification pair, without unrelated requests.

## Run PRISM

These examples require 932 daily grids, including the target and selected reference year. Acquisition is a deliberate network step. Reuse verified cache receipts and avoid repeated downloads just to inspect evidence.

```bash
Rscript tools/plan_prism_sources.R examples/prism-full-baseline.json prism-dates.csv
Rscript tools/acquire_prism.R cache/prism prism-dates.csv
Rscript tools/index_prism_cache.R cache/prism prism-cache-index.csv
echo '{"cache_index":"prism-cache-index.csv"}' > prism-config.json
Rscript R/run_request.R --request examples/prism-full-baseline.json --config prism-config.json --output-root outputs/prism
Rscript R/run_request.R --request examples/prism-selected-baseline.json --config prism-config.json --output-root outputs/prism
```

The adapter currently requires the acquisition receipt's Amadeus version to match the replay installation. Cross-version shared-cache reuse needs a reviewed policy. The supplied acquisition routine pauses as needed and resumes from verified receipts; it is not automatically invoked during the cached runner.

## Inspect and query your new run

The runner prints a new complete run directory. Inspect `results.csv`, `acceptance.json`, `database-receipt.json`, the schema instance and effective-reference-periods.json. Successful receipt flags remain technical, with scientific/production approvals false.

Replace the placeholder with the actual directory printed by the runner:

```bash
Rscript R/query_store.R outputs/gridmet/PRINTED_RUN_DIRECTORY query-original-comparisons
Rscript R/query_store.R outputs/gridmet/PRINTED_RUN_DIRECTORY query-results
Rscript R/query_store.R outputs/gridmet/PRINTED_RUN_DIRECTORY query-lineage
```

The same query script works for a new PRISM publication. Hash guards run automatically. Request/source preflight errors may occur before a run folder is created; failures after creation write `failure.json` and do not produce accepted output.

## Maintainer qualification only

Use fresh output directories; mutation tools refuse to overwrite an existing mutation database. They operate on copies, not accepted originals.

```bash
Rscript tools/qualify.R /absolute/path/to/complete/run qa/new-case
python3 tools/audit_gridmet_custom_baseline.py --default /path/to/gridmet-default-run --custom /path/to/gridmet-custom-run --output qa/gridmet-pair
python3 tools/audit_full_baseline.py --runs outputs/prism --output qa/prism-pair
```

The paired audit fixtures intentionally expect these documented target/profile/period cases; a different scientific case needs corresponding test expectations. `run_full_qualification.py` is a PRISM-specific maintainer orchestrator, not a second user runtime. Do not run it to merely view saved results.

Editing pinned model/policy/runtime files requires a reviewed rebuild and acceptance replay. The developer build entry point is `tools/build_runtime.py`; its `--tool-library` option can select an existing LinkML installation. Rebuilding only to make a drift error disappear does not establish validation equivalence.
