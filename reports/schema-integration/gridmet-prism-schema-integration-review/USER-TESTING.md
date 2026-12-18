# User Testing Guide

## First goal

Start with a **workflow replay**, then a small fresh native request. A new public `amadeus::` API is a separate package decision. This review installs no package hooks and adds no public functions to Amadeus. An API wrapper could later call the same implementation after successful independent user testing, with an opt-in capture interface and package-maintainer review.

An automated replay in a clean location on the maintainer's host is evidence of packaging portability. It does not establish independent user testing or cross-platform qualification.

## 1. Read without running

Clone the repository branch containing this implementation:

```bash
git clone --single-branch --branch gridmet-catalog-schema-integration-review git@github.com:NIEHS/amadeus.git amadeus-review
cd amadeus-review/reports/schema-integration/gridmet-prism-schema-integration-review
```

Open `README.md`, `VALIDATION-PROTOCOL.md` and `evidence/shared/end-to-end-summary.csv`. Then open `evidence/gridmet/snapshot/ordinary/` and its heat counterpart, followed by PRISM. These are selected readable copies of instances, values, validation and acceptance evidence. They are not complete publication folders to pass to query scripts. Complete publications are in the two ZIP archives; the replay expands them safely.

## 2. Run the saved evidence

Requires R with `jsonlite`, `digest`, `DBI` and `duckdb`. Saved replay does not require raw grids, Amadeus, terra, LinkML, Python, Quarto or an AI service. Install missing packages in a supported R library. A source build of DuckDB may require substantial compiler resources; a compatible existing installation can be used.

```bash
Rscript -e 'p<-c("jsonlite","digest","DBI","duckdb"); print(setNames(vapply(p,requireNamespace,logical(1),quietly=TRUE),p))'
Rscript tools/replay_saved.R replays/first-review
```

Use a new output folder on every repeat. Expected final output: `SAVED REPLAY PASS`. Open:

```text
replays/first-review/replay-summary.csv
replays/first-review/replay-receipt.json
replays/first-review/gridmet/ordinary-query.csv
replays/first-review/gridmet/comparisons-query.csv
replays/first-review/gridmet/percentiles-query.csv
replays/first-review/gridmet/ordinary-lineage-query.csv
replays/first-review/gridmet/heat-lineage-query.csv
replays/first-review/prism/ordinary-query.csv
replays/first-review/prism/comparisons-query.csv
replays/first-review/prism/percentiles-query.csv
```

Expect 32 and 14 ordinary observations respectively, four mean/prior-year results and four percentile results per dataset, with all 20 ordinary and 37 heat SQL rules reporting zero violations. Guards check the complete owned publication before querying. The receipt records the tester's R/package versions. This proves saved integrity/query compatibility and stored-rule outcomes; it does not repeat native extraction, recalculate the historical observations or establish new acquisition evidence.

## 3. Fresh native ordinary request

Fresh native execution requires an **accessible source index and actual source files** with verified hashes. The Amadeus installation and its spatial dependencies must support the selected workflow. The qualified commit is recorded in `BUILD-RECORD.json`; relevant package changes require affected checks to be repeated.

Required R packages used directly by the ordinary path: `amadeus`, `terra`, `ncdf4`, `sf`, `xml2`, `jsonlite`, `jsonvalidate`, `digest`, `DBI`, `duckdb`, plus their package dependencies. Runtime reads compiled JSON/SQL artifacts; YAML and LinkML are maintainer build inputs.

Create a local folder outside the review inputs, copy a request and `sites.csv` there, and keep `sites_csv` relative to that request. The minimum source-index columns are:

```text
dataset,variable,date,path,sha256
```

PRISM also needs `metadata_xml,metadata_sha256`; when supplied, `receipt,receipt_sha256` must identify the real acquisition. Keep the PRISM native filename and paired XML basename intact. A relative grid path is resolved against the index directory; use absolute tester-local paths for XML and receipt columns. No synthetic receipt or relabeled variable is permitted.

Begin with `dataset-workflow/examples/gridmet-precipitation-only.json`, then the complete 16-variable gridMET and seven-variable PRISM request examples once sources are provisioned:

```bash
cd integration
Rscript dataset-workflow/R/run.R /path/to/request.json /path/to/verified-source-index.csv /path/to/new-ordinary-output
Rscript dataset-workflow/R/query.R /path/to/new-ordinary-output values
Rscript dataset-workflow/R/query.R /path/to/new-ordinary-output lineage
```

To coordinate ordinary output and optional heat metrics, copy `dataset-workflow/examples/workflow-gridmet.json` or `workflow-prism.json`, supply the tester-local request/index and a complete accepted reference publication whose source assets are accessible, then run:

```bash
Rscript dataset-workflow/R/run_workflow.R /path/to/workflow-config.json /path/to/new-workflow-output
```

The saved ZIP is sufficient for saved queries. It does **not** provision all external raw reference assets needed to create a new derived publication. A genuinely fresh reference workflow may need 930 calendar-window dates plus a prior-year date per dataset and associated processing/storage. Plan that separately; do not make it the tester's first exercise. `metric_cache_index` is the explicit alternative to `reference_publication`, not an additional required input.

## 4. Return a compact test report

Use [TEST-REPORT-TEMPLATE.md](TEST-REPORT-TEMPLATE.md) to record the execution mode, checkpoint outcomes and evidence locations. Supported heat request fields and fixed profile settings are described in [METRIC-INPUTS.md](METRIC-INPUTS.md).

Provide branch commit, package/session information, command and request, source-index hashes, replay or workflow receipt, query summary and complete final error/log if unsuccessful. For a fresh run also provide acceptance/validation/database receipts, or clearly state which were not created. Keep real absolute paths in the private diagnostic record and redact sensitive paths before public sharing. Do not commit raw caches, credentials or the tester's whole environment.

Ask the tester to confirm whether they needed undocumented steps and whether the four-checkpoint explanation matched what they saw. A second location/date is the next coverage increment. After that, decide whether an Amadeus API wrapper reduces user work without duplicating validation.
