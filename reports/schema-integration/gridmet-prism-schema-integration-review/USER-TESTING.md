# User Testing Guide

## Objective and execution modes

A participating user should be able to follow this guide, run a documented command, inspect the four checkpoints and return useful evidence without changing schema rules or scientific code.

| Test | Inputs | Expected outcome | What it establishes |
| --- | --- | --- | --- |
| Saved evidence | Included complete publication archives | Both datasets queried; 32 gridMET and 14 PRISM ordinary rows; four comparison and four percentile rows per dataset; four expected rejection demonstrations | Publication integrity, stored SQL/query compatibility and isolated rejection behavior |
| Small native request | One prepared request, sites and real verified source files/index | Two ordinary rows for the selected precipitation variable at Raleigh and Denver | New native execution and storage-boundary acceptance for the selected inputs |
| Full supported daily workflow | Sources/index for the selected 16 gridMET or seven PRISM variables | Complete requested site/date/variable membership and accepted storage | Broader native daily coverage within the selected fixture |
| Optional heat derivation | Heat request plus compatible target/reference observations and required source access | Selected comparison/percentile results and heat acceptance | New derivation; reused observations retain original execution history |

An automated maintainer run does not establish independent user testing. Tester independence and scientific approval require human review. No public `amadeus::` API or package hook is installed by the testing tools.

## 1. Obtain the implementation

A standalone testing archive can be extracted and opened directly at its `gridmet-prism-schema-integration-review/` directory. Saved testing needs the included files and four R packages; Git identity is recorded when available, while the package/contract fingerprints identify the tested artifacts in either delivery format.

For a repository checkout, use the branch/version that includes `tools/user_test.R`:

```bash
git clone --single-branch --branch gridmet-catalog-schema-integration-review git@github.com:NIEHS/amadeus.git amadeus-review
cd amadeus-review/reports/schema-integration/gridmet-prism-schema-integration-review
```

Read `README.md` and `QUICK-START.md` first. Use [RECORD-WALKTHROUGH.md](RECORD-WALKTHROUGH.md) to connect actual records and named rules. Use a new result directory for every execution.

[AMADEUS-WORKFLOW-INTEGRATION.md](AMADEUS-WORKFLOW-INTEGRATION.md) explains the current native runner and the proposed installed package interface. A saved or native testing command does not install new hooks into ordinary Amadeus functions.

## 2. Run saved user testing

Requires R with `jsonlite`, `digest`, `DBI` and `duckdb`. A supported existing installation can be used. The helper checks dependencies and reports missing packages; it does not install packages, contact an AI service, download data or change the scientific implementation.

```bash
Rscript tools/user_test.R saved replays/user-001 user-01
```

The last argument is an optional tester identifier. Expected final message: `USER TEST PASS`. Open:

```text
replays/user-001/USER-TEST-RESULTS.md
replays/user-001/test-summary.csv
replays/user-001/checkpoint-results.csv
replays/user-001/rejection-results.csv
replays/user-001/user-test-receipt.json
```

The helper calls the existing replay. It verifies owned publication artifacts, reruns the stored 20 ordinary and 37 heat SQL rules per dataset, and queries values and lineage. The lower-level command remains available as `Rscript tools/replay_saved.R NEW_OUTPUT`.

### Understand the checkpoint report

| Checkpoint | Saved test status | Meaning |
| --- | --- | --- |
| 1. Build/pin | Reused evidence | Current pinned artifacts are checked; LinkML generation is not rerun |
| 2. Request/source/native execution | Not exercised | Saved replay does not download, process or calculate new observations |
| 3. Post-calculation acceptance | Reused evidence | Saved acceptance is verified and positive SQL is rerun; full instance construction/writer acceptance is not repeated |
| 4. Publication verification/query | Passed | Owned artifacts and database identities are guarded before queries |

This report prevents a saved replay from being presented as new end-to-end native execution.

### Understand the rejection demonstrations

For each dataset the helper works on isolated copies:

1. It changes one observation's unit in a copied DuckDB database and executes the existing `catalog_unit_binding` SQL rule. One or more violations must be reported. This demonstrates the semantic rule, not a repeat of the full writer gate.
2. It changes an owned Parquet file in a copied publication and invokes the actual guarded query. The query must reject it with `CHANGED_PUBLICATION_FILE`.

All four rejection rows should report `passed=TRUE`: the expected invalid condition was detected. Files under `negative-cases/` are deliberately invalid copies. They are not accepted output or inputs for subsequent scientific processing. Original accepted files remain unchanged. Broader full-writer/schema rejection evidence is retained in `evidence/layout-qualification/`.

### Inspect the connected results

```text
replays/user-001/saved/gridmet/ordinary-query.csv
replays/user-001/saved/gridmet/ordinary-lineage-query.csv
replays/user-001/saved/gridmet/comparisons-query.csv
replays/user-001/saved/gridmet/percentiles-query.csv
replays/user-001/saved/prism/ordinary-query.csv
replays/user-001/saved/prism/ordinary-lineage-query.csv
replays/user-001/saved/prism/comparisons-query.csv
replays/user-001/saved/prism/percentiles-query.csv
```

The record walkthrough uses the same precipitation variable/site/date as these results. Complete expanded publications are below `saved/<dataset>/`; selected repository snapshots are inspection copies, not complete query inputs.

## 3. Prepare a small native request

The native path requires `amadeus`, `terra`, `ncdf4`, `sf`, `xml2`, `jsonlite`, `jsonvalidate`, `digest`, `DBI` and `duckdb`, including their dependencies. Package versions are recorded rather than silently replaced. The qualified package identity is in `BUILD-RECORD.json`; different relevant package versions need their own outcome evidence.

Create a PRISM workspace:

```bash
export USER_TEST_WORKSPACE="$HOME/amadeus-user-testing/prism-inputs"
Rscript tools/user_test.R prepare prism "$USER_TEST_WORKSPACE"
```

Use `prepare gridmet` with a different directory for gridMET. Preparation creates:

| File | Role |
| --- | --- |
| `request.json` | One precipitation variable (`ppt` or `pr`), 2025-02-05, both example sites |
| `sites.csv` | Raleigh and Denver IDs/coordinates |
| `source-index.csv` | Headers only; actual source entries are still required |
| `workflow.json` | Connects the request and source index through relative paths |
| `WORKSPACE.md` | Explains the remaining input step |

`USER TEST WORKSPACE READY` means preparation succeeded. It does not mean sources were acquired or the schema workflow executed. No values, hashes or acquisition history are fabricated.

### Obtain actual sources

Use a supplied verified source set, or acquire a source using the existing Amadeus functionality. The small PRISM example can use the provided acquisition utility:

```bash
Rscript integration/dataset-workflow/tools/acquire_prism_daily.R "$HOME/amadeus-user-testing/sources/prism" 20250205 ppt
```

This is an explicit provider download using Amadeus, separate from saved testing. Retain the paired XML and acquisition receipt. A gridMET single-day request uses a matching annual source file; acquisition size is not limited to the requested day. No acquisition is performed automatically by `prepare`, `saved` or the dataset coordinator.

### Populate the source index from real files

Set `USER_TEST_SOURCE` to the actual NetCDF file. For PRISM, also set `USER_TEST_XML` to its paired provider XML. Set `USER_TEST_RECEIPT` only when an actual acquisition receipt is available.

```bash
export USER_TEST_SOURCE='/absolute/path/to/prism_ppt_us_25m_20250205.nc'
export USER_TEST_XML='/absolute/path/to/prism_ppt_us_25m_20250205.xml'
export USER_TEST_RECEIPT='/absolute/path/to/acquisition.json'
```

Generate one source row for the prepared single-variable/day request:

```bash
Rscript - <<'RS'
workspace <- Sys.getenv("USER_TEST_WORKSPACE")
stopifnot(nzchar(workspace))
request <- jsonlite::read_json(file.path(workspace, "request.json"))
stopifnot(length(request$variables) == 1L, request$start_date == request$end_date)
source <- normalizePath(Sys.getenv("USER_TEST_SOURCE"), mustWork = TRUE)
sha <- function(p) digest::digest(file = p, algo = "sha256")
entry <- list(dataset = request$dataset, variable = request$variables[[1]],
              date = request$start_date, path = source, sha256 = sha(source))
if (request$dataset == "prism") {
  xml <- normalizePath(Sys.getenv("USER_TEST_XML"), mustWork = TRUE)
  entry$metadata_xml <- xml
  entry$metadata_sha256 <- sha(xml)
  receipt <- Sys.getenv("USER_TEST_RECEIPT")
  if (nzchar(receipt)) {
    receipt <- normalizePath(receipt, mustWork = TRUE)
    entry$receipt <- receipt
    entry$receipt_sha256 <- sha(receipt)
  }
}
write.csv(as.data.frame(entry), file.path(workspace, "source-index.csv"), row.names = FALSE)
RS
```

This recipe hashes actual files. Source element/date/unit/interval meaning is still checked during native execution; a hash alone does not establish those meanings. Keep PRISM source filenames and paired metadata names intact. For supplied multi-row indexes, grid paths may be relative to the index directory; use accessible absolute paths for XML and receipt columns.

## 4. Execute native user testing

```bash
Rscript tools/user_test.R workflow "$USER_TEST_WORKSPACE/workflow.json" replays/native-prism-001 user-01
```

Expected final message: `USER TEST PASS`. For the prepared request, `test-summary.csv` should show two ordinary records. Checkpoints 2–4 are executed, while checkpoint 1 consumes the existing build artifacts. The helper captures native workflow logs, invokes guarded queries and performs two rejection demonstrations on copies.

For an ordinary-only request, `heat_selected=FALSE` and metric-count fields are `NA` (not applicable). Those summary fields are distinct from scientific observation values, which must remain finite under the current policy.

Open `USER-TEST-RESULTS.md`, `test-summary.csv`, `checkpoint-results.csv` and `rejection-results.csv` in the result directory. The complete ordinary publication is at `workflow/ordinary/`; inspect `schema-instance.json`, `validation-results.json`, `acceptance.json` and `database-receipt.json` there.

To expand coverage, replace the single-variable request with supported variables from `integration/dataset-workflow/examples/` and provision every requested source/date entry. Use a new output directory. Two sites and one day produce 32 ordinary rows for all 16 gridMET variables or 14 for all seven PRISM variables.

## 5. Optional heat extension

A workflow configuration may include `heat_request` and exactly one reference mode: `reference_publication` or `metric_cache_index`. See the supplied workflow examples and [METRIC-INPUTS.md](METRIC-INPUTS.md). The helper passes that configuration to the existing coordinator and captures guarded comparison/percentile queries when heat is selected.

A complete saved publication is sufficient for saved queries. Creating a new derived publication also requires the reference observations and external assets required by its import/extraction mode. Historical reference preparation may involve 930 window dates plus a selected prior-year date. Coordinate that input set separately from the first native smoke test. The helper does not silently initiate historical downloads or claim reused observations as new native calculations.

## 6. Diagnose and report

| Situation | Next step |
| --- | --- |
| `Rscript` is not found | Activate an installed R environment or module before testing; no R validation has run |
| Repository access fails | Resolve repository access/authentication before testing; this is separate from schema acceptance |
| Missing package | Read `package-versions.csv`; install the missing dependency in a supported library and use a new result directory |
| `OUTPUT_EXISTS` | Choose a new directory; existing results are preserved and do not describe a new attempt |
| Missing configuration or source | Read `user-test-receipt.json`, stage results and child logs; correct the input path/index |
| `CHILD_FAILED` | Open the named log and `.stderr.log`; native child details also appear below `workflow/` |
| Source/contract identity mismatch | Establish which bytes/version changed; do not bypass the check or alter accepted receipts |
| `SEMANTIC_RULE` failure | Record the rule, request and source identity; review the invalid condition before changing scientific policy |
| Errors inside `negative-cases/` | Expected only when listed as successful rejection demonstrations; inspect `rejection-results.csv` and the overall test status |

On a failure after output creation, the helper writes stage results and `USER-TEST-RESULTS.md`, exits nonzero, and writes a JSON receipt when `jsonlite` is available. Missing optional output files do not imply success. No source files or accepted publications are repaired automatically.

Use [TEST-REPORT-TEMPLATE.md](TEST-REPORT-TEMPLATE.md) for the human assessment. `user-test-report.tar.gz` collects selected summaries, checkpoint/rejection results, receipt, package/environment information and logs. It excludes grids, databases, deliberately modified publications and full query tables. Review it before sharing. If archive creation is unavailable, return the listed report files directly.

The receipt records Git identity when available, whether the package is tracked in that commit, working-tree changes, current contract/package-manifest hashes, testing-helper hash and configuration identity. Generated workspaces and raw sources stay outside the committed implementation inputs.

Stage times are elapsed seconds for this test only. Peak memory is not measured, and these runs are not controlled performance benchmarks. AI is not an execution dependency. User identity text alone does not establish an independent test, and automated technical success does not grant scientific approval.
