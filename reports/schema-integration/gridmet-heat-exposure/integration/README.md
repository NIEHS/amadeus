# Native R heat exposure request candidate

Prepared 8 December 2026. **Technical review candidate; scientific, producer/model and production approvals are pending.** This is an optional external interface. It changes no Amadeus package code, public arguments or ordinary scientific calls. It uses no AI at execution time and launches no Python runtime process.

The candidate replaces reliance on the incomplete historical parent with a new, independently recorded, catalog-only context and a small relational bridge. It is not restoration of the original full storage-boundary release. No earlier pilot bundle, run evidence or gap-audit payload is included in this addition. The existing branch review is left intact.

## What users do

1. Install Amadeus and the integration dependencies below. Have approved cached source files available.
2. Create a sites CSV with `site_id,lon,lat`, following `examples/sites.csv`.
3. Copy an example request JSON; choose the target date, metric families and, for a single-year comparison, the earlier reference year.
4. Point a configuration JSON at the source-cache index prepared by the maintainer.
5. Run one command and inspect `results.csv` and the receipts in the printed run folder.

From this directory:

```bash
Rscript R/run_request.R --request examples/all-metrics.json --config /path/to/config.json --output-root /path/to/runs
```

`examples/config.example.json` shows the configuration format. Relative sites paths resolve from the request; a relative cache-index path resolves from the configuration; relative source paths in the index resolve from the index. No developer home directory or package-library location is embedded in the runtime. Use your normal R library configuration.

Users do not write SQL, edit YAML/JSON Schema, call a separate validator, or assemble reference records manually. Compared with ordinary Amadeus, the optional metrics feature adds a request/profile selection and access to the reference cache. It is not yet a built-in Amadeus API. Maintainers prepare the cache; there is no automatic network fallback.

## Three metric families

| Request metric | SQL execution in DuckDB | Meaning |
|---|---|---|
| `selected_prior_year` | `contracts/target-minus-single-year.sql` | Target daily maximum temperature minus the same date/site in the chosen earlier year. |
| `historical_average` | `contracts/target-minus-reference.sql`, `AVG(value)` | Target minus the mean of 30 same-date observations from 1991–2020. |
| `percentile` | `contracts/percentile-threshold.sql`, `quantile_cont(value,0.90/0.95)` and `>=` | Compare target with the pooled 31-day calendar window across 1991–2020; 930 reference days/site. |

Select any subset in the request. `reference_year` is required only for `selected_prior_year`. The profile fixes `tmmx`, Kelvin inputs, a nominal 07:00 UTC day, complete finite references, type-7 interpolation and inclusive percentile flags. Scientific approval of these choices remains pending in `profiles/HUMAN-REVIEW.csv`. A JSON profile is not evidence of scientific approval.

The display converts absolute Kelvin values to Celsius. Temperature differences in K equal differences in degrees Celsius; no offset is applied to differences. A positive anomaly means warmer than the selected reference. These ambient heat exposure covariates do not alone identify clinical risk, personal exposure, a warming trend or a duration-based heatwave. This is not an official TX90p implementation.

## Four checkpoints and exact scripts

| Checkpoint | Inputs and work | Outputs / enforcement |
|---|---|---|
| Build and pin | `tools/build_runtime.py` compiles `profiles/heat_request.yaml` and the additive publication YAML using LinkML. The six included shared modules are imported; `amadeus_base` resolves to `profiles/amadeus_schema.yaml`. Existing SQL/DDL/field mappings are pinned, not inferred from catalog text. | Request/publication JSON Schemas and `runtime-contract.json` with SHA256 identities. The producer catalog and its matching JSON Schema remain unchanged. |
| Request and source | `R/run_request.R` checks request JSON Schema, selections, sites, calendar scope, cache coverage and hashes before ordinary Amadeus processing. `R/common.R` checks native units, packing, dimensions and point/date coverage when decoding. Existing Amadeus input assertions still run. | Named failure and nonzero exit, or a new run containing request, sites, configuration and profile snapshots. No accepted publication on failure. |
| Execute and validate outputs | `R/science.R` calls unmodified `amadeus::process_gridmet()` and `calculate_gridmet()` for target/selected-year data, records observed operations and checks point-decoding parity. It decodes cached historical reference cells with `ncdf4`. `R/metrics.R` submits metric SQL through DBI to temporary DuckDB after ordinary calculations. `R/storage_boundary.R` validates the populated instance and source identities, then executes 30 relational/scientific/provenance SQL rules. | `schema-instance.json`, actual-operation events/assets, reference membership and metric results. Text/type/structure errors are caught by JSON Schema; semantic/binding/lineage/arithmetic errors by boundary checks. |
| Store, reopen and query | The same boundary writes 11 typed Parquet collections, compares every column/row both ways, reloads them, checkpoints/reopens DuckDB and repeats SQL checks. `R/query_store.R` verifies publication identities and opens DuckDB read-only. | Typed Parquet, persistent database, database receipt, owned-file manifest, technical acceptance and guarded queries. Parquet physical types do not enforce scientific meanings or execute the metric arithmetic. |

**Validation still runs.** It is automatic and predominantly at the post-calculation/write/load boundary; this is not a zero-runtime-check approach. Request and source safeguards prevent expensive invalid execution. Checks repeated after readback/reopen protect transformations and persistence. Developer mutation tests are in `tools/qualify.R`, never in normal runs.

## Provenance scope

The external recorder brackets actual processing, calculation, reference decoding and SQL calls; records arguments, input/output identities and timestamps; and links outputs to producers. Existing annual cache files are registered as existing sources. No historical download event is invented. Small reference subsets are copied into the owned publication; large annual sources remain explicit external inputs. Reproducing science therefore requires the indexed annual sources, but saved guarded queries do not reread those sources.

Processing hashes identify an explicitly labeled raster metadata summary, not all raster cell values. Calculate-function bodies and runtime file hashes are recorded, but this is not a signed full installed-package supply-chain attestation. JSON/SQL integrity checks verify recorded relationships; they cannot prove that a dishonest recorder told the truth. Human review and independently checked results remain necessary.

## Dependencies and preparation

Branch qualification installed Amadeus directly from commit `e4d0a52ec0e67182bd3b8d822fa0a519fe8f85da` (version 2.1.2). All declared Imports and minimum versions were checked. The isolated library required an update to the existing Amadeus dependency `mirai` (plus its dependency `nanonext`); no new metrics runtime dependency was added. See `../evidence/dependencies.csv`.

Runtime: R, `amadeus`, `terra`, `ncdf4`, `jsonlite`, `jsonvalidate`, `digest`, `DBI`, `duckdb`, plus Amadeus's ordinary transitive dependencies. No additional runtime package family is introduced beyond the existing schema/database integration. Parquet is written/read through DuckDB; Arrow, nanoparquet, Sedona and Python are not required by this candidate. Versions actually tested are in each run's `environment.json`; minimum cross-platform versions are not established.

A maintainer indexes available grid-format Tmax NetCDF files:

```bash
Rscript tools/index_cache.R /path/to/cache-index.csv /path/to/annual-cache /path/to/reference-cache
```

The request must be covered by that index. Do not substitute point-response files with missing scale/offset metadata. No source files are downloaded by the request command. The demonstrated percentile cache covers only the tested sites and date window, not arbitrary dates or locations. Targets are after 2020. February 29 and percentile windows crossing February 29 or a year boundary are explicitly unsupported.

Developer-only build, with an existing LinkML installation:

```bash
python3 tools/build_runtime.py
```

`--tool-library /path/to/python-library` is optional for an isolated developer installation. `just` and `uv` are not required by this standalone candidate; a repository build may use them to invoke/provision the same developer tools. They do not perform scientific calculations or become end-user runtime dependencies.

## Inspect and test

```bash
Rscript R/query_store.R /path/to/run query-original-comparisons
Rscript R/query_store.R /path/to/run query-results
Rscript R/query_store.R /path/to/run query-lineage
Rscript tools/qualify.R /path/to/all-metrics-run /path/to/new-qa-directory
python3 tools/test_requests.py --config /path/to/config.json --output /path/to/new-request-qa-directory
```

The two test commands are optional developer checks. They do not belong in a user's ordinary run. Qualification mutates only copies, uses independent R type-7 quantiles and tests saved-query tamper guards. See the selected evidence and comparison in the review packet.

## Scaling and remaining decisions

SQL executes scans/joins/aggregations outside R's row-by-row interpreter, but most completeness/value/integrity checks remain at least linear in the records inspected. Full Parquet comparisons and byte hashing require full reads. The recursive cycle check and joins need attention as provenance grows. Reference-member records scale with sites × reference days; do not store row-level provenance in the Parquet footer. Keep compact identities/versions there if a later implementation adds it; this candidate uses linked tables and JSON receipts, not custom footer metadata.

No new timing/memory claim is made. Compare the complete ordinary and integrated workflows on matched source bytes, requests and supported environments before deployment. Current evidence is bounded to cached Tmax and DuckDB; it does not qualify live acquisition, other statistics/datasets, Sedona, all calendar cases, concurrent publication, signed provenance, recovery under interrupted writes or a universal missingness policy.

Before release adoption, review `profiles/HUMAN-REVIEW.csv`, approve scientific/unit/time/missingness rules and the producer/catalog/model relationship, assign governed versions and decide the supported environments. All approvals remain false/pending. AI assisted code development, tests, review and documentation; it is neither a runtime dependency nor an authority for acceptance policies.
