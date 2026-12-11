# Workflow and four validation checkpoints

## Objective and scope

Connect metadata, requests, observed execution, heat-exposure metric definitions, validation and accepted storage using one shared contract. The demonstrated scope is daily Tmax at two point locations, target 2025-02-05, with selected-year, configurable historical-average and P90/P95 metrics. Neither the model nor passing tests independently establishes scientific truth.

| Checkpoint | Inputs and implementation | Checks and outputs |
|---|---|---|
| 1. Build/pin the contract | `profiles/amadeus_schema.yaml` imports five modules; catalogs/profiles; `tools/build_runtime.py` | Resolve LinkML and generate gridMET request, PRISM request and publication JSON Schemas; fingerprint 37 runtime/build inputs. Catalogs have their matching producer contract; this is distinct from proving complete shared-model conformity. Build-time definitions cannot validate future source pixels or execution history. |
| 2. Request, source and execution | `R/run_request.R`, `R/reference_policy.R`, registry and dataset adapter | Validate request shape, paired/ordered baseline years, calendar scope, source coverage, identity and metadata meaning. Run native operations and record actual inputs, outputs, package/function identities and times. Source preflight errors reject before ordinary processing. Existing native Amadeus operational assertions remain. |
| 3. Post-calculation derivation and storage | `R/normalization.R`, `R/metrics.R`, three calculation SQL files, `R/storage_boundary.R`, `contracts/rules.json` | Record required unit conversion; construct definitions, exact memberships and schema instances; calculate metrics in DuckDB. Validate publication JSON and identities; stage typed tables/Parquet and compare readback; enforce 37 semantic rules, persistent reopen and receipt creation. Only passing data obtains technical acceptance. |
| 4. Saved publication/query | `R/query_store.R`, publication manifest and receipts | Verify required files and hashes, database identity and completion, then query results and lineage. Changed/missing artifacts reject. Selected review snapshots are not full publications and must not be passed to this guard. |

Parquet and database staging can exist before all semantic checks finish. Parquet physical typing does not establish valid units, scientific reference membership or provenance truth. SQL runs in DuckDB at the storage boundary. Acceptance follows the checks, rather than treating a successful write as sufficient validation.

## Shared model placement

| Model file | Responsibility |
|---|---|
| `amadeus_common.yaml` | Reusable types/enums for metrics, units, references, aggregation, quantile/calendar/review policies. |
| `amadeus_catalog.yaml` | Historical-temperature and percentile-definition classes. |
| `amadeus_request.yaml` | Generic temperature requests, selected periods, gridMET/PRISM specializations. |
| `amadeus_value.yaml` | Observations, results, reference membership and publication structures. |
| `amadeus_provenance.yaml` | Execution-event and evidence-asset structures. |
| `amadeus_schema.yaml` | Complete entry point; compile this rather than an isolated sibling module. |

YAML defines structure and constraints. Dataset catalogs/profile JSON supply facts and reviewed settings. Per-run definitions/requests bind those settings to actual observations. DuckDB SQL performs the arithmetic; neither YAML nor Parquet performs it automatically.

## Dataset differences retained by adapters

| Property | gridMET | PRISM |
|---|---|---|
| Native variable | `tmmx` / `air_temperature` | `tmax` / `Band1` |
| Native unit | K | Cel, verified against accompanying source XML |
| Metric input | K without an invented conversion event | K following explicit, recorded +273.15 conversion |
| Label D support | D 07 UTC → D+1 07 UTC, fixed MST convention | D−1 12 UTC → D 12 UTC, day-ending label |
| Target/prior-year work | Actual native Amadeus process/calculate calls | Actual native Amadeus process/calculate calls |
| Historical reference work | Verified cached-reference NetCDF decoder, explicitly recorded as such | Native daily processing/calculation for each required reference date |
| Acquisition statement | Registers existing cache; original acquisition history is not invented | Replays actual saved acquisition receipts; does not claim a fresh download on cache replay |

Both use the same metric SQL, publication model, policy-driven storage rules and query guard. Daily source differences are preserved; cross-dataset numeric equality is not a requirement or a demonstrated scientific result.

## User input, recording and authority

Users choose locations, target date, metrics, selected reference year and/or average start/end YEAR fields. These ranges are inclusive and continuous; they are not arbitrary date windows or automatic rolling baselines. Percentile reference settings remain independent.

Actual native/control values, conversion evidence, source hashes and physical intervals connect output to inputs. The scoped relational context retains native values/units, date labels and UTC intervals separately from normalized metric values. Operational mapping is explicit; not all DDL or semantic SQL is automatically generated from LinkML.

AI assistance is in development, test execution/review and documentation; deterministic R/SQL/schema tools decide technical acceptance. AI is not a runtime dependency or scientific approver. Human review remains required for unit/time authority, request/result meaning, provenance scope, missingness, thresholds and release policy. See the shared rule-traceability CSV for authority, implementation and test links.
