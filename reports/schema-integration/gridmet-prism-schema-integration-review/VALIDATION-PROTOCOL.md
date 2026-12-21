# Storage-boundary validation protocol

## Objective and deliverable

Connect a reviewed catalog and model to actual Amadeus observations, enforce the data contract before technical publication, and retain evidence that accepted Parquet and database records describe those observations. The deliverable is a **schema instance bound to a named, pinned contract, with validation, provenance and storage/query evidence**. A successful JSON parse alone is insufficient.

There are four checkpoints. Actual data are checked when available. Stable definitions are validated and generated at build time; runtime code consumes their pinned artifacts. Native Amadeus input assertions continue to apply. Post-calculation validation does not retroactively protect a failed native download or processing operation.

## Artifact definitions

| Artifact | Meaning | Example |
| --- | --- | --- |
| Schema/model | Defines allowed structures, fields, types and relationships | Shared LinkML YAML and `integration/dataset-workflow/model/amadeus_ordinary.yaml` |
| Dataset catalog | Supplies dataset facts, including native names, canonical bindings and units | `integration/catalog/gridmet.json` and `prism.json` |
| Pinned contract | Identifies the generated schemas, profiles, rules and code for an execution | `integration/dataset-workflow/runtime-contract.json` and its referenced files |
| Schema instance | Contains actual requests, locations, observations, events and asset identities for a run | An accepted publication's `schema-instance.json` |
| Acceptance receipt | Records technical acceptance and the hashes of the instance and publication manifest | `acceptance.json` |
| Storage/query evidence | Establishes typed readback, persisted database checks and guarded access | Parquet tables, `database-receipt.json`, validation results and query CSVs |

These artifacts work together. The catalog is metadata, the schema defines requirements, and an instance records observed facts. An acceptance receipt states that the implemented checks passed for a specific publication. Human scientific approval is recorded separately.

## User actions and automatic work

| Stage | User or maintainer supplies/decides | Implementation performs |
| --- | --- | --- |
| Build/pin | Maintainer reviews source identities, catalog/model changes and execution policies | Build tools validate metadata, generate execution views/schemas and fingerprint the contract |
| Request | User selects dataset, supported variables, sites and dates; provides or obtains verified source files/index | Runner validates the request, resolves profiles and verifies source identity/meaning |
| Native execution | User runs the coordinator with a configuration and new output directory | Existing Amadeus functions process/calculate; the runner records observed successful calls and constructs the instance |
| Optional heat | User selects metric inputs and provides compatible target/reference inputs | Shared derivation code resolves reference periods, normalizes temperature explicitly, executes SQL and binds lineage |
| Acceptance | Maintainer-approved policy defines what qualifies; user does not run a separate validator call | Boundary checks the instance, semantic relationships, Parquet readback and persisted database before recording technical acceptance |
| Query/review | User opens receipts/results and records the test outcome | Query scripts verify publication integrity before returning values and lineage |

The supported command is documented in `USER-TESTING.md`. Users do not author YAML or generate schemas for an ordinary execution. A fresh run requires accessible source inputs; source acquisition and historical-reference provisioning are explicit preparation steps.

## 1. Build/pin

**Objective:** establish exactly which metadata and rules this run is allowed to use.

- **Inputs:** producer `catalog/gridmet.json` and `catalog/prism.json`; matching producer catalog JSON Schema and six original LinkML YAML modules; consumer `profiles/` modules; ordinary model `dataset-workflow/model/amadeus_ordinary.yaml`; explicit `dataset-workflow/catalog-build-inputs/execution-policy.json` and source identities in `sources.json`.
- **Scripts:** `dataset-workflow/tools/import_catalogs.py` reads both JSON catalogs and generates execution profiles, binding inventory, field mapping and intake receipt. `dataset-workflow/tools/build.py` uses LinkML to generate ordinary request/publication JSON Schemas and pins artifacts. `tools/build_runtime.py` maintains the heat contract manifest; heat JSON/SQL rules and shared YAML are retained explicitly.
- **What is checked, against what:** producer JSON against its matching schema; exact catalog/schema hashes against pinned source identities; supported bindings against explicit execution policy; required field/unit/native-name/temporal mappings; generated profile agreement with the intake; generated schema/model consistency and fingerprinted file identity. Targeted tests exercise catalog drift and unsupported or inconsistent mapping.
- **Outputs:** `dataset-workflow/profiles.json`, `dataset-workflow/catalog-build/{binding-inventory.csv,field-mapping.csv,catalog-intake.json}`, generated `dataset-workflow/contracts/`, `contracts/` and two runtime pin registries. The ordinary registry fingerprints 70 files, including the heat registry.
- **Evidence:** `evidence/shared/catalog-import-tests.csv`, copied producer `catalog_build_manifest.json`, selected source manifest and packet pin verification. A relocated consumer import and LinkML build reproduced the profiles, mappings and ordinary JSON Schemas byte-for-byte; see `evidence/branch-qualification/build-reproducibility.json`. Original producer generation was **not rerun**. Producer validation reports are inherited provenance, not a newly repeated producer build.

the producer supplies dataset facts; the shared model defines their shape; the consumer explicitly selects executable meanings and locks the combination. YAML definitions were not generated from catalog JSON. Metadata instances and schema definitions are different inputs. A rebuild uses a fresh intake receipt in a maintainer workspace; the retained receipt's original paths are historical provenance.

## 2. Request/source/native execution

**Objective:** establish what was requested and what actually produced each observation.

- **Inputs:** dataset request and relative `sites_csv`; source index with dataset, variable, date, path and SHA256; PRISM paired XML and optional acquisition receipts; pinned profiles. Examples are in `dataset-workflow/examples/`.
- **Scripts:** `dataset-workflow/R/run_workflow.R` coordinates. `dataset-workflow/R/run.R` checks and binds inputs, invokes native `amadeus::process_gridmet` / `calculate_gridmet` or `process_prism` / `calculate_prism`, records successful calls and constructs the instance. Dataset-specific heat acquisition/interpretation stays in `R/adapters/`.
- **Checks:** request against generated request schema and executable profile; unique requested variable/date/source; site IDs and coordinate bounds; source hashes and native variable/units/dimensions/time; PRISM filename/XML element, pairing, units, date and interval; receipt-to-source binding where supplied. Native values must be finite with the requested site/date membership. An independent ncdf4 point read checks native-value parity for the exercised ordinary outputs.
- **Outputs:** native calculated values, scoped process/calculate events, exact function-body hashes and package versions, source asset identities, raster metadata summaries and an ordinary schema instance. An imported cached asset is not reported as a newly observed download. A raster metadata hash is not represented as a full-raster-content hash.
- **Evidence:** ordinary snapshots and archived complete publications per dataset; `evidence/shared/source-binding/`; exact-branch package identity and execution logs in `evidence/branch-qualification/`.

a good catalog cannot prove that a particular file is the requested file. This checkpoint links the user's selection, the actual source bytes and the actual native calls. It includes runtime checks; removing separate user-facing validation commands does not mean removing validation.

## 3. Post-calculation acceptance

**Objective:** keep invalid or misbound results out of the accepted publication.

- **Inputs:** actual observations, locations, events, assets, request and pinned contract; optionally accepted ordinary target and accepted metric references plus a heat request.
- **Scripts:** `dataset-workflow/R/storage.R` validates and stages ordinary tables. `R/import_observations.R`, `R/reference_policy.R`, `R/metrics.R` and `R/storage_boundary.R` bind accepted targets/references, run optional heat SQL and publish the derived instance. `dataset-workflow/R/link_metrics.R` checks the connection between ordinary and heat publications.
- **Checks:** instance/request JSON Schemas; required numeric values and explicit finite-value policy; catalog/native-unit/canonical bindings; site/date/request membership; record uniqueness/completeness; valid event/asset/run links; reference period/count/membership and percentile definitions; SQL result arithmetic; typed Parquet readback and table agreement; database integrity. Ordinary SQL has 20 named rules; heat SQL has 37. See `dataset-workflow/contracts/rules.json`, `contracts/rules.json` and `evidence/shared/rule-register.csv` for exact queries and authority.
- **Outputs:** typed Parquet, DuckDB tables, validation results, database receipt, owned-file manifest and technical acceptance receipt. The ordinary and optional heat publications are independently accepted. A later heat failure can leave an accepted ordinary child; the coordinator is not a cross-publication atomic transaction.
- **Evidence:** per-dataset snapshots, complete saved archives, ordinary-boundary tests, heat qualification positive/negative rules, native-context tests, quantile oracle and tie tests. Exact-branch acceptance is separately identified.

Parquet stores typed columns and metadata; it does not execute semantic checks just because a rule is written in its footer. The R boundary and DuckDB execute the checks. Stable definitions were prepared at build time, but actual values and their relationships must be checked after calculation. SQL is at this storage boundary; this update does not add duplicate SQL validation inside Amadeus.

## 4. Publication verification/query

**Objective:** show that a query reads the accepted publication and that values retain their lineage.

- **Inputs:** a complete owned publication, acceptance receipt, manifest, database receipt and stored contracts.
- **Scripts:** `dataset-workflow/R/query.R` and `R/query_store.R` verify identities before read-only database queries. `tools/replay_saved.R` unpacks the two selected saved publications into a new output folder, invokes those guards, reruns stored positive SQL and writes a review receipt.
- **Checks:** manifest and instance hash; every required owned artifact's hash/size; accepted database identity and no uncheckpointed WAL; acceptance flags; linked workflow child acceptance; selected stored SQL and query row counts. Tamper tests reject changed Parquet/instance and missing artifacts.
- **Outputs:** ordinary values, comparison results, percentile results and lineage query CSVs; replay summary, rule outcomes and review environment.
- **Evidence:** `evidence/saved-publications.json`, per-dataset qualification guards and a clean-location replay report. Historical external source paths remain text in provenance. Saved queries do not need the original raw files; a fresh native execution does.

## What is reused, approved and expensive

PRISM reuses the ordinary model, validator/storage code, query guards, heat definitions, reference rules and SQL. The dataset adapter and profiles identify native variables, source units and time semantics. A shared framework is not permission to reuse a scientific assumption without review.

Schema checks and finite-value scans are generally linear in rows. File hashing is linear in bytes. Request/profile lookups and footer inspection can be small relative to data size, but metadata alone cannot prove row-level semantics. Grouping, duplicate detection, joins and percentile sorting have workload-dependent costs; there is no universal sublinear full-validation guarantee. At scale, watch repeated source hashing, historical acquisitions, R instance/JSON materialization, sorting/joins, Parquet readback and database creation. The newest implementation does not have a controlled end-to-end performance comparison yet.

Rules trace to the producer model/catalog, explicit consumer policy, implementation, test evidence and human review state. AI assisted authoring/review; acceptance is deterministic code. Unit authority, temporal meaning, request-to-result binding, provenance truth and scientific acceptance policies need human sign-off. Technical pass is not scientific or production approval.
