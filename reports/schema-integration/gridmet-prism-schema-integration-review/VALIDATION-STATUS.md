# Validation status and adoption criteria

## Qualified implementation

The daily observation and optional heat exposure workflows were exercised using Amadeus 2.1.2 at commit `4c13ed34f6fd6dd72ecaac2c1efa2a4bc05581a0`. Historical reference observations retain their original execution identities, including Amadeus 2.0.4 where applicable. Source identities and outcomes are recorded in `BUILD-RECORD.json` and `evidence/branch-qualification/`.

The evidence includes native target processing/calculation, schema and semantic validation, rejection tests, Parquet/database acceptance, guarded queries and a saved-publication replay in a separate directory on the same host.

The current `catalog-source/` and `dataset-workflow/` directory layout was additionally qualified on 16 December 2026. Fresh daily execution and optional heat derivation passed for both datasets, with zero numerical difference from the retained results. The layout qualification also repeated catalog, boundary, source-binding and heat rejection tests and saved replay. See `evidence/layout-qualification/qualification.json`.

## Supported scope and evidence requirements

1. **Coverage:** native daily point extraction was exercised for 16 gridMET and seven PRISM variables at two sites on one target day, with optional heat metrics. The catalogs contain 87 inspected bindings; 64 remain metadata-only. Coverage of additional products, locations, dates and spatial methods requires further qualification.
2. **Identity:** each qualified implementation is identified by its producer catalog/model hashes, Amadeus commit, installed package version/function hashes and generated consumer contract. Changes to relevant package code, profiles or rules require affected checks to be repeated. Version labels alone do not establish equivalence.
3. **Repeatability:** package verification and saved replay check transferred artifacts. Fresh native execution additionally requires accessible source files and a verified source index. Historical paths in receipts document execution provenance; runnable configurations use local accessible paths.
4. **Publication evidence:** complete publication archives retain owned query assets. Selected snapshots support inspection. Ordinary target calls in this qualification used Amadeus 2.1.2; imported reference observations preserve their original versions and history. Successful acceptance receipts and deliberate rejection-test outcomes are separate evidence types.
5. **Scientific review:** native unit authority, PRISM Tmean meaning, VPD aggregation descriptions, daily intervals, reference policies and strict missingness are recorded in `GAPS-AND-DECISIONS.csv`. Scientific, producer and production approvals remain pending. Technical test success does not grant these approvals.

## Independent testing and extension

The user testing interface is covered by 11 automated maintainer cases: workspace preparation, saved replay with a spaced output path, native PRISM precipitation, native gridMET Tmax with heat derivation, missing-input/dependency failures, existing-result preservation and diagnostic archive checks. The dependency-failure case uses a temporary process-local simulation. Details are in `evidence/user-testing-qualification/`. These are maintainer tests on the recorded platform; independent user and cross-platform qualification remain pending.

Independent testing proceeds from saved replay to a small native request using provisioned sources, followed by the full supported daily-variable examples and optional metrics. Each stage produces a separate report. Additional location/date/missingness coverage precedes broader API integration.

A potential public `amadeus::` interface would reuse the existing boundary and capture observed events during execution. Additional internal SQL validation requires a distinct validation need or a workflow that does not use the boundary checks.

## Limitations

The evidence does not establish cross-platform support, coverage of all catalog products, arbitrary missing-data policies, exhaustive scientific correctness, a new public Amadeus API, Sedona parity, universal dataset onboarding, automatic source refresh or a controlled current runtime/memory comparison. Sequential ordinary and heat acceptance is not an atomic transaction across both publications. Deterministic validation cannot establish truth for provenance events that were not observed.
