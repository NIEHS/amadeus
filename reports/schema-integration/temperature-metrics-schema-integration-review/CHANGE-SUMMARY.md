# Changes relative to the last verified pushed metrics baseline

The comparison reference is NIEHS/amadeus branch `gridmet-catalog-schema-integration-review` at verified commit `b9965d89f87e63b0faacfd68239678792a8f1283`. This is a historical reference, not an assertion that the remote branch has not advanced.

| Change | Current implementation | Evidence/value |
|---|---|---|
| Model consolidation | Heat definitions reside in the five shared Amadeus YAML modules, imported by `amadeus_schema.yaml`. No separate heat-model YAML files are required by this implementation. | One model foundation for suitable temperature datasets; existing pushed files are retained as historical baseline rather than silently replaced by this review addition. |
| Configurable average | Paired `historical_baseline_start_year` and `historical_baseline_end_year`; inclusive continuous years before target year. Default 1991–2020 when both omitted. | Current gridMET and PRISM runs verify 30-versus-20 reference membership and changed mean/difference results. |
| Independent metric settings | Selected-year comparison uses `reference_year`; percentile uses its separately pinned 1991–2020 ±15-day profile. | Average-period changes preserve selected-year outputs and percentile thresholds/flags. |
| Real second-dataset reuse | Shared metric SQL/model/storage core; separate gridMET and PRISM adapters and catalogs/profiles. | Full PRISM reference coverage and fresh gridMET custom-period evidence on one identical runtime bundle. |
| Unit/time representation | Preserve native units/values and distinguish source date labels from physical UTC intervals. PRISM normalization explicitly records Cel + 273.15 → K. | Native/control checks, interval/unit/context rules and rejection cases; gridMET retains native K and fixed-MST daily support. |
| Provenance | Actual native-operation recording, full-date PRISM identities and membership-based metric input/upstream links. | Avoids same-year event/file overwrites and adapter-name assumptions in percentile lineage. |
| Storage acceptance | 37 semantic SQL rules, JSON Schema, typed Parquet readback, database reopen/receipts and saved-publication guards. | 37 targeted SQL rejection cases plus eight context edge cases per current dataset/period qualification. |
| Review evidence | Symmetric dataset/period folders, shared rule traceability, script/file inventories and integrity verifier. | Reproducible review without raw-grid or database-binary distribution. |

The raw producer `gridmet.json` was not automatically extended with populated heat definitions by moving classes into YAML. Concrete metric settings remain in pinned profiles and per-run instances. `catalog/prism.json` remains a local review proposal. Producer/shared-model compatibility and scientific/version governance remain open.

No Amadeus scientific package implementation or ordinary arguments were changed. Python/LinkML authoring and developer QA are separate from native R/SQL user execution. Resource measurements are observations, not proof of optimization gains. Human approval of scientific authority, interpretation and acceptance policy is still required.
