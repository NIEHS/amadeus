# Producer-catalog general integration and optional heat exposure — review results

Prepared 15 December 2026. Review candidate only; scientific/production approval and independent user testing remain pending.

## Objective and implemented connection

Start with general gridMET integration, then show that PRISM reuses the shared schema and acceptance/storage framework. Heat exposure is an additional, directly connected derivation—not the sole integration use case.

Both producer catalogs were retrieved from NIEHS/amadeus_schema, branch `validated_global_dataset_catalogs`, commit `4885102cb86a56990a6b1f42446513dfc0d6f202`. The matching companion JSON Schema and all six source model modules were retained; source module hashes match the producer build manifest. Producer family metadata YAML is retained separately from shared model YAML. The original producer generation workflow was not rerun.

The active PRISM catalog is now the producer's **39-binding** catalog, replacing the local one-variable proposal as input. The old proposal remains read-only in `comparisons/`. The gridMET producer JSON is byte-identical to the earlier 48-binding snapshot. Neither producer JSON was rewritten to include consumer heat policies.

## What the current build does

The importer validates both catalog identities/contracts and implemented reference checks, derives selected identifiers/native names/units from source facts, and records 92 field mappings for 23 selected daily profiles. Explicit policy supplies source-unit spellings, supported selectors and temporal/acceptance interpretation. LinkML generates the ordinary and heat request/publication contracts; runtime/build inputs are fingerprinted. Stable paths alone are insufficient identity.

The producer model defines/validates catalog objects. The consumer shared model extends it with integration/heat classes and an ordinary publication envelope. These are different validation targets, not competing factual catalogs. See `comparisons/model-extension-summary.csv` and `ordinary/catalog-build/field-mapping.csv`.

A component-by-component reuse map is in [How PRISM reuses the gridMET integration](../docs/PRISM-REUSE-FROM-GRIDMET.md).

## Tested final workflow evidence

| Dataset | Producer bindings validated | Native daily variables | Ordinary records | Metric observations | Comparison / percentile results |
|---|---:|---:|---:|---:|---:|
| gridMET | 48 | 16 | 32 | 1,864 | 4 / 4 |
| PRISM | 39 | 7 | 14 | 1,864 | 4 / 4 |

Scope: Raleigh and Denver, target 2025-02-05. The selected historical average is 2001–2020; percentile reference remains the independent 1991–2020 ±15-day distribution. Each site's percentile reference contains 930 dates. The earlier review's 1991–2020-average cases remain historical evidence; this final producer replay used the selected 20-year average.

The final runs are `reports/final-gridmet-workflow/` and `reports/final-prism-workflow/`. They execute native ordinary calls, accept ordinary observations, consume their matching targets directly, derive the three heat metrics, enforce metric acceptance, and guard/query both publications. The heat stage repeats no native target or reference extraction. The three calculation SQL files and shared metric code remain byte-identical to the prior reviewed implementation.

Before that replay, PRISM's reference evidence was regenerated **under producer identifiers** with 931 native reference-date calculations (930 percentile-window dates plus the selected prior date). The target was imported from accepted ordinary output. These native calls processed verified cached grids; the acquisition was not falsely presented as new. The final replay reused this newly accepted producer-identifier reference publication.

Six additional PRISM variables were acquired live using native Amadeus for the historical target date, with raw metadata and actual acquisition receipts. Tmax and historical grids were verified existing cache inputs. The acquisition tool retains provider archive/release metadata. An initial auxiliary-XML selection error was corrected; only the properly selected receipted acquisition set was used for qualification.

All new native processing uses installed Amadeus 2.0.4. Historical acquisition receipts retain their original 2.1.2 identity. An explicit new cache policy validates source bytes/date/metadata and current independent extraction parity rather than requiring acquisition and processing version labels to match. Native Amadeus scientific functions and arguments were not modified. This is bounded tested compatibility, not a guarantee for arbitrary versions.

## Validation and rejection evidence

- **Build:** 12 targeted catalog identity/structure/reference/mapping outcomes pass; both source kinds are pinned producer snapshots.
- **Ordinary boundary:** 28 expected outcomes pass, including valid synthetic acceptance, structural/type failures, semantic failures, guarded query and changed-Parquet rejection. Fixtures are explicitly synthetic and are not native evidence.
- **PRISM source binding:** six real-source mismatch cases pass: Tmin as Tmax, mismatched XML pair, incorrect XML element/unit, wrong acquisition element and changed acquisition receipt. No invalid case obtains acceptance. This is necessary because all seven NetCDF variables use generic Band1.
- **Each final heat publication:** 37 positive rules, 37 targeted SQL mutations, eight native-context cases, four independent R quantile comparisons, three tie cases, JSON structural checks and changed/missing-publication guards pass.
- **Regression:** all eight metric output rows per dataset match the earlier selected-baseline review's scientific values within 1e-7, despite PRISM's producer identifier changes. Original accepted local-proposal publications were not edited or relabeled.

Counts are tests/checks, not distinct scientific capabilities. Some rules have empty branches for a dataset, and tests are bounded rather than exhaustive. Parquet provenance is represented by linked JSON/relational/Parquet records and manifests; this is not a custom-footer semantic validator.

Scientific plausibility, exposure interpretation and all-source/provider truth are not established by a technical PASS.

## Provenance and what was not changed

Targets bind to the exact ordinary parent acceptance hash. Original native events, asset identities, source clocks and package versions are retained; imports and any new normalization/calculation are recorded as new operations. Original execution is not reconstructed by AI or invented after calculation. Source-authenticity and unsigned local hash limitations remain explicit.

Historical implementation results are retained separately. The ordinary runner/runtime manifest immediately before the stricter source check were archived in `archive/before-element-check/`; their accepted native reference evidence remains intact. Final publications carry the current runner/build identity. No new R dependency was installed. Python/LinkML are maintainer build/QA tools; no AI/Python service is called in the R runtime. No commit or push was made.

## Open questions and next actions

1. **Scientific authority:** approve native unit interpretation, fixed-MST versus PRISM daily support, source-element meaning, missingness and the proposed heat reference/threshold policies.
2. **Producer metadata:** encode the precise fixed-MST interval structurally where possible; review PRISM VPD minimum/maximum bindings whose `aggregation_method` says mean; distinguish extrema-midpoint tmean from a true within-day mean; retain variable-specific availability and per-file release/version evidence. The consumer preserves current facts rather than silently correcting them.
3. **Model/contract governance:** review the shared consumer extensions and producer model differences, version mappings and generated artifacts. Stable definitions belong at build time; actual sources/requests/results require checks when available.
4. **Coverage:** 23 daily bindings are qualified in the demonstrated point cases. The other 64 catalog bindings (32 gridMET, 32 PRISM) remain metadata-only. Monthly/annual/normals, drought/category semantics, other geometry/cadence/calendar/geographies and legitimate missingness need separate qualification. Full grid-definition/CRS conformance is not proved by point parity and recorded CRS alone.
5. **Independent user testing:** use the one-page demo index and record exact checkout/environment, authorized input access, commands, receipts, query output and interventions. Reduced snapshots are not complete queryable publications; raw sources/reference publications require deliberate provision or reconstruction.
6. **Operational/scaling work:** benchmark representative sizes; account for hashing, metadata copying, SQL memberships and Parquet readback. Use stable qualified reference publications rather than long chains. Additional engines, cross-publication transactions, complete failure history, concurrency/recovery, authentication/signatures and long-term retention remain unqualified.

Technical acceptance does not imply producer endorsement, scientific sign-off or production readiness. Human decisions remain pending; AI assistance is limited to development, tests/review and documentation.
