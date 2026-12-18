# Current deck scope and PRISM reuse

Updated 15 December 2026. Present gridMET general integration first, then PRISM using the same shared model, catalog importer, ordinary 20-rule boundary, heat SQL/37-rule boundary, Parquet acceptance and guarded queries. Dataset metadata, native handling, units, CRS and daily temporal meaning remain explicit.

Both producer catalogs are pinned at commit `4885102cb86a56990a6b1f42446513dfc0d6f202`. Catalog validation covers 48 gridMET and 39 PRISM bindings. Native qualification covers 16 daily gridMET variables / 32 ordinary records and seven daily PRISM variables / 14 ordinary records at two sites on one target date. Heat exposure is an optional direct extension; each dataset has 1,864 linked observations and eight metric results.

The remaining 64 bindings are metadata-only. Other geometries/calendar/geographies/engines, scaling/recovery and independent user testing need qualification. Scientific and production approval remain pending. Do not describe every gridMET/PRISM product as fully onboarded.

The slides print code, outputs and source references and contain plain-language notes. They execute no scientific code, downloads or AI service. The comprehensive implementation reuse map is at `prototypes/general-dataset-producer-integration/docs/PRISM-REUSE-FROM-GRIDMET.md`.
