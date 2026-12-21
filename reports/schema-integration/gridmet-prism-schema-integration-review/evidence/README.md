# How to read this evidence

- `shared/` contains selected original producer-integration reports and rule/coverage registers. The original implementation report's run paths refer to its authoring workspace, not extra files required by this packet.
- `gridmet/snapshot/` and `prism/snapshot/` are selected readable outputs from the new exact-branch runs. Use them to inspect actual JSON instances, calculated values, schemas/validation receipts and acceptance. They are incomplete publication copies by design.
- `gridmet/complete-publication.zip` and `prism/complete-publication.zip` retain complete owned publications from those runs. ZIP identity and expected query counts are in `saved-publications.json`. They contain accepted Parquet/DuckDB artifacts and retained source-context evidence, not the external native grid cache. The replay checks them before querying.
- `gridmet/qualification/` and `prism/qualification/` retain the earlier producer-integration heat qualification. `branch-qualification/` holds the additional fresh target-branch tests, including rerun heat qualification for both datasets, ordinary/source/catalog tests, build reproducibility, value regression and the relocated saved replay.

New ordinary process/calculate events were observed using the target branch's Amadeus 2.1.2. Imported historical reference events retain their original package/function/source identities. Acquisition, native execution, accepted-observation reuse and saved query are distinct evidence types. The archive includes original absolute paths as historical provenance; saved query guards use the owned publication files.

All reported approvals remain pending. The archive hashes and rule tests provide technical identity/integrity evidence; they are not cryptographic signatures of human approval or proof of unobserved scientific truth.

`layout-qualification/` records testing of the `catalog-source/` and `dataset-workflow/` implementation directories. Historical snapshots and complete saved archives retain their original source paths and contract identities. Their saved replay is checked using the current query scripts; newly executed requests have their own current contract identities.

`user-testing-qualification/` records automated maintainer checks of the user-facing testing helper. It includes saved/native result summaries, expected rejection outcomes and failure-report checks. Native sources were verified caches, and the heat case reused accepted historical observations. It does not establish an independent human test or new provider downloads.
