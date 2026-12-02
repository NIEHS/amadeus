# Selected references and code

The read-first documents deliberately replace a large collection of historical reports and decks. This folder contains only review documents, small selected evidence and exact reference snapshots; it is not an executable scientific release.

## Authoritative upstream references

The tested checkout is `ced70ce0559194708ad8d81dcdb61ef0c6f57205` in NIEHS/amadeus_schema:

- [Full producer catalog](https://github.com/NIEHS/amadeus_schema/blob/ced70ce0559194708ad8d81dcdb61ef0c6f57205/build/catalog/global_dataset_catalogs/gridmet.json).
- [Model entry point](https://github.com/NIEHS/amadeus_schema/blob/ced70ce0559194708ad8d81dcdb61ef0c6f57205/src/amadeus_schema/schema/amadeus_schema.yaml).
- [Catalog definitions](https://github.com/NIEHS/amadeus_schema/blob/ced70ce0559194708ad8d81dcdb61ef0c6f57205/src/amadeus_schema/schema/amadeus_catalog.yaml).
- [Producer build description](https://github.com/NIEHS/amadeus_schema/blob/ced70ce0559194708ad8d81dcdb61ef0c6f57205/build/catalog/README.md).

The model entry point imports common, catalog, value, request and provenance modules. The pinned model sources—not a new model generated from the JSON—were used in the consumer build. Current branch tips may differ from these references.

## Code review map

| Reference | Role and boundary | Why included |
|---|---|---|
| [prepare_build.py](reference/code/prepare_build.py) | Historical isolated consumer generation using LinkML and repository generators | Shows how existing YAML was copied and regenerated in the test; proposed direct read is different |
| [prepare_candidate.py](reference/code/prepare_candidate.py) | Historical adapter/view/rule preparation | Makes changes needed for the new model explicit; not a universal production builder |
| [catalog_mapping.R](reference/code/catalog_mapping.R) | Actual catalog-to-instance mapping and canonical conversion | Shows full producer records, selected binding identities, explicit time policy and new transformation provenance |
| [export_gridmet.R](reference/code/export_gridmet.R) | Post-calculation external entry point | Shows recorded-context requirements and integration to companion boundary/storage helpers; no ordinary science calls made by the writer |
| [storage-rules.json](reference/storage-rules.json) | Exact candidate boundary SQL | Separates structural checks from units, request membership and lineage rules |
| [parquet-mapping.json](reference/parquet-mapping.json) | Physical mapping identity | Shows connection to generated schema/DDL and declared storage representation |

These scripts contain historical paths and refer to omitted helpers; inspect them, do not execute them as a standalone distribution. No build/development Python is required by ordinary scientific calls solely because it is included as a reference here.

## Concrete objects to inspect

1. [Producer gridMET](reference/producer-gridmet.json): full metadata snapshot, 48 bindings.
2. [Consumer view](reference/consumer-gridmet-view.json): 16 daily rows and the upstream checksum.
3. [Generated JSON Schema](reference/generated-amadeus.schema.json): matching structural contract.
4. [Accepted run instance](evidence/schema-instance.json): actual metadata/request/result/provenance graph; historical paths retained.
5. [Acceptance](evidence/acceptance.json), [storage receipt](evidence/receipt.json), [completion](evidence/workflow-receipt.json): distinct technical outcomes and limits.
6. [Query rows](evidence/query-records.csv): selected six-row display from the recorded database, not a database copy.

The complete 48-binding inventory and compact rejection reports are included. Repeated historical slide decks, original pilot copies, large raw arrays, database/Parquet binaries, environments, containers and experimental authoring tools are omitted. A future runnable team release should be separately packaged and qualified.

SOURCE-MAP.csv records the origin/hash of every copied snapshot. CHECKSUMS.csv covers the final review files; verify_review.py checks package integrity and selected cross-file consistency without network access or scientific execution.
