# Implementation directory layout

```text
integration/
├── catalog/           # Pinned dataset JSON catalogs and matching catalog schema
├── catalog-source/    # Original authoring YAML, shared source model and build records
├── dataset-workflow/  # Shared daily observation workflow for both datasets
├── profiles/          # Consumer LinkML model and heat profiles
├── contracts/         # Heat request/publication schemas, SQL and storage definitions
├── R/                 # Heat derivation, source adapters and storage boundary
├── examples/          # Heat request examples
└── tools/             # Maintainer heat build, acquisition and qualification utilities
```

`catalog-source/` retains the catalog author's dataset metadata YAML, matching original shared model and build/validation reports. `source-manifest.json` maps their local locations to unchanged repository paths, commits and checksums. The executable consumer's pinned JSON catalogs remain in `catalog/`.

`dataset-workflow/` contains the shared daily request model, generated contracts, executable profiles, catalog import/build utilities, native Amadeus execution, validation, storage and guarded queries. Both gridMET and PRISM use this path. Optional heat derivation follows accepted daily observations.

## Path migration and compatibility

| Previous implementation directory | Current directory |
| --- | --- |
| `integration/producer/` | `integration/catalog-source/` |
| `integration/ordinary/` | `integration/dataset-workflow/` |

Implementation paths and current documentation follow the new names. Runtime manifests are rebuilt because paths and script fingerprints are part of contract identity. Catalog contents, schema definitions, SQL rules, native scientific arguments and calculations retain their existing meaning.

Existing configuration keys such as `ordinary_request`, schema/class identifiers, record IDs and publication output names remain compatible. In particular, a workflow may still publish an `ordinary/` output child. These names identify the data interface or published output, rather than an implementation source directory.

Historical snapshots, complete saved publications and execution receipts retain their original paths and contract hashes. Qualification of the current layout is recorded separately under `evidence/layout-qualification/` and in `BUILD-RECORD.json`.
