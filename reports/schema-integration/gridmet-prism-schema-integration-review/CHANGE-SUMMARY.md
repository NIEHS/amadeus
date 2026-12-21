# Changes from the previous review

The prior review established reusable heat exposure definitions and gridMET/PRISM Tmax examples. This update adds ordinary daily observations as the primary dataset workflow and treats heat exposure metrics as an optional, linked extension.

- Both catalog JSON files now come from the same pinned producer commit and matching model/schema bundle. PRISM no longer relies on its earlier local Tmax catalog proposal. Original producer IDs and metadata are retained; consumer profiles explicitly select supported daily bindings.
- The shared ordinary model and generated request/publication schemas now cover daily point observations in their native units: 16 gridMET variables and seven PRISM variables. These observations can be stored and queried without requesting heat metrics.
- PRISM reuses the same runner, instance structure, request/result/lineage validation, SQL rule engine, Parquet writing and readback, database publication, query guards and heat algorithms as gridMET. PRISM-specific source filename/XML checks, native Band1 interpretation, units and time intervals remain visible.
- Optional heat derivations consume accepted target observations and verified accepted reference observations. They do not repeat target/reference extraction in the final derivation. Historical references retain their original execution history and package identity.
- The demonstration includes a user-selectable historical mean, a selected prior-year difference and P90/P95 exceedance. Scientific definitions remain explicit and versioned; schema definitions describe and constrain the calculation while DuckDB executes SQL arithmetic.
- Stronger source-binding tests reject a wrong PRISM element, XML pairing/meaning/units and acquisition receipt mismatches. Catalog, ordinary-boundary and heat tests remain distinct in the evidence.
- Qualification identifies the Amadeus commit and package version. Complete saved publications, readable snapshots, a saved replay command, a four-checkpoint protocol and independent testing instructions support reproducibility. The replay verifies stored evidence; it does not perform a new provider download.
- Implementation directories are named `catalog-source/` for catalog authoring sources and build provenance, and `dataset-workflow/` for the shared daily observation workflow. Current script paths and runtime manifests follow these names. Existing data interfaces and historical publication records retain their identities; see `DIRECTORY-LAYOUT.md`.

See `evidence/branch-qualification/` for repeated tests and reused accepted source observations. See `VALIDATION-STATUS.md` for qualification scope and approval criteria.

User testing uses `tools/user_test.R` to prepare inputs, check dependencies, execute existing saved/native workflows, demonstrate rejection on copies and capture diagnostics. The helper is test-only; scientific rules and runtime contract inputs are unchanged.

Workflow documentation distinguishes the implemented external runner from the proposed installed Amadeus route. Both diagrams identify build-time contract inputs, native execution/provenance, post-calculation acceptance, optional heat and guarded querying. The package route remains a design requiring shared-function refactoring and qualification.
