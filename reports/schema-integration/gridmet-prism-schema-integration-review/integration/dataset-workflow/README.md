# Shared ordinary daily dataset workflow

This is the ordinary (non-metric) integration for both gridMET and PRISM. The coordinator can add an optional heat derivation after the ordinary publication is accepted.

See [the four-checkpoint protocol](../../VALIDATION-PROTOCOL.md), [user testing instructions](../../USER-TESTING.md), and the [package demo index](../../DEMO-INDEX.csv). These documents describe the selected current evidence and provisioned-source requirements.

`R/run.R` consumes a request, a verified source index and a new output folder. `R/run_workflow.R` coordinates ordinary output and optional heat. `R/storage.R` validates the generated instance, applies 20 ordinary SQL rules, checks typed Parquet readback and publishes database/acceptance evidence. `R/query.R` verifies the accepted publication before queries.

The model and contracts are in `model/` and `contracts/`. Producer metadata becomes a supported execution view through `catalog-build-inputs/`, `tools/import_catalogs.py`, `profiles.json` and `catalog-build/`; `tools/build.py` generates the ordinary JSON Schemas using LinkML. These are maintainer build steps, not extra end-user validation calls.

Current native evidence is daily point extraction for 16 gridMET and seven PRISM variables. Other catalog products remain metadata-only.
