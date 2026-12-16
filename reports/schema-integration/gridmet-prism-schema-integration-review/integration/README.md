# Implementation sources

These are the qualified R implementation, catalog source/model bundle, shared consumer model, generated contracts and examples. The current runtime pin registries identify the tested directory layout and executable inputs. Catalog data, generated schemas and SQL retain their scientific definitions. Package-specific explanatory documents are outside those registries.

Start with the package's [validation protocol](../VALIDATION-PROTOCOL.md), [demo index](../DEMO-INDEX.csv), [user testing instructions](../USER-TESTING.md) and [build record](../BUILD-RECORD.json).

- `dataset-workflow/` is the shared daily dataset path for both datasets.
- `R/`, `profiles/` and `contracts/` implement optional reusable heat derivation and storage acceptance.
- `catalog/` holds the two pinned producer catalogs and matching schema.
- `catalog-source/` holds the associated original authoring modules, family metadata and original build reports.
- `comparisons/` retains the earlier PRISM local proposal and recorded comparison; it is not the active catalog.
- `examples/` and `dataset-workflow/examples/` contain request templates. Workflow configuration examples deliberately require tester-local sources; no local cache is silently installed.
- `tools/` and `dataset-workflow/tools/` are maintainer build/qualification/acquisition utilities. They are not all extra user workflow steps and are not imported by the Amadeus namespace.
- `docs/PRISM-REUSE-FROM-GRIDMET.md` explains the shared and dataset-specific pieces; `docs/SCRIPTS-AND-ADAPTERS.csv` inventories runtime and build roles.

The implementation is external R support around ordinary Amadeus functions. Do not interpret this folder as a newly installed `amadeus::` API. Saved evidence can be queried with the package's `tools/replay_saved.R` without recreating native source data.
