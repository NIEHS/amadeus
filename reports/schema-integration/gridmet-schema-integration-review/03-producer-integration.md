# Producer catalog to consumer build: agreement to establish

The producer supplies the full metadata catalog and its authoritative model/build context. The consumer is the external integration that validates and selects these definitions/facts, binds them to actual Amadeus output and enforces acceptance/storage. The selected consumer view is generated; it is not another factual master.

## Inputs and derived outputs

| Input | Proposed authoritative location | Consumer use |
|---|---|---|
| Dataset metadata | An agreed Amadeus path, proposed `inst/schema/gridmet.json` | Read as data; validate and select records. This proposed location is not asserted to be deployed. |
| Shared model | `amadeus_schema/src/amadeus_schema/schema/amadeus_schema.yaml` and its five imported modules | LinkML generation; no YAML model is inferred from catalog JSON. |
| Producer identity | Manifest linking metadata authoring inputs, catalog hash, model hash/commit and tool environment | Resolve exact compatible inputs; distinguish reproducibility from merely having a path. |
| Consumer policies | Versioned mappings, supported profile, source-unit aliases, tolerances, unit/time/acceptance rules | Explicit code/rules where generation does not cover the required interpretation. |

The producer README describes dataset-family metadata YAML in the parent Amadeus repository, generated JSON and a matching LinkML model. Dataset metadata YAML and model YAML are different inputs. See the frozen [producer recipe](reference/producer-build-README.md). The consumer regenerated model artifacts but did not reproduce that producer catalog-generation process.

## Proposed direct-read build

```text
Pin Amadeus repository revision → read agreed catalog JSON path directly
Pin amadeus_schema revision     → read model YAML entry point directly
                                      ↓
Generate JSON Schema / DDL / model reflection in a fresh output directory
                                      ↓
Validate catalog structure + references + supported bindings
                                      ↓
Derive consumer view / mapping / explicit policies; run regression suite
                                      ↓
Record input/output identities → review → release tested bundle
```

This changes input acquisition, not the scientific/acceptance rules. No source copy is needed. Generated outputs, view materialization and an archived review snapshot are still appropriate derived artifacts; they do not create a second maintained authority. Do not put the dataset JSON into LinkML YAML `imports:`.

Both repository revisions must be fixed, dependencies locked and worktree modifications detected. If inputs change during the build, reject/restart. At runtime, the exporter needs the exact qualified metadata—via versioned generated artifacts or the original verified catalog—not a newer file silently read from the same path. Retain historical revisions so a no-copy build remains reproducible.

## Proposed automation; not yet implemented/qualified here

Start with detection of approved catalog/model repository updates. A reusable CI workflow can read pinned locations, rebuild, compare fields, run structural/reference/negative and small end-to-end tests, and prepare an update plus one review report. Human approval releases the exact tested artifact. Scheduled provider probes can follow once the maintained metadata import mapping is defined; Git cannot infer unannounced provider changes.

Known metadata changes can be prepared deterministically. Unknown unit/time meanings or new model concepts must be reported unresolved; review-only maintenance cannot be guaranteed for arbitrary new science. No runtime AI is required. Proposed automation and missing-file reporting must not be represented as pilot-tested capabilities.

## Minimum producer acceptance package

An explicit authoritative authoring source; a standalone or documented reproducible build context; catalog/model compatibility identities with distinct versions; stable IDs and change policy; machine-readable scientific units/packing/time/format semantics or explicit unknowns; producer validation results; and a repeatable consumer-integration test.

Closure is a successful build from those locations in a clean environment, followed by the agreed native/acceptance/storage tests on the exact resulting bundle. A schema-only PASS is insufficient.
