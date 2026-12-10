# Shared implementation

One implementation supports the tested gridMET and PRISM daily-Tmax workflows. Start with [workflow and responsibilities](docs/WORKFLOW-AND-VALIDATION.md), [results and limitations](docs/RESULTS-AND-LIMITATIONS.md) and [replay instructions](docs/REPLAY.md).

The model contains five substantive YAML modules and one entry point under `profiles/`. `tools/build_runtime.py` generates two request schemas and the shared publication schema and fingerprints runtime inputs. It does not create dataset facts or perform temperature arithmetic. Semantic SQL is authored, versioned and tested separately.

The reviewed runtime contract digest is `2aa28308c7ff71b7dca44437696df7caef5dbc50745ee21884c21b06d4c72ea7`. Do not edit pinned R, model, policy, catalog or contract files and regenerate the manifest merely to bypass a drift check. Such changes require review, a new build and appropriate acceptance replay. Examples and developer audit tools are outside that runtime-input manifest and are covered by the overall review manifest.

Source catalogs/profiles, native adapters and scientific policy remain distinct from shared structures and SQL. The current user path requires R/Amadeus and the documented integration dependencies; no AI, Python, LinkML, uv or just process runs inside that user path. Python tools here are developer/maintainer utilities.
