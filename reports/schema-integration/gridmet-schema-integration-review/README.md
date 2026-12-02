# Storage-boundary catalog integration: focused review

Prepared 2 December 2026. Documentation and selected frozen evidence only; no package change, new scientific run, commit or push is performed by this preparation.

The review asks whether the supplied gridMET catalog, matching shared model and external storage-boundary consumer form a coherent, reproducible connection from dataset metadata to accepted queryable results. It also asks what the producer must supply before the proposed direct-read integration can replace the experimental copied-input build.

Read in this order:

1. [Evidence and current status](01-evidence-and-status.md): what was tested and what was not.
2. [Validation protocol and workflow](02-validation-protocol.md): four checkpoints, what each checks and where enforcement occurs.
3. [Producer-to-build integration](03-producer-integration.md): required inputs, direct-read proposal and build dependencies.
4. [Prioritized integration gaps](producer-consumer-gaps.csv): evidence, requested changes and closure tests. The first rows concern the producer/model interface; later rows identify shared or consumer limits.
5. [Decisions for review](04-review-decisions.md): concrete agreements needed before adoption.
6. [References and code map](05-reference-map.md): only the selected files relevant to this review.

[Push preparation](06-branch-guide.md) describes how to place only this folder on a clean new branch. The current working tree contains previously staged original-pilot material; do not use a broad commit or `git add .` to publish this package.

## Producer integration gaps to resolve first

| Priority | Missing agreement or evidence | Why it blocks seamless integration |
|---|---|---|
| P0 | Reproducible producer inputs and generation context | The standalone catalog checkout cannot currently reproduce its own producer build |
| P0 | Distinct model/catalog versions and compatibility manifest | Old/new model labels collide even though the old model rejects the new representation |
| P0 | Approved native/canonical units and packing semantics | Automatic mapping must not apply a scientifically wrong or repeated conversion |
| P0 | Machine-readable physical time meaning | Current 07:00 UTC interpretation depends on prose and remains review-pending |
| P1 | Stable direct-read path, pinned revisions and runtime metadata access | Reading a path must not silently select a different catalog than the qualified build |

These are interface/scientific-authority gaps, not a finding that the entire new catalog is invalid. Consumer execution/engine/scaling limits are listed separately in the gap table.

## Established scope

- Recorded native science/storage qualification: **25 November 2026**, using identical cached source inputs for comparison; not a new-download qualification.
- **48 metadata bindings** checked; **16 daily bindings** natively exercised across 2 sites and 3 dates, producing **96 finite native results**.
- Matching model generation, catalog structural/reference tests, new run-instance acceptance, typed Parquet/readback and selected DuckDB qualification were recorded.
- **32 other bindings were not natively executed**. All-engine support, complete scientific authority, cross-environment portability and production readiness are not established.
- The consumer uses ordinary Amadeus scientific calls. External recording captures actual execution; post-calculation export constructs and validates the new instance and handles storage.
- Explicit exporter transformations remain: native K is retained and canonical Cel is derived with recorded runs/assets. Unit/time interpretations require human approval.

## Read “current” and “proposed” separately

The tested experiment copied/pinned a full producer catalog and matching YAML modules into an isolated consumer workspace. The proposed next integration reads catalog JSON from an agreed location such as `amadeus/inst/schema/gridmet.json` and YAML from a pinned `amadeus_schema` checkout. That location/direct-read automation has **not** been qualified by the recorded tests. Placing JSON in a folder alone does not implement the integration.

## Evidence handling

Snapshots under `reference/` and `evidence/` are immutable review inputs, not additional maintained authorities or an executable production distribution. Historical absolute paths inside original records/code are retained as evidence; their presence does not make this package independently runnable. Raw NetCDFs, Parquet data, the database and all runtime helpers are intentionally excluded.

Run `python3 verify_review.py` to verify this review package's checksums, coverage counts, receipt/instance identities and recorded expected outcomes. This is an integrity/consistency check, not a rerun of native science or database SQL.

AI assistance was used to assemble documentation, organize existing evidence and author/review the packaging check. It is not a runtime dependency or scientific authority. Human review is required for unit authority, temporal meaning, request-to-result binding, provenance trust, acceptance policies and release approval.
