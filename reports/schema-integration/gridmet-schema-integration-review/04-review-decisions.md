# Decisions needed before adopting the integration

| Order | Agreement | Evidence needed for approval |
|---|---|---|
| 1 | Authoritative catalog location, authoring source and complete model/build bundle | Exact paths, source commits/hashes, producer rebuild recipe and clean build report |
| 2 | Unit/packing and physical daily-time authority | Reviewed source evidence; explicit machine-readable representation; decode-once/unit/time fixtures |
| 3 | Distinct version and compatibility rules | Old/new model identities no longer share an ambiguous release label; compatible producer-consumer matrix and migration policy |
| 4 | Consumer support and acceptance profile | Daily 16 scope explicit; categories/continuous indices marked unsupported or not executed until qualified; legitimate missingness policy agreed |
| 5 | Direct-read adoption and automated updates | Clean pinned two-repository build, input-change detection, generated-view parity, negative tests and one small end-to-end replay |
| 6 | Release qualification | Exact bundle repeated in affected environments; provenance limitations accepted or resolved; engine/scaling claims limited to measured evidence |

Reviewers should record the decision, rationale, supporting evidence, approver and date through the repository review/release process. Blank or pending approval is not a PASS. This review package adds no internal Amadeus SQL or provenance implementation.

## Concrete first three actions

1. Agree the producer input contract: JSON path, matching model revision, manifest and a reproducible generation location. Exercise a clean build that reads both repositories directly.
2. Resolve or explicitly bound temperature/canonical units, specific humidity, packed-reader state and daily interval meaning. Turn each accepted decision into a versioned policy and positive/negative fixture.
3. Repeat the daily gridMET acceptance/storage suite on the exact candidate output from step 1. Include one native run in another affected environment; retain new receipts and compare values, request binding, provenance and database fidelity before adoption.

No speed gain, all-48 native coverage, all-engine support or production approval is requested on the basis of this package alone.
