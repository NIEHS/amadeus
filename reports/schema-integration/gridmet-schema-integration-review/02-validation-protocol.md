# Storage-boundary validation protocol

Purpose: connect model definitions and catalog metadata to actual execution evidence and accepted storage without replacing ordinary Amadeus science. The supported test profile is daily gridMET point extraction; this protocol is not universal qualification for every dataset or operation.

```text
1 BUILD: matching model + producer catalog + explicit consumer policies
                   ↓ qualified, pinned artifacts
2 EXECUTE: request → download → process → calculate (ordinary Amadeus)
                   ↓ actual outputs + execution recording
3 ACCEPT: construct new instance → structure / geometry / semantic SQL
                   ↓ staged typed Parquet + readback → acceptance
4 STORE / QUERY: load accepted representation → integrity / reopen / guard → query
```

| Checkpoint | What is checked | Mechanism and boundary |
|---|---|---|
| 1. Build and qualify | Valid model generation, catalog representation, reference targets, selected-code coverage, view parity, mapping compatibility, artifact identity | LinkML generation plus build/reference checks. Future source bytes and values cannot be validated here. |
| 2. Request and actual execution | Existing Amadeus argument/access checks; actual calls, outputs and observed source identities recorded | Ordinary Amadeus owns its existing checks. The recorder observes actual execution; it does not infer history from final values. Current consumer schema enforcement is not inserted into scientific calls. |
| 3. Post-calculation acceptance | Recorded context/output agreement; supported request/raster scope; finite/missingness policy; generated JSON structure; geometry; unit and request bindings; producing-run/asset relations; Parquet readback | External exporter and storage boundary. Boundary SQL is executed by DuckDB; required violations stop normal acceptance. This is runtime work after calculation, not “no runtime validation.” |
| 4. Storage and query | Relational integrity, numeric fidelity under declared tolerances, persistent reopen, publication-file consistency and linked query results | Selected DuckDB adapter, generated database checks and publication guard. Some checks depend on actual rows or bytes and scan them. |

## Types, semantics and provenance are separate

Parquet carries typed columns and can carry metadata. It does not execute LinkML, validate scientific meaning or prove provenance truth on its own. JSON Schema validates representation; separate reference/SQL checks enforce relationships. Assertions about units/time must have approved authority.

The instance links catalog identities, actual request, values, source/run assets and tool runs. Sealed local recording supplies observed scientific history; actual post-calculation conversions add new observed provenance. Preserve both the original scientific recording and the conversion records.

## Acceptance and error outcomes

A valid fixture should pass the agreed stage. A deliberate invalid fixture passes its test only when the expected rejection occurs. Retain stage/rule/message and acceptance/completion status; do not treat any caught exception as proof of the intended rejection. A failed validation must not appear as a normally accepted publication. Preserve original failed-run evidence.

The current finite-value rule is a profile choice for this gridMET trial, not a universal prohibition on legitimate missing observations. Source unavailability, optional omissions and an inability to check availability require distinct outcomes if that capability is added.

## Scaling and repeat checks

Metadata generation is build-time work. Actual value checks, readback, hashes and joins operate on data/bytes and may be linear or more expensive; SQL execution and column pruning can reduce costs without making full validation automatically sublinear. Aggregate per-file/run evidence, avoid row-sized footer metadata, batch checks where appropriate, and benchmark the exact release before claiming efficiency gains.
