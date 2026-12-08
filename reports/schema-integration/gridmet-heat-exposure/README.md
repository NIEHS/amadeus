# gridMET heat exposure metrics — branch update

This additive update is based on the existing `gridmet-catalog-schema-integration-review` branch of NIEHS/amadeus. It adds the three heat exposure metric families without replacing the existing catalog integration review or modifying Amadeus package code.

1. Read [the integration guide](integration/README.md) and [changes](integration/CHANGE-SUMMARY.md).
2. Inspect [the four-checkpoint workflow](integration/workflow.mmd), [maintained YAML](integration/profiles/) and [generated contracts and SQL](integration/contracts/).
3. Review fresh branch-specific evidence under `evidence/` and the pending [human decisions](integration/profiles/HUMAN-REVIEW.csv).
4. Follow `MANUAL-UPDATE.md` after reviewing the acceptance report.

The addition uses ordinary Amadeus process/calculate operations, actual external recording and post-calculation JSON Schema/SQL/Parquet/DuckDB enforcement. No runtime AI is used. Scientific, model and production approval remain pending.

Only metrics sources, required shared models and new selected evidence belong in this folder. No previous-pilot bundle or result snapshot is included. Raw source caches, database/Parquet publications and installed libraries are not distributed here. Full runs are retained separately for reproducible guarded queries.

The existing branch contains a frozen review of the wider integration, not a complete reusable boundary runtime. This metrics candidate supplies its own scoped catalog bridge and boundary. Testing it on this branch demonstrates the documented package/contract/storage path; it is not a claim that every earlier full-release path was requalified.
