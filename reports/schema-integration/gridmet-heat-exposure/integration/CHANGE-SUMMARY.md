# Metrics changes on the current catalog integration branch

8 December 2026 — technical review update; scientific/model/production approvals pending.

| Addition | Implementation | What stays the same |
|---|---|---|
| Selected-year comparison | Same site/calendar date, target Tmax minus chosen earlier-year Tmax. | Ordinary Amadeus processing/calculation code and arguments. |
| Historical-average anomaly | Same-date 1991–2020 mean calculated by explicit DuckDB SQL. | Native gridMET catalog variables and native units. |
| Percentile heat exposure flags | 1991–2020 pooled ±15-day reference window, type-7 P90/P95, inclusive comparison. | No implicit heatwave, health-risk or trend classification. |
| Additive LinkML models | Maintained request/historical/storage/percentile YAML imports six shared modules; build generates request/publication JSON Schemas. | No edit to the producer's raw catalog or the existing branch's frozen review. |
| Optional native R request | Sites/date/metric selection/reference year and configurable cached sources. | No new package export, public Amadeus argument or runtime Python/AI dependency. |
| New actual-operation recording | Brackets process/calculate/reference decoding/metric SQL with timestamps and identities. | No reconstructed source-acquisition history. |
| Automatic post-calculation enforcement | JSON Schema, identity checks, 30 SQL rules, typed Parquet readback, persistent DuckDB and guarded queries. | User does not call a separate validator. Actual-data checks still execute automatically. |
| Decision/evidence package | Fresh branch-specific requests, positive and negative SQL, independent quantile and integrity evidence; pending human review register. | Technical acceptance does not grant scientific or production approval. |

The addition includes a scoped catalog bridge for these metrics; it is not a replacement for every storage-boundary feature or dataset. External raw annual sources remain explicit configured inputs. Complete run publications are retained separately; only selected current evidence is included for review. No previous-pilot source bundle or results are copied into this update.

See `profiles/HUMAN-REVIEW.csv` for scientific/time/unit/missingness/acceptance/model decisions. Governance and expanded deployment/calendar/backend qualification remain before production. Performance improvements are not claimed by this compatibility exercise.
