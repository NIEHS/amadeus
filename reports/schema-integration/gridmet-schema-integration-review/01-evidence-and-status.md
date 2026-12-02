# What the evidence establishes

This report summarizes frozen technical evidence. Packaging on 2 December does not create a new qualification date.

| Question | Recorded result | Practical limit |
|---|---|---|
| Does the new catalog fit its matching model? | 48 bindings; 144 metadata fixture outcomes matched expectations; no structural errors for the full catalog under the regenerated companion model | Not proof of scientific interpretation or native execution of all bindings |
| Why did the older model report errors? | 49 structural compatibility errors under the older frozen model; none under the matching new model | Model/consumer migration evidence, not 49 bad variables |
| Does the consumer view retain producer facts? | All 16 selected rows matched source binding IDs, labels and native/canonical units in the selected review | Projection is not the full catalog; approval of scientific authority remains false |
| Did ordinary Amadeus execute the daily profile? | 16 variables × 2 sites × 3 dates = 96 finite native results | Cached source inputs; one recorded environment; installation source commit unavailable |
| Is the new instance linked and accepted? | Acceptance records the exact schema and instance hashes; native K retained with 12 recorded canonical conversion runs/assets | Conversion and 07:00 UTC daily interpretation are technical policies pending approval |
| Do rejection checks work? | 71 boundary fixtures, 16 altered-output rejections and 3 publication-tamper rejections recorded expected outcomes | Finite fixture coverage, not exhaustive correctness or security proof |
| Can accepted values be stored and queried? | 96 Parquet and database value records; 142 generated database integrity queries; persistent reopen; selected query rows provided | DuckDB core/WKT path only; database numeric difference assessed with declared tolerance; some integrity queries cover empty tables |
| What was replayed for the presentation? | 4 structural cases, 2 unit-SQL cases and 6 query rows; consumer-view parity checked separately | Not a repeat of all 72 boundary SQL rules, all 142 database checks or native execution |

Key receipts are [catalog summary](evidence/catalog-tests-summary.json), [end-to-end audit](evidence/end-to-end-audit.json), [acceptance](evidence/acceptance.json), [database receipt](evidence/receipt.json), and [selected replay receipt](evidence/review-receipt.json).

## Comparison with the earlier baseline

The main improvement is coherent use of the supplied catalog and its matching generated model, with explicit consumer mapping and recorded canonical derivation. It is not a demonstrated performance improvement. The factual metadata authority moved from the earlier package-derived/frozen pilot envelope to a pinned full producer catalog plus a derived daily view. See [bounded comparison](evidence/pilot-versus-new-catalog.csv).

No new Amadeus implementation/namespace dependency was introduced by that external consumer. However, the consumer does influence its own acceptance, interpretation and exported representation. Ordinary scientific results and the derived canonical representation must remain distinguishable.

## Versions and guarantees

The pinned schema/catalog checkout was `ced70ce0559194708ad8d81dcdb61ef0c6f57205`; catalog SHA256 `80da4a831d1160c1ab8476994860be13cabed55110cb9a1afd4ac26d45025275`. Both old and newer model labels were `0.1.0`; this collision is an unresolved governance issue. The observed Amadeus version was 2.0.4, with its source commit unavailable. Do not infer whole-package identity from a version label.

Local provenance seals and publication hashes detect selected inconsistencies but do not independently attest execution or guarantee the source was unchanged throughout science. Production and scientific approval remain false. Current full-workflow scaling, Sedona qualification and rollback/recovery are not established by these records.
