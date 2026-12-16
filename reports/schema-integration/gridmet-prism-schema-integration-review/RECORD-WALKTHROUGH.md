# Follow a record from request to query

These examples trace precipitation at **Raleigh on 2025-02-05** through the same four checkpoints for gridMET and PRISM. They demonstrate general dataset integration independently of optional temperature metrics. Values and identifiers below come from the retained accepted snapshots; the later layout qualification reproduced the results without numerical changes.

Run [the quick start](QUICK-START.md) to expand the complete saved publications and produce guarded query CSVs. The selected snapshot files linked below can also be inspected without running anything. Snapshots are partial copies; query commands require the complete publication produced by replay.

## 1. Build/pin: identify the meaning of the requested variable

| Item | gridMET | PRISM |
| --- | --- | --- |
| Requested variable | `pr` | `ppt` |
| Catalog product-variable ID | `amadeus:pvar/gridmet.pr` | `amadeus:pvar/prism_ppt_daily_4km.ppt` |
| Native source member | `precipitation_amount` | `Band1`, interpreted using the paired metadata |
| Canonical variable | `amadeus:var/precipitation_daily_amount` | `amadeus:var/precipitation_daily_amount` |
| Native unit | `mm` | `mm` |

Open the [gridMET catalog](integration/catalog/gridmet.json) and [PRISM catalog](integration/catalog/prism.json), then search for the exact product-variable IDs. Follow those IDs into [field-mapping.csv](integration/dataset-workflow/catalog-build/field-mapping.csv) and [profiles.json](integration/dataset-workflow/profiles.json).

`import_catalogs.py` validates the pinned catalogs and resolves the executable profiles. `build.py` generates request/publication JSON Schemas from LinkML. The runtime manifest fingerprints the accepted combination. The schemas specify structure; the profile and semantic rules bind each variable to its catalog meaning and unit.

## 2. Request/source/native execution: observe the requested result

The retained requests include both sites and all supported daily variables. Filter each instance to the selected Raleigh precipitation observation:

| Field | gridMET record | PRISM record |
| --- | --- | --- |
| `id` | `gridmet:pr:raleigh:2025-02-05` | `prism:ppt:raleigh:2025-02-05` |
| `site_id` / `date` | `raleigh` / `2025-02-05` | `raleigh` / `2025-02-05` |
| `value` / `unit` | `0` / `mm` | `0` / `mm` |
| `valid_time_start` | `2025-02-05T07:00:00Z` | `2025-02-04T12:00:00Z` |
| `valid_time_end` | `2025-02-06T07:00:00Z` | `2025-02-05T12:00:00Z` |
| `source_asset` | `asset:25` | `asset:1` |
| `calculated_asset` | `asset:27` | `asset:6` |
| `producer_event` | `calculate:pr-2025-02-05` | `calculate:ppt-2025-02-05` |

Open the [gridMET instance](evidence/gridmet/snapshot/ordinary/schema-instance.json) and [PRISM instance](evidence/prism/snapshot/ordinary/schema-instance.json). Each instance contains:

1. `request`: the selected dataset, variables, dates and site-file reference.
2. `locations`: coordinates for `raleigh` and `denver`.
3. `observations`: the record above with its catalog and lineage bindings.
4. `events`: the referenced calculation and upstream processing call, including package/function identity and recorded arguments.
5. `assets`: source/calculated file identity, scope, checksum and producer-event link.

`dataset-workflow/R/run.R` verifies source hashes and bindings, invokes native Amadeus functions and checks output membership, finite values and independent source-value parity. PRISM also uses paired XML to establish element, date, unit and interval meaning. A value of zero is a valid finite observation.

The two date labels are the same, but their recorded physical intervals differ. The integration preserves that distinction; a shared canonical variable does not establish identical temporal support across datasets.

## 3. Post-calculation acceptance: establish what was stored

For either record, `dataset-workflow/R/storage.R` follows this sequence:

1. Validate the actual instance/request against the generated JSON Schemas and current contract identity.
2. Verify required assets and construct staging DuckDB tables containing observations, policy and lineage context.
3. Execute 20 named SQL rules covering catalog/unit binding, request completeness, source/native values, locations, intervals and provenance relationships.
4. Write the persisted tables to typed Parquet and compare readback in both directions.
5. Reload from Parquet, reopen the persisted DuckDB database and repeat the semantic rules.
6. Write validation outcomes, the database receipt, publication manifest and technical acceptance receipt after successful checks.

DuckDB therefore performs validation before publication as well as supporting later queries. Parquet supplies typed storage/readback; it does not independently execute these semantic rules.

Inspect [gridMET validation results](evidence/gridmet/snapshot/ordinary/validation-results.json) and [PRISM validation results](evidence/prism/snapshot/ordinary/validation-results.json). Then inspect each dataset's `database-receipt.json` and `acceptance.json` in the same directory. The receipts report **32** total gridMET and **14** total PRISM observations, 20 named SQL rules, successful Parquet readback and persistent reopen. The single selected record belongs to those larger accepted publications.

The complete replay expands `parquet/observations.parquet` and `database/observations.duckdb` inside each `ordinary/` publication. That output name is retained for interface compatibility; the implementation source directory is now `dataset-workflow/`.

## 4. Publication verification/query: find the same record

After quick-start replay, open:

```text
replays/quick-start/saved/gridmet/ordinary-query.csv
replays/quick-start/saved/gridmet/ordinary-lineage-query.csv
replays/quick-start/saved/prism/ordinary-query.csv
replays/quick-start/saved/prism/ordinary-lineage-query.csv
```

Filter the values files by the exact record IDs above, or by variable/site/date. Confirm that value, unit, catalog binding and event/asset links match the instance. The lineage query reports the source identity and native function/package for the same observation.

The replay invokes `dataset-workflow/R/query.R`, which checks acceptance, required owned files, their hashes/sizes and database identity before querying. A readable CSV alone does not establish publication integrity; the guarded query and receipts supply that evidence.

## A rejected example: precipitation labeled as temperature

The controlled `wrong_unit` fixture starts with a precipitation observation whose expected unit is `mm`, then changes its unit to `K`. The field remains a valid string, so the semantic meaning must also be checked.

| Item | Recorded outcome |
| --- | --- |
| Checkpoint | 3: post-calculation acceptance |
| Test implementation | `integration/dataset-workflow/tools/test_boundary.R` |
| Enforcing rule | `catalog_unit_binding` in `integration/dataset-workflow/contracts/rules.json` |
| Expected error | `SEMANTIC_RULE:catalog_unit_binding` |
| Observed error | `SEMANTIC_RULE:catalog_unit_binding` |
| Test result | `passed=TRUE`: the expected rejection occurred |

See the `wrong_unit` row in [boundary-tests.csv](evidence/layout-qualification/boundary-tests.csv). The boundary stops before issuing technical acceptance. Temporary staging files may exist; their existence does not make them an accepted publication. The test mutates an isolated fixture, not the retained accepted examples.

## Optional heat exposure continuation

Heat derivation uses accepted **Tmax** observations: gridMET `tmmx` or PRISM `tmax`. Precipitation is not a heat input. These Tmax observations first pass the same general workflow, then connect to accepted reference observations through `R/import_observations.R` and `dataset-workflow/R/link_metrics.R`.

`R/reference_policy.R` resolves the selected period, `R/metrics.R` executes the shared SQL, and `R/storage_boundary.R` applies the heat schema and 37 semantic rules. The saved heat `query-parent-binding.csv` files link target values/intervals to their accepted parents; `query-original-comparisons.csv` and `query-results.csv` show comparisons and percentile outcomes. The [gridMET heat evidence](evidence/gridmet/snapshot/heat/) and [PRISM heat evidence](evidence/prism/snapshot/heat/) retain those files.

Use [METRIC-INPUTS.md](METRIC-INPUTS.md) for the selectable historical-average years, prior year and fixed percentile profile settings. Scientific approval and independent user testing remain separate from technical acceptance.
