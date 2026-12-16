# gridMET and PRISM: schema integration review

This package connects the producer's dataset catalogs to a pinned consumer contract, native Amadeus processing and calculation, observed provenance, post-calculation validation, Parquet, DuckDB and guarded queries. Optional heat exposure metrics extend the ordinary dataset workflow. PRISM reuses the common contract, storage, rules and heat calculations used for gridMET; source interpretation stays explicit in two small adapters and dataset profiles.

**Status: a technical review release.** Both datasets have demonstrated daily point workflows. This does not mean every product in either dataset is onboarded, every scientific policy is approved, or an independent user has completed a replay.

## Purpose and deliverable

The objective is to turn a dataset request and actual Amadeus results into a schema instance with traceable source/run links and explicit technical acceptance. The deliverable combines that instance, its pinned contract, validation outcomes and accepted storage/query evidence. The supplied R runner coordinates existing Amadeus functions and storage-boundary acceptance outside the Amadeus namespace.

Two delivery routes are described in [WORKFLOW-OPTIONS.md](WORKFLOW-OPTIONS.md) and the [standalone workflow visual](workflow-options.html): the external runner is implemented; an installed Amadeus workflow is proposed. Both should use the same contract and shared boundary implementation. No package-integrated API is claimed by these diagrams.

## Supported scope

| Item | gridMET | PRISM |
| --- | ---: | ---: |
| Producer catalog bindings inspected | 48 | 39 |
| Native daily variables exercised | 16 | 7 |
| Ordinary observations, two sites and one target day | 32 | 14 |
| Observations available to each heat demonstration | 1,864 | 1,864 |
| Historical-average / prior-year comparison results | 4 | 4 |
| P90 / P95 threshold results | 4 | 4 |
| Ordinary SQL rules / heat SQL rules | 20 / 37 | 20 / 37 |

The target is 2025-02-05 at Raleigh and Denver. The demonstrated historical mean uses user-selected continuous years 2001–2020; the prior-year comparison uses 2021; percentile reference years remain 1991–2020 with a ±15-day calendar window. Those choices remain scientific review items. The 64 other catalog bindings are recorded as metadata-only, including drought indices and PRISM monthly, annual and normal products. Other locations, dates, polygon operations and full acquisition paths need additional coverage.

## Workflow

| Checkpoint | Main work | Output and implementation |
| --- | --- | --- |
| 1. Build/pin | Validate catalog metadata, resolve supported bindings, generate schemas and fingerprint the contract | Execution profiles and generated contracts; `integration/dataset-workflow/tools/import_catalogs.py` and `build.py` |
| 2. Request/source/native execution | Bind sites, dates, variables and source bytes; observe native processing and calculation | Calculated observations, events, source identities and instance; `integration/dataset-workflow/R/run.R` |
| 3. Post-calculation acceptance | Check the instance and semantic rules in staging DuckDB; write/read typed Parquet; reopen and check the persisted database | Parquet, database, validation results, manifest and acceptance receipt; `integration/dataset-workflow/R/storage.R` |
| 4. Publication verification/query | Verify required owned files and database identity before read-only queries | Values and lineage queries; `integration/dataset-workflow/R/query.R` |

Optional heat derivation consumes accepted Tmax observations and verified references, executes shared metric SQL, and applies its own schema/storage acceptance. See [the validation protocol](VALIDATION-PROTOCOL.md) for all four checkpoints and [the record walkthrough](RECORD-WALKTHROUGH.md) for two concrete traces and a rejected example.

## Run and inspect

1. Run the saved example using [QUICK-START.md](QUICK-START.md).
2. Follow [RECORD-WALKTHROUGH.md](RECORD-WALKTHROUGH.md) through one gridMET and one PRISM record.
3. Use [USER-TESTING.md](USER-TESTING.md) for a fresh native request with accessible sources. [METRIC-INPUTS.md](METRIC-INPUTS.md) describes the optional heat request.
4. Record the outcome in [TEST-REPORT-TEMPLATE.md](TEST-REPORT-TEMPLATE.md), including any step that required help.

`tools/user_test.R` provides dependency checks, workspace preparation, saved/native workflow execution, isolated rejection demonstrations and automatic test reports. It reuses existing scientific runners and rules; these test-only operations do not add checks or dependencies to normal Amadeus calculations.

[AMADEUS-WORKFLOW-INTEGRATION.md](AMADEUS-WORKFLOW-INTEGRATION.md) explains the difference between repository placement and an installed `amadeus::` interface, the available testing routes, and five implementation gates for package integration. Installed package integration remains proposed.

[DEMO-INDEX.csv](DEMO-INDEX.csv) lists individual files to open. [Directory layout](DIRECTORY-LAYOUT.md), [implementation changes](CHANGE-SUMMARY.md) and [the previous/current comparison](PREVIOUS-REVIEW-VERSUS-CURRENT.md) provide supporting detail. The [comprehensive](presentations/amadeus-schema-integration.html) and [15-slide](presentations/amadeus-schema-integration-brief-15.html) decks support discussion.

## Evidence

| Evidence | Where to inspect it |
| --- | --- |
| Catalog mapping and generated contract | `integration/dataset-workflow/catalog-build/`; [catalog tests](evidence/layout-qualification/catalog-import-tests.csv) |
| Actual instances, observations and receipts | [gridMET snapshot](evidence/gridmet/snapshot/ordinary/) and [PRISM snapshot](evidence/prism/snapshot/ordinary/) |
| Qualified current layout and repeat-result comparison | [qualification](evidence/layout-qualification/qualification.json) and [result equivalence](evidence/layout-qualification/result-equivalence.csv) |
| Deliberate invalid cases and expected rejection | [daily boundary tests](evidence/layout-qualification/boundary-tests.csv), [gridMET heat tests](evidence/layout-qualification/gridmet/qualification/negative-rules.csv), [PRISM heat tests](evidence/layout-qualification/prism/qualification/negative-rules.csv) |
| Saved integrity, rule and query checks | [saved replay summary](evidence/layout-qualification/saved-replay-summary.csv) |

[RECORD-WALKTHROUGH.md](RECORD-WALKTHROUGH.md) connects these files using the same variable/site/date in each dataset. Snapshots retain their historical identities; current layout qualification records the repeat executions separately.

## Limitations and decisions

[VALIDATION-STATUS.md](VALIDATION-STATUS.md) defines the qualified scope. [GAPS-AND-DECISIONS.csv](GAPS-AND-DECISIONS.csv) records unresolved coverage, scientific and operational requirements. Independent user testing and scientific/producer/production approvals remain pending. Technical acceptance establishes compliance with the implemented checks; it does not establish every scientific assumption or all dataset capabilities.

## Layout and reuse

The earlier `temperature-metrics-schema-integration-review` package provides historical comparison evidence. This package contains implementation and build inputs in `integration/`, qualification outputs in `evidence/`, verification and replay utilities in `tools/`, and an inventory and checksum manifest. `presentations/` contains two standalone HTML decks and their editable sources.

See [DIRECTORY-LAYOUT.md](DIRECTORY-LAYOUT.md) for the roles of `catalog-source/` and `dataset-workflow/`, their path migration and historical publication compatibility.

Runtime R code and generated contracts are checked against the current 70-file pin registry. Source-directory names and their references have been migrated as described in the directory layout. No Amadeus package implementation, namespace, public API or dependency declaration is changed by this integration package. `tools/replay_saved.R` is a review utility using existing R packages. Python and LinkML remain maintainer build/test tools. AI assisted development, review and documentation; neither AI execution nor an AI service is involved in runtime acceptance or scientific decisions.

Read [`BUILD-RECORD.json`](BUILD-RECORD.json) for source identities and [`GAPS-AND-DECISIONS.csv`](GAPS-AND-DECISIONS.csv) for limitations and acceptance actions. Human scientific, producer and production approvals are pending.

[`VALIDATION-TRACEABILITY.csv`](VALIDATION-TRACEABILITY.csv) connects the main validation areas to authority, implementation, evidence, AI assistance and pending human decisions.
