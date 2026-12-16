# Schema integration workflow options

## Purpose and status

The two options use the same intended contract and acceptance criteria. They differ in user interface, deployment and maintenance responsibility. The external runner is implemented and has bounded technical evidence. The installed Amadeus workflow is proposed and requires implementation and qualification.

| Area | External workflow runner | Integration within Amadeus |
| --- | --- | --- |
| Status | Implemented; maintainer saved/native tests passed | Proposed; no package-integrated qualification claimed |
| User entry point | Command-line runner, optionally through the user-testing helper | A supported opt-in package workflow, with its public interface still to be agreed |
| User inputs | Request JSON, sites, source index and accessible files; optional heat/reference configuration | Familiar scientific arguments, integration selection and publication location; request/source context constructed internally |
| Contract loading | Pinned artifacts in `integration/` | Proposed installed bundle under `inst/schema/` |
| Scientific work | Existing Amadeus functions called by the external coordinator | The same scientific functions coordinated inside the package |
| Provenance | Successful native calls observed by the runner; source/cache/reuse scope retained; failures have the available diagnostics | Explicit context across registration/download, processing and calculation; success/failure capture requires implementation |
| Acceptance | Existing schema/SQL/Parquet/database boundary | Shared callable boundary invoked automatically by the enabled workflow |
| Evidence | Instances, validation outcomes, receipts, manifests, queries and user-test diagnostics | Equivalent publication evidence; final user-facing return/receipt interface requires agreement |
| Package changes | No modifications to ordinary installed Amadeus functions | Callable R implementation, installed resources, agreed exports/help, dependency handling and package tests |
| Primary use | User testing, diagnosis and regression baseline | Supported installed user experience after qualification |

## Common contract and four checkpoints

1. **Build/pin:** source YAML/model, catalog metadata and explicit policies produce generated schemas/execution views plus pinned SQL and manifest. Consumer generation is demonstrated; original producer generation was not repeated.
2. **Request/source/native execution:** bind selections and actual sources, then observe processing and calculation. Native input assertions remain in place.
3. **Post-calculation acceptance:** validate actual records/relationships using schema and staging DuckDB SQL, verify typed Parquet readback and persisted database, then issue technical acceptance.
4. **Publication verification/query:** verify required owned files and database identity before returning values and lineage.

The build-time arrow carries the **pinned contract: metadata bindings, schemas, rules and versions**. It does not carry prevalidated future observations. SQL is loaded and executed by the runtime code; it is not inserted into the schema instance. The instance identifies its applicable contract and contains actual records.

## Option 1: external runner

```text
Pinned catalog/model/policies → compiled contract ─────────────────────┐
                                                                    │
User request + sites + source index + accessible source files         │
                         ↓                                          │
Request/source checks ←──────────────────────────────────────────────┤
                         ↓                                          │
Existing Amadeus process → calculate                                 │
        runner records actual successful calls and asset links       │
                         ↓                                          │
Schema instance → shared post-calculation boundary ←──────────────────┘
                         ↓
Staging SQL → Parquet readback → persisted database checks
                         ↓
Acceptance/manifest → guarded values and lineage queries
```

Source acquisition is an explicit preparation step. Cached source registration does not establish a new download event. Optional heat derivation consumes accepted Tmax/reference observations, executes shared metric SQL, and applies its heat schema and 37-rule acceptance boundary. Daily and heat publications have separate acceptance; the coordinator is not an atomic transaction across both.

The main coordinator is `integration/dataset-workflow/R/run_workflow.R`. `tools/user_test.R` adds workspace preparation, dependency checks, isolated rejection demonstrations and diagnostic reporting. These are different roles: testing activities are not extra production calculations.

Available testing modes:

```bash
Rscript tools/user_test.R saved replays/user-001 user-01
Rscript tools/user_test.R prepare prism /path/to/new-prism-inputs
# Provision actual source files/index before running the workflow.
Rscript tools/user_test.R workflow /path/to/new-prism-inputs/workflow.json /path/to/new-results user-01
```

Saved testing reuses native-execution evidence. Workflow testing performs actual native processing/calculation on the provisioned inputs. [USER-TESTING.md](USER-TESTING.md) gives complete steps and evidence expectations.

## Option 2: proposed installed Amadeus workflow

```text
Schema authoring/build → pinned installed contract in inst/schema/ ───┐
                                                                    │
User's usual scientific selections + explicit integration option      │
                         ↓                                          │
Package creates request and per-run context ←────────────────────────┤
                         ↓                                          │
Acquire/register → process → calculate                               │
      record actual operations and input/output bindings throughout  │
                         ↓                                          │
Construct instance → invoke shared callable boundary ←───────────────┘
                         ↓
Staging SQL → Parquet readback → persisted database checks
                         ↓
Acceptance/manifest → agreed package results/receipt/query interface
```

This is a design, not an available API. No function name or new public signature is implied by the diagram. Existing independent calls such as `amadeus::calculate_gridmet()` do not automatically activate this integration. Merely storing files under the repository's `reports/` directory does not install package hooks or export functions.

The first package route should explicitly coordinate supported operations. It should construct request/source context from actual arguments and operations, avoiding duplicate manual JSON preparation. Provenance starts before source registration/download and is carried through processing/calculation; it cannot be reconstructed completely from the final value table alone.

## Shared implementation and qualification path

The proposed refactor is one callable implementation for contract loading, scoped recording, instance construction, validation/publication and guarded queries. External scripts become thin adapters to that implementation. The package workflow must not maintain a separate copy of the scientific rules.

| Gate | Required result |
| --- | --- |
| Shared R refactor | Existing external results and accepted/rejected cases remain equivalent; workflow globals and CLI parsing are separated from callable functions |
| Installed contract | Package resolves pinned resources without development paths or runtime LinkML/Python |
| Package context | Actual request/source/stage bindings are preserved; failures and cache/reuse scope are explicit |
| Automatic boundary | Actual calculation outputs are validated/published with the same acceptance criteria |
| Comparative tests | Values, types, temporal/unit meaning, provenance relationships, rejection coverage and stored/query results are compared using identical inputs |
| User and efficiency tests | Independent user trial and controlled time/memory/I/O evidence on the exact proposed package version |

See [AMADEUS-WORKFLOW-INTEGRATION.md](AMADEUS-WORKFLOW-INTEGRATION.md) for implementation details.

## Scope and limitations

Current evidence covers 16 daily gridMET and seven daily PRISM variables in bounded daily point cases, with optional heat exposure metrics. Another 64 catalog bindings remain metadata-only. Current accepted storage/query evidence uses DuckDB; additional engines need qualification. Independent user, scientific, producer and production approvals remain pending.

The testing helper has 11 automated maintainer cases. Its SQL-unit rejection demonstrates a named rule on a copy, and its Parquet mutation exercises the actual query guard. It does not replace the retained full-writer/schema qualification suite. Report outcomes must distinguish saved, native and derived execution.

AI assistance supported development, review and documentation. Neither option relies on an AI service for execution or acceptance. Rule authority, temporal/unit interpretation, provenance truth and adoption decisions require human review.

## Visual files

- [Two-option visual comparison](workflow-options.html): standalone HTML with no diagram-rendering service required.
- [External runner Mermaid source](workflow-external.mmd).
- [Proposed package workflow Mermaid source](workflow-amadeus-proposed.mmd).

The visuals describe existing components and proposed placements. They do not create or enable the proposed package functionality.
