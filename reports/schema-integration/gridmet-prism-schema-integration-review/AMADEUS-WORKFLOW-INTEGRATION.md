# Integrating the schema workflow into Amadeus

## Objective and current status

The objective is an Amadeus user workflow that accepts familiar dataset, variable, location and date selections, captures actual execution history, and automatically applies the qualified storage boundary. Users should be able to inspect the resulting instance, validation outcomes, accepted storage and queries.

The current implementation demonstrates that connection through an external R runner. Installation as an Amadeus feature remains proposed.

[WORKFLOW-OPTIONS.md](WORKFLOW-OPTIONS.md) compares the two routes and their qualification gates. [workflow-options.html](workflow-options.html) shows both workflows visually, with implemented and proposed steps explicitly distinguished.

| Route | Available now? | How it operates |
| --- | --- | --- |
| Saved user testing | Yes | `tools/user_test.R saved` verifies retained publications, queries stored values/lineage and demonstrates expected rejections on copies |
| Fresh native workflow testing | Yes, with provisioned inputs | `tools/user_test.R workflow` invokes existing Amadeus processing/calculation, records observed operations and applies the storage boundary |
| Independent native R calls | Amadeus functions are available | Calls such as `amadeus::process_gridmet()` and `calculate_gridmet()` perform their existing work; they do not automatically activate this integration |
| Installed schema-enabled Amadeus workflow | Proposed | A package entry point would coordinate the same scientific functions and shared contract/recording/boundary implementation |

## Repository placement and installed functionality

These are different delivery locations:

| Location | Role |
| --- | --- |
| `reports/schema-integration/gridmet-prism-schema-integration-review/` | Current implementation reference, testing utilities, qualification evidence and documentation in a repository checkout |
| `amadeus_schema` authoring sources | Maintained LinkML definitions, catalog metadata and build authority |
| Proposed Amadeus `R/` modules | Callable integration code loaded with the installed R package |
| Proposed Amadeus `inst/schema/` bundle | Pinned, compiled catalogs/profiles, JSON Schemas, SQL and manifest shipped as package resources |
| Amadeus `NAMESPACE`, help and tests | Define and document any public API and qualify the package integration |

Adding a report folder to a repository does not export an R function, attach hooks to existing functions, or establish installed resource lookup. Installed code would locate the contract with `system.file("schema", package = "amadeus")` and verify its manifest. The build would read approved, versioned upstream sources; runtime would consume the installed artifacts.

## Test the existing implementation first

Run from the review-package directory:

```bash
Rscript tools/user_test.R saved replays/user-001 user-01
```

Then prepare and provision a native case using [USER-TESTING.md](USER-TESTING.md):

```bash
Rscript tools/user_test.R prepare prism /path/to/new-prism-inputs
Rscript tools/user_test.R workflow /path/to/new-prism-inputs/workflow.json /path/to/new-prism-results user-01
```

Preparation writes request/site/configuration files and an empty source-index template. The source files/index must be populated before workflow execution. The workflow then runs native Amadeus functions and the actual schema/storage checks; it is not a replay of saved native outputs. Source acquisition is a separate explicit step, and cached acquisition history retains its declared scope.

For example, a regular gridMET user can currently run:

```r
processed <- amadeus::process_gridmet(
  path = source_directory,
  variable = "pr",
  date = c("2025-02-05", "2025-02-05")
)
values <- amadeus::calculate_gridmet(
  from = processed,
  locs = sites,
  locs_id = "site_id"
)
```

Here `source_directory` and `sites` are user-supplied objects. These calls illustrate the existing scientific interface; they do not themselves create this integration's schema instance or acceptance receipt. The current runner coordinates those operations and supplies the required request, catalog and execution context.

Passing only `values` to a validator cannot reconstruct unrecorded download/processing history. A callable exporter with complete context is part of the refactoring below, not an existing public function that can simply be called after any calculation.

## Five implementation steps

### 1. Extract a shared callable implementation

Refactor the current CLI programs into functions that take explicit arguments and return explicit results. CLI parsing and `quit()` behavior stay in the command-line layer.

| Existing component | Responsibility to reuse |
| --- | --- |
| `integration/dataset-workflow/R/run.R` | Request/source binding, native call coordination, observed events/assets and instance construction |
| `integration/dataset-workflow/R/storage.R` | Daily publication schema, semantic SQL, Parquet readback and acceptance |
| `integration/R/import_observations.R` and `reference_policy.R` | Guarded observation reuse, reference membership and declared period policies |
| `integration/R/metrics.R` and `storage_boundary.R` | Shared heat calculation SQL and derived-publication acceptance |
| Existing query scripts | Publication identity checks and guarded queries |

Replace workflow globals with an explicit per-run context. Keep small dataset interpretation functions for native names, units, physical intervals and PRISM XML binding. Avoid maintaining separate validation implementations for CLI and package use.

**Gate:** the refactored external runner reproduces values, instance meaning, lineage and accepted/rejected outcomes using the same inputs.

### 2. Package the contract and agree the opt-in interface

Build and install a pinned bundle containing catalogs, execution profiles, generated JSON Schemas, reviewed SQL rules/queries and a manifest. Preserve separate source/model, policy, code and derived-product identities. LinkML generates the supported JSON Schemas; SQL rules are explicitly maintained and tested unless a specific generation process has been implemented and qualified.

The user interface needs the familiar scientific selections plus a schema-enabled mode and publication location. Optional heat inputs remain explicit. The package constructs the request instance from actual arguments; users should not have to duplicate those selections in hand-written JSON or create routine source indexes manually.

For the first version, use one package workflow entry point that explicitly coordinates stages. Agree its name and return contract before implementation. Existing Amadeus calculation signatures and successful return behavior remain unchanged. Any new publication result/receipt interface must be documented separately.

Keep storage/validation dependencies optional where package design permits, check them when the feature is enabled, and retain ordinary Amadeus operation when it is disabled. YAML/LinkML/Python remain build tools, not end-user runtime requirements.

**Gate:** an installed package locates the complete bundle without development paths; missing or changed artifacts fail clearly. No new public function is claimed until implemented and exported.

### 3. Thread observed provenance through execution

Create a context before acquisition or source registration. It carries request/contract identity, stage events, asset identities, input/output links, warnings and status through download, processing and calculation.

Use actual native calls and arguments. Bind each calculated output to its actual processed inputs. Cached files are registered/reused sources unless a download was observed. Missing history remains explicitly unknown rather than being reconstructed as a successful event.

The relevant existing dispatchers are `R/api-download.R`, `R/api-process.R` and `R/api-calculate.R`. Wrapper and direct dataset calls need an explicit coverage decision. Start with the coordinated route; support for arbitrary independent calls requires reliable object/asset binding and tests. A direct call must not be described as integrated merely because a shared wrapper has a hook.

Preserve scientific options, warnings, errors and return visibility. Avoid global recording state, hidden namespace replacement and duplicate stage events. Additional transformations or temporal aggregation require qualified mappings before schema publication.

Exclude authentication secrets from recorded arguments while retaining the scientific selections needed for reproducibility.

**Gate:** successful, failed, cached and reused operations have accurate scope and lineage. Identical scientific arguments produce equivalent native outputs.

### 4. Invoke the shared boundary after completed calculation

The package workflow passes calculated output, request, metadata and observed context into instance construction, then invokes the shared boundary automatically.

```text
User selections + installed contract
                 ↓
Download/register → process → calculate
       observe actual operations and links
                 ↓
Instance → schema checks → staging DuckDB semantic SQL
                 ↓
Typed Parquet write/readback → persisted database verification
                 ↓
Manifest + technical acceptance receipt → guarded queries
```

Build-time artifacts define requirements; runtime checks apply them to actual data. Parquet does not execute semantic rules on its own. Reuse the existing boundary SQL rather than adding a second rule set inside the package.

Optional heat derivation follows accepted Tmax inputs and reference observations using the same metric SQL and policies. Invalid outputs do not receive technical acceptance. Define strict failure and partial ordinary/heat success explicitly; current child publication acceptance is not a cross-publication atomic transaction.

**Gate:** the installed workflow accepts/rejects the same cases, retains native units/time meaning and produces equivalent values, lineage and storage/query evidence.

### 5. Compare both routes and conduct independent user testing

Run the external and package-integrated routes with the same pinned contracts, source bytes, scientific arguments and workload.

| Area | Required evidence |
| --- | --- |
| Request/catalog binding | Same variable/site/date selection, canonical IDs, units and physical intervals |
| Native behavior | Same arguments, scientific values, classes/attributes and relevant warning/error behavior |
| Provenance | Actual source/process/calculate links, declared cache/reuse scope and failure events |
| Validation | Equivalent structural, semantic, missingness, membership, lineage and tamper outcomes |
| Storage/query | Equivalent Parquet readback, database contents and guarded values/lineage |
| Compatibility | Existing Amadeus calls remain unaffected with integration disabled; enabled behavior is documented |
| Efficiency | Controlled stage timing, memory and I/O measurements with correctness held constant |
| User experience | A participating user completes the documented route and reports any assistance required |

Start with small gridMET daily point cases, extend to its 16 supported daily variables, then repeat for PRISM's seven daily variables. Include optional heat and legitimate/invalid input cases. Other catalog products and spatial/temporal methods need their own qualification.

**Gate:** exact-release test receipts, parity/rejection results, scientific/policy review and independent-user evidence support adoption. Maintainer tests alone do not establish independent testing or scientific approval.

## Evidence visible to the user

The installed workflow should provide the same inspectable outputs as the tested boundary:

- Resolved request and pinned contract/catalog identity.
- `schema-instance.json` with observations, events and assets.
- Named validation outcomes and a clear failure reason when rejected.
- Typed Parquet and database outputs for accepted publications.
- Manifest, database receipt and technical acceptance receipt.
- Guarded values/lineage queries and optional heat results.

The testing helper adds diagnostic reports and expected rejection demonstrations on isolated copies. Those are test activities, not extra production calculations or automatic scientific approval.

## Decisions needed before package implementation

Agree the initial public entry point/return contract, supported native routes, installed contract location/version policy, recording scope, strict publication behavior and dependency ownership. Preserve the current qualified package as the comparison baseline. The next implementation milestone is callable shared R functions plus one scoped package workflow, followed by parity testing.
