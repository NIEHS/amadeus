<<<<<<< HEAD
# Validate and synchronize schema-repository catalogs

This independent workflow retrieves committed JSON artifacts from
`NIEHS/amadeus_schema:validated_global_dataset_catalogs`, strictly validates the
complete catalog set, and publishes it under Amadeus `inst/schema-catalog/`.
The source is **the schema repository's `build/catalog/`**, never Amadeus's
authoring catalogs or a directory beside this workflow.

The existing `workflows/catalog/` authoring lifecycle and `inst/catalog/` runtime
snapshot remain unchanged. This workflow consumes a schema build; it does not
generate catalogs or substitute Amadeus authoring data for unpublished source
changes. R consumers can explicitly select the new snapshot using the existing
`load_catalog(catalog_dir=..., dataset=...)` interface.

## Components and execution

| File | Responsibility |
| --- | --- |
| `.github/workflows/catalog-sync.yaml` | Destination Actions orchestration, source checkout, tests, validation, diagnostics, serialized publication |
| `sync.py` | Strict JSON and schema validation, artifact provenance, receipts, atomic directory publication |
| `plan.py` | Trusted event policy; source PRs and historical refs are validation only |
| `commit.py` | Verify the bundle again and update only its Git subtree using a temporary index and a normal push |
| `source-notifier.yaml` | Deployment copy of the notifier installed in the separate source repository |
| `tests/test_sync.py` | Validation, mutation, publication, and dispatch contract tests |

Orchestration uses native GitHub Actions YAML. Python retains the existing
toolchain's JSON Schema validator and performs byte verification and atomic
publication. No R processing functions, provider adapters, or package
dependencies change. Python 3.12 and the pinned packages in `requirements.txt`
are required; Git must be available.

1. Determine the source ref from the event. Check out the separate source
   repository with only `build/catalog/` populated.
2. Verify repository identity, source commit, the complete JSON inventory, and
   each artifact's equality to its committed Git blob. Reject symlinks and
   uncommitted or extra JSON artifacts.
3. Parse the exact `build/catalog/amadeus_schema.schema.json`, rejecting malformed
   UTF-8, duplicate keys, and nonfinite numbers. Validate it against the bundled
   meta-schema selected by its declared `$schema`. Reject unknown dialects,
   unresolved references, external schema references, and unsupported formats.
4. Parse every dataset and global catalog recursively, using the same strict
   rules. Validate each directly against that schema with format checks. Require
   every `schema_version` string to equal the schema's root `version` exactly.
5. Preserve the original schema and catalog bytes. Generate a manifest of catalog
   paths, sizes, and hashes, plus a report. Both receipts record the identical
   schema SHA-256, source commit, validator hash, and execution versions.
6. Write and verify a private staging directory under `inst/`, then atomically
   publish the whole directory. Removed or renamed source files disappear from
   the managed destination. Validation or staging failure leaves the previous
   publication intact. Identical artifacts and execution versions produce a
   no-op.
7. For publication events, a separate job obtains the publication lock, retrieves
   the **latest** configured source branch again, and repeats full validation.
   This avoids replaying an older queued event over a newer source snapshot.
   A temporary Git index stages only `inst/schema-catalog/`; each staged blob is
   checked again before a non-forced push to Amadeus's default branch. Concurrent
   destination changes are retried against the latest destination commit.

## Published structure

```text
inst/schema-catalog/
  global_dataset_catalogs/        # original dataset/global JSON names
  validated_catalog_handles/     # any source catalog JSON here also validated
  amadeus_schema.schema.json      # exact source schema bytes
  catalog_validation_manifest.json
  catalog_validation_report.json
```

The current source has 27 catalog JSON files: 25 under
`global_dataset_catalogs/` and two under `validated_catalog_handles/`.
Membership is discovered rather than hard-coded. YAML and RDS are not imported.
Three upstream root receipts (`catalog_build_manifest.json`,
`catalog_validation.json`, and `metadata_gap_report.json`) are excluded: they are
reports, not catalogs, and their PASS status is never trusted.

Every other JSON file is a catalog and must validate. An additional JSON Schema
fails with an explicit routing-contract error. The current contract uses one
self-contained schema for the entire set. To rename that artifact deliberately,
update the workflow's `--schema-file` argument; the CLI supports that option and
preserves the chosen filename. Multiple schema dialects or external schema
dependencies require an explicit future contract, rather than silent fallback.

For an installed package, pass
`system.file("schema-catalog", "global_dataset_catalogs", package="amadeus")`
as `catalog_dir`. The existing reader's default `inst/catalog/` selection is
unchanged. JSON/schema validity does not establish scientific completeness,
resolvable external vocabulary URLs, working data downloads, or decoder support.

## GitHub Actions feasibility

Amadeus can fetch the catalog branch directly. The destination workflow sets
`actions/checkout` to repository `NIEHS/amadeus_schema` and ref
`validated_global_dataset_catalogs`, with a sparse checkout of `build/catalog/`.
The catalog JSON and schema stay on the catalog branch.
[Checkout inputs](https://github.com/actions/checkout#usage)

The notifier can run on a push to `validated_global_dataset_catalogs` when
`.github/workflows/notify-amadeus-catalogs.yaml` is committed on that branch.
GitHub discovers workflows only under `.github/workflows/`, so placing the
notifier beside the catalog files is unsupported. For the configured manual
trigger, keep the same notifier on schema `main` and select
`validated_global_dataset_catalogs` when running it. For `pull_request_target`
the PR base is the catalog branch, so its copy supplies the trusted workflow.
The receiving `repository_dispatch` workflow must be on Amadeus `main`.
[GitHub workflow discovery](https://docs.github.com/en/actions/concepts/workflows-and-actions/workflows)
and [event rules](https://docs.github.com/en/actions/reference/workflows-and-actions/events-that-trigger-workflows).

## Configure and deploy

Destination pushes and PRs affecting this workflow or its helper directory run
validation. A destination push can publish when it targets `main`. Manual runs
default to validation only; set `publish=true` on the default branch to publish
the latest configured source branch. Historical source refs are validation only.

In `amadeus_schema`, a push to `validated_global_dataset_catalogs` that adds,
updates, removes, or renames files under either of these repository-relative
paths triggers the notifier:

- `build/catalog/dataset/**`
- `build/catalog/global_dataset_catalogs/**`

The existing `build/catalog/**` filter covers both trees, including nested
files. Keep that filter so edits to the shared schema and other catalog
directories also trigger synchronization. Changes to `scripts/validate*.py`
and the notifier itself also match their own filters.

The notifier sends a `repository_dispatch` event of type
`schema-catalogs-changed` to `NIEHS/amadeus`. The receiver validates the latest
catalog branch and publishes the complete JSON snapshot on Amadeus `main`.
It preserves relative paths, mapping the two source directories to
`inst/schema-catalog/dataset/` and `inst/schema-catalog/global_dataset_catalogs/`
when they contain catalog JSON. Validation failures leave the previous snapshot
in place. Source PR events dispatch the immutable PR head SHA for validation
only. The notifier uses trusted inline code and never checks out or executes
source PR code. PR dispatch results appear in Amadeus Actions.

1. Optionally set destination variables `CATALOG_SOURCE_REPOSITORY` and
   `CATALOG_SOURCE_BRANCH`; defaults are `NIEHS/amadeus_schema` and
   `validated_global_dataset_catalogs`. A changed repository also requires
   installing/configuring its notifier. Private source repositories require an
   appropriately scoped checkout credential; the present source is public.
2. Confirm that Amadeus repository rules permit its publication job's
   `GITHUB_TOKEN` to update `main`. The job requests `contents: write` and
   reports a rejected push if branch rules prevent the update.
3. In schema repository **Settings → Secrets and variables → Actions**, create
   `AMADEUS_CATALOG_DISPATCH_TOKEN` as a repository secret. Use an
   organization-approved fine-grained token scoped to `NIEHS/amadeus` with
   **Contents: write**. [Dispatch API permissions](https://docs.github.com/en/rest/repos/repos#create-a-repository-dispatch-event)
4. In **amadeus**, add or update `.github/workflows/catalog-sync.yaml` with the
   `repository_dispatch` trigger for `schema-catalogs-changed` and include the
   required helpers and tests under `workflows/catalog-sync/`. From the
   Amadeus review branch, stage the workflow, helpers, and documentation with
   these commands.

   ```sh
   git add -- .github/workflows/catalog-sync.yaml \
     workflows/catalog-sync/{sync.py,plan.py,commit.py,requirements.txt} \
     workflows/catalog-sync/{tests/test_sync.py,.gitignore,source-notifier.yaml} \
     workflows/catalog-sync/README_workflow_integration.md
   git diff --cached --name-status
   git diff --cached --check
   ```

   Review the staged diff, commit, push the review branch, and merge it into
   `main`. The merge can publish the first `inst/schema-catalog/` snapshot.
5. In **amadeus_schema**, after the Amadeus workflow is on `main`, add or update
   the notifier using the same contents as
   `amadeus/workflows/catalog-sync/source-notifier.yaml` for
   `amadeus_schema/.github/workflows/notify-amadeus-catalogs.yaml`. From the
   separate schema repository root, stage
   `git add -- .github/workflows/notify-amadeus-catalogs.yaml`. Review, commit,
   and push through the schema repository's review process, first to `main`
   for manual activation, then to `validated_global_dataset_catalogs` for push
   and PR events. Keep `PUBLICATION_BRANCH` and both branch filters aligned.
   Commit catalog updates under either of the two source directories on the
   catalog branch. Installing the notifier there also matches its push path
   filter.

Published `inst/` files are outside destination path filters, preventing recursion.
GitHub also suppresses ordinary push events produced using `GITHUB_TOKEN`.
If a producer workflow pushes with its `GITHUB_TOKEN`, have that workflow
explicitly invoke the schema notifier via `workflow_dispatch` on
`validated_global_dataset_catalogs` after a successful push. Give the producer
job `actions: write`, expose its token as `GH_TOKEN` for the dispatch step, and
run `gh workflow run notify-amadeus-catalogs.yaml --repo NIEHS/amadeus_schema --ref validated_global_dataset_catalogs`.
An approved push credential that triggers ordinary workflow events also works.
[GitHub token behavior](https://docs.github.com/en/actions/concepts/security/github_token)
and [workflow dispatch permissions](https://docs.github.com/en/rest/actions/workflows#create-a-workflow-dispatch-event).

## Verify on GitHub

1. In Amadeus **Actions → Validate and synchronize schema-repository catalogs**,
   run on `main` with `source_ref` empty and `publish` off. Download the
   `schema-catalog-candidate-*` artifact and confirm its manifest lists the
   catalogs and identifies the expected schema repository and source commit.
2. To verify the automatic trigger, push or merge a reviewed, schema-valid JSON
   change in each source directory to `validated_global_dataset_catalogs`. Use
   separate pushes to verify each path independently. Confirm that schema
   **Actions → Notify Amadeus of catalog artifact changes** records a push run,
   and Amadeus **Actions → Validate and synchronize schema-repository catalogs**
   records a `repository_dispatch` run with successful **validate** and
   **publish** jobs. To retry dispatch without editing a catalog, run the schema
   notifier manually on `validated_global_dataset_catalogs`.
3. In the Amadeus publication artifact, read `catalog-sync-git.json` for the
   destination commit and `catalog_validation_manifest.json` for the source
   commit and SHA-256 hashes. Inspect that destination commit's
   `inst/schema-catalog/` on `main` and compare the published schema and
   catalog hashes with their `build/catalog/` paths at the recorded source
   commit. If the Git receipt reports `changed: false`, the recorded destination
   commit already contains the verified bundle.
4. To test rejection, open a source PR against the catalog branch with a
   schema-invalid JSON file. Confirm that the destination run validates the PR
   head SHA, reports the offending file, and skips publication. Close the test
   PR without merging.

## Local verification and troubleshooting

Use a fresh, separate checkout of the canonical schema repository; local authoring
changes are intentionally rejected. Run from the Amadeus repository root:

```sh
python -m pip install -r workflows/catalog-sync/requirements.txt
git clone --depth 1 --branch validated_global_dataset_catalogs \
  https://github.com/NIEHS/amadeus_schema.git /tmp/amadeus-schema-source
python workflows/catalog-sync/sync.py \
  --source-checkout /tmp/amadeus-schema-source \
  --amadeus-checkout . \
  --diagnostics workflows/catalog-sync/runs/local-validation.json
python -m unittest discover -s workflows/catalog-sync/tests -v
python -m unittest discover -s workflows/catalog/tests -v
```

The local sync command publishes files locally after validation; it does not
commit or push. `commit.py` is reserved for authorized CI publication. Its tests
push only to disposable local bare repositories.

On failure, the CLI exits nonzero with artifact paths and expected/observed
details. Diagnostics remain outside `inst/`; a failed schema's exact bytes and
hash are retained when available. Actions uploads these receipts on failure.
Inspect the validation receipt for JSON paths, duplicate keys, schema/version
errors, dirty-source mismatches, or unsupported references. Inspect Git receipts
for token permission or branch-protection failures. Fix the source and rerun the
complete set; never repair files directly in the published directory.

Atomic directory exchange is supported on Linux and macOS, on a single
filesystem. Unsupported platforms/filesystems fail without replacing an existing
snapshot.

On 2026-12-01, a fresh sparse checkout of the public catalog branch at
`7b36fabfe51270ddede2e5006ba9797eed9491c5` supplied 27 catalogs.
The sync and publication scripts pushed 30 JSON files into
`inst/schema-catalog/` on a disposable local Git remote. The committed schema
and catalog bytes matched the source, and a repeat run produced no changes.
All 27 sync tests and 18 existing catalog workflow tests passed.

Live GitHub dispatch, hosted Linux execution, and publication to
`NIEHS/amadeus` remain pending deployment and secret configuration.
=======
# Synchronize published catalogs into Amadeus

The Amadeus workflow copies files from the committed `build/catalog/` directory
on the schema repository's publication branch. Catalog validation belongs to
the upstream publishing process. The workflow uses Git and the standard shell
tools on the Actions runner.

## Files to push

All paths below are relative to the root of the repository named in the heading.

### `NIEHS/amadeus` → `main`

| Path | Change | Purpose |
| --- | --- | --- |
| `.github/workflows/catalog-sync.yaml` | Update | Receives upstream notifications, retrieves the published build, and commits the copied files under `inst/schema-catalog/`. |
| `workflows/catalog-sync/README_workflow_integration.md` | Update | Documents deployment and operation of the sync. |
| `workflows/catalog-sync/sync.py` | Delete | Former JSON validation and copy helper. The workflow now copies the upstream files directly. |
| `workflows/catalog-sync/plan.py` | Delete | Former event and branch policy helper. The workflow now filters events itself. |
| `workflows/catalog-sync/commit.py` | Delete | Former Git publication helper. The workflow now commits and pushes directly. |
| `workflows/catalog-sync/requirements.txt` | Delete | Python dependencies for the former validator and its tests. |
| `workflows/catalog-sync/tests/test_sync.py` | Delete | Tests for the retired Python helpers. |

Push these updates and deletions together. The sync workflow creates and commits
`inst/schema-catalog/` on its first successful run. Keep `inst/catalog/` local.

### `NIEHS/amadeus_schema` → `validated_global_dataset_catalogs`

| Path | When to push | Purpose |
| --- | --- | --- |
| `build/catalog/amadeus_schema.schema.json` | With the initial validated build and whenever the schema changes | Provides the schema that ships with the catalog snapshot. |
| `build/catalog/global_dataset_catalogs/*.json` | With the initial validated build and whenever the catalogs change | Provides the assembled `global_catalog.json` and the full per-dataset catalogs. Include deletions and renames in the same upstream update. |
| `build/catalog/validated_catalog_handles/*.json` | When publishing or updating the companion catalog JSON | Provides the companion global catalog and the GOES discovery projection in the current build. |
| `.github/workflows/notify-amadeus-catalogs.yaml` | When enabling automatic sync or updating the notifier | Sends `schema-catalogs-changed` to Amadeus when the publication branch changes. |

Make sure the validated build is on the schema publication branch before the
first Amadeus run. Deploy the Amadeus workflow to `main` before relying on
notifications. If enabling automatic sync, copy the template from the Amadeus
checkout into the schema checkout at the path above.
[Notifier template](source-notifier.yaml)

## Source and destination

| Setting | Default |
| --- | --- |
| `CATALOG_SOURCE_REPOSITORY` | `NIEHS/amadeus_schema` |
| `CATALOG_SOURCE_BRANCH` | `validated_global_dataset_catalogs` |
| Amadeus publication branch | The repository's default branch, `main` on `NIEHS/amadeus` |
| Managed package directory | `inst/schema-catalog/` |

Set the first two values as Actions repository variables to override the
defaults. The configured source branch must contain the already-validated
catalog build. The workflow copies the committed JSON files byte for byte and
preserves their paths relative to `build/catalog/`. This includes
`amadeus_schema.schema.json`, the full global and dataset catalogs, and any
published discovery projections. YAML, RDS, and the upstream root reports
`catalog_build_manifest.json`, `catalog_validation.json`, and
`metadata_gap_report.json` stay upstream.

The first sync creates `inst/schema-catalog/`. Later syncs replace its contents
so upstream removals and renames are reflected and prior sync-generated
validation receipts are removed. An identical snapshot produces no commit.
Sync commits record the source repository and commit in the message and stage
only `inst/schema-catalog/`. Publication is serialized and uses ordinary Git
pushes, with retries against the latest Amadeus default branch if a push fails.

## Run and configure the workflow

- For a manual sync, choose **Synchronize published schema-repository catalogs**
  in Amadeus Actions and run it on the default branch. This publishes the latest
  configured upstream snapshot.
- For automatic sync, configure `AMADEUS_CATALOG_DISPATCH_TOKEN` in the schema
  repository with Contents write access to the intended Amadeus repository.
  The receiver accepts `schema-catalogs-changed` notifications for pushes to the
  configured source repository and branch. The source checkout always follows
  that branch.
- A change to the sync workflow itself on the Amadeus default branch also
  triggers publication. Pull requests and source PR notifications do not publish.

Amadeus repository rules must allow the workflow's `GITHUB_TOKEN` to push to
the default branch. If a push is rejected, check the publication step in the
Actions run for the Git error. For the first successful run, verify that its
commit adds `inst/schema-catalog/` and records the expected source revision.
>>>>>>> dd2285d0 (workflow-sync to automate catalog validation and popuate inst)
