# Synchronize published catalogs into Amadeus

The Amadeus workflow copies files from the committed `build/catalog/` directory
on the schema repository's publication branch. Before copying, it checks the
GitHub Actions API for a successful upstream validation of the exact commit
it checked out. The schema repository performs JSON and schema validation.

## Files to push

All paths below are relative to the root of the repository named in the heading.

### `NIEHS/amadeus` → `main`

| Path | Change | Purpose |
| --- | --- | --- |
| `.github/workflows/catalog-sync.yaml` | Update | Checks upstream validation, retrieves the published build, and commits the copied files under `inst/extdata/catalog/`. |
| `workflows/catalog-sync/source-notifier.yaml` | Update | Template for notifying Amadeus after successful publication-branch validation. |
| `workflows/catalog-sync/README_workflow_integration.md` | Update | Documents deployment and operation of the sync. |

The sync workflow creates and commits `inst/extdata/catalog/` on its first
successful run.

### `NIEHS/amadeus_schema` → `validated_global_dataset_catalogs`

| Path | When to push | Purpose |
| --- | --- | --- |
| `build/catalog/amadeus_schema.schema.json` | With the initial validated build and whenever the schema changes | Provides the schema that ships with the catalog snapshot. |
| `build/catalog/global_dataset_catalogs/*.json` | With the initial validated build and whenever the catalogs change | Provides the assembled `global_catalog.json` and the full per-dataset catalogs. Include deletions and renames in the same upstream update. |
| `build/catalog/validated_catalog_handles/global_catalog.json` | Keep in sync with the full global catalog | Required by upstream validation. The handles directory stays in the schema repository. |

## Upstream validation and notifications

1. Deploy `.github/workflows/validate-published-catalogs.yaml` in the schema
   repository with the workflow name **Validate published catalogs**. It must
   validate the committed `build/catalog/` JSON against the committed schema
   on every publication-branch push and on manual retries. Run the validator
   on PRs targeting that branch as a required check and protect the branch
   from bypasses. PR validation results appear in the schema repository.
2. Install the [notifier template](source-notifier.yaml) at
   `.github/workflows/notify-amadeus-catalogs.yaml` on the schema repository's
   default branch so it can receive validation completion events. Install
   it on the publication branch too if you use manual notification retries.
3. Deploy the receiver to the Amadeus default branch. Publication requires a
   successful upstream `push` or `workflow_dispatch` validation run for the
   current source commit. Until that run exists, publication fails before
   staging the snapshot. The current source repository is public and Amadeus
   uses the public Actions API to look up the run.

## Source and destination

| Setting | Default |
| --- | --- |
| `CATALOG_SOURCE_REPOSITORY` | `NIEHS/amadeus_schema` |
| `CATALOG_SOURCE_BRANCH` | `validated_global_dataset_catalogs` |
| Amadeus publication branch | The repository's default branch, `main` on `NIEHS/amadeus` |
| Managed package directory | `inst/extdata/catalog/` |

Set the first two values as Actions repository variables to override the
defaults. The configured source branch must contain the already-validated
catalog build. The workflow copies `build/catalog/amadeus_schema.schema.json`
and the JSON files directly under `build/catalog/global_dataset_catalogs/`
byte for byte into `inst/extdata/catalog/`. For example, the global catalog
is installed as `extdata/catalog/global_catalog.json`. Duplicate filenames
stop publication before the package directory is replaced.
The `validated_catalog_handles/` directory, YAML, RDS, and the root reports
`catalog_build_manifest.json`, `catalog_validation.json`, and
`metadata_gap_report.json` stay upstream.

The first sync creates `inst/extdata/catalog/`. Later syncs replace its contents
so upstream removals and renames are reflected and prior sync-generated
validation receipts are removed. An identical snapshot produces no commit.
Sync commits record the source repository and commit in the message and stage
only `inst/extdata/catalog/`. Publication is serialized and uses ordinary Git
pushes, with retries against the latest Amadeus default branch if a push fails.

## Run and configure the workflow

- For a manual sync, choose **Synchronize published schema-repository catalogs**
  in Amadeus Actions, select the default branch, and check **publish**. Leave
  it unchecked to skip publication.
- For automatic sync, configure `AMADEUS_CATALOG_DISPATCH_TOKEN` in the schema
  repository with Contents write access to the intended Amadeus repository.
  The notifier sends `schema-catalogs-changed` after successful validation of
  the schema publication branch. Amadeus checks out the latest branch commit
  and looks up validation for that commit. If the branch advances to a commit
  still awaiting validation, its successful validation sends a new notification.
- A change to the sync workflow itself on the Amadeus default branch also
  triggers a sync attempt. Source PR checks run in the schema repository.

Amadeus repository rules must allow the workflow's `GITHUB_TOKEN` to push to
the default branch. If a push is rejected, check the publication step in the
Actions run for the Git error. For the first successful run, verify that its
commit adds `inst/extdata/catalog/` and records the expected source revision.
