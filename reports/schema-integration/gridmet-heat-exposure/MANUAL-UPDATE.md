# Apply only the metrics addition

Target: NIEHS/amadeus branch `gridmet-catalog-schema-integration-review`.

The tested base commit will be recorded in `evidence/BRANCH-QUALIFICATION.json`. Before applying, compare your checkout HEAD and working-tree status. If the remote branch changes, repeat qualification on the new base.

From your intended Amadeus checkout, copy only this `gridmet-heat-exposure` folder into `reports/schema-integration/`. Preserve the existing catalog review and all unrelated files. Review this folder before staging anything.

```bash
git switch gridmet-catalog-schema-integration-review
git status --short
git add -- reports/schema-integration/gridmet-heat-exposure
git diff --cached --name-only
git diff --cached --stat
```

Every staged path for this update should start with `reports/schema-integration/gridmet-heat-exposure/`. If unrelated files were already staged, stop and separate them before committing. Never commit the schema workspace's previously staged pilot material.

After review, manually commit and push the selected update. No automatic staging, commit or push is performed. This is a technical review update; human scientific/model/production approvals remain pending.
