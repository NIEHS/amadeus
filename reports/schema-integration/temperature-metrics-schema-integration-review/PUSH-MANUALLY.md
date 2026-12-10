# Manual review push to NIEHS/amadeus

This adds the combined candidate/evidence folder to the existing branch. The older pushed bundle remains the comparison baseline. It does not replace the package's R implementation or automatically install the candidate into ordinary Amadeus functions.

Use a fresh clone so unrelated staging in the schema workspace is untouched. These commands assume this review folder is available on the same host. If the clone destination exists, choose a new directory rather than deleting work.

```bash
git clone --single-branch --branch gridmet-catalog-schema-integration-review git@github.com:NIEHS/amadeus.git "$HOME/amadeus-temperature-metrics-review"
cd "$HOME/amadeus-temperature-metrics-review"
git remote get-url origin
git status --short
```

Copy the one combined package. Copying refuses an existing destination; compare an existing package before updating it.

```bash
python3 - <<'PY'
from pathlib import Path
import shutil
source = Path('/ddn/gs1/home/gemechunb/amadeus_schema/reports/schema-integration/temperature-metrics-schema-integration-review')
destination = Path('reports/schema-integration/temperature-metrics-schema-integration-review')
shutil.copytree(source, destination)
print('Copied:', destination)
PY

python3 reports/schema-integration/temperature-metrics-schema-integration-review/tools/verify_review.py
git add -- reports/schema-integration/temperature-metrics-schema-integration-review
python3 reports/schema-integration/temperature-metrics-schema-integration-review/tools/verify_review.py --staged
git diff --cached --check
git diff --cached --stat
git diff --cached --name-status
```

The package's `.gitattributes` preserves exact evidence bytes. Do not normalize captured CSVs/logs or edit schema/receipt snapshots to satisfy formatting preferences. The staged verifier detects line-ending or filter transformations. If a verification fails, stop and inspect the named file before committing.

After reviewing the staged scope, commit and push manually:

```bash
git commit -m "Add shared gridMET and PRISM temperature metrics review"
git push origin gridmet-catalog-schema-integration-review
```

Do not apply older consolidation/configurable-baseline patches over this package. This folder contains the combined tested implementation. Do not stage the raw acquisition cache, complete local run directories or unrelated schema/pilot files.

Before adopting the code against a different Amadeus version or an advanced branch implementation, replay the agreed suite on that intended version. Publishing historical review evidence does not by itself qualify different native code.

## Message to share after pushing

The branch now includes a combined temperature-metrics schema review for gridMET and PRISM. It consolidates the heat definitions into the shared Amadeus model, supports user-selected historical-average years, and reuses the same metric SQL and storage-boundary enforcement across both datasets. Current default/custom-period runs demonstrate exact reference selection, preserved native units and physical intervals, recorded provenance, Parquet readback, database acceptance and guarded queries. Ordinary Amadeus scientific functions remain unchanged. Scientific/catalog approvals and broader operational qualification remain pending; AI is not a runtime dependency.

Start at `reports/schema-integration/temperature-metrics-schema-integration-review/README.md`.
