# Push the selected review package to NIEHS/amadeus

The selected branch name is `gridmet-catalog-schema-integration-review`.
The package belongs under `reports/schema-integration/gridmet-schema-integration-review/`.

Use a clean clone to keep pre-existing staged pilot files separate. These commands
are manual instructions; preparing this document does not commit, push or create a PR.
Choose an unused clone destination.

```bash
git clone git@github.com:NIEHS/amadeus.git "$HOME/amadeus-gridmet-schema-review"
cd "$HOME/amadeus-gridmet-schema-review"
git switch -c gridmet-catalog-schema-integration-review
mkdir -p reports/schema-integration
cp -R /ddn/gs1/home/gemechunb/amadeus_schema/reports/schema-integration/gridmet-schema-integration-review reports/schema-integration/
python3 reports/schema-integration/gridmet-schema-integration-review/verify_review.py
git add -- reports/schema-integration/gridmet-schema-integration-review
git diff --cached --stat
git diff --cached --name-only
```

Confirm that every staged path belongs to this review package. Then, if satisfied:

```bash
git commit -m "Document gridMET catalog and end-to-end schema integration"
git push -u origin gridmet-catalog-schema-integration-review
git ls-remote --heads origin gridmet-catalog-schema-integration-review
```

This is a documentation-and-evidence review branch, not a complete runnable pilot
release. The source catalog/model remains attributed to NIEHS/amadeus_schema in
the scientific references; NIEHS/amadeus is the destination for this review branch.
