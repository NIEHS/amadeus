# Shared temperature-metrics schema integration: gridMET and PRISM

Prepared 10 December 2026 for review on NIEHS/amadeus, branch `gridmet-catalog-schema-integration-review`. This is one shared implementation with separate dataset adapters and evidence. Scientific, catalog/model and production approvals remain pending.

## Start here

1. [Changes since the verified pushed metrics baseline](CHANGE-SUMMARY.md).
2. [End-to-end workflow and four validation checkpoints](integration/docs/WORKFLOW-AND-VALIDATION.md).
3. [Results, evidence and limitations](integration/docs/RESULTS-AND-LIMITATIONS.md).
4. [Script and adapter inventory](integration/docs/SCRIPTS-AND-ADAPTERS.csv).
5. [Replay instructions](integration/docs/REPLAY.md) and [manual push instructions](PUSH-MANUALLY.md).

## What is shared

`integration/` contains the five substantive LinkML modules plus their entry point, generated request/publication contracts, scientific profiles, shared metric SQL, provenance utilities, Parquet/storage-boundary enforcement and guarded queries. `R/adapters/gridmet.R` and `R/adapters/prism.R` handle source-specific behavior. Ordinary Amadeus scientific functions and arguments are unchanged. AI is not a runtime dependency.

Historical-average reference years are user-selectable through paired, inclusive start/end YEAR fields. Omitting both uses 1991–2020. Percentiles independently retain the proposed 1991–2020 ±15-day distribution, type-7 P90/P95 and inclusive >= comparison. This is not an automatic rolling baseline.

## Evidence organization

| Folder | Meaning |
|---|---|
| `evidence/gridmet/average-1991-2020/` | Current shared-runtime default-average run. |
| `evidence/gridmet/average-2001-2020/` | Fresh custom-average run on that identical runtime. |
| `evidence/gridmet/audit/` | Exact reference selection, arithmetic, source identity and unchanged percentile/selected-year comparisons. |
| `evidence/gridmet/qualification/` | Default/custom rejection, quantile, context and publication-guard tests. |
| `evidence/prism/average-1991-2020/` | Explicit 30-year average with all three metrics. |
| `evidence/prism/average-2001-2020/` | Explicit 20-year average with the same percentile distribution. |
| `evidence/prism/audit/` and `qualification/` | Full-reference, arithmetic, conversion, interval and rejection evidence. |
| `evidence/shared/` | Rule traceability, observed environment, reference-policy tests and measured resources. |

The period folders are test cases, not separate implementations. Both datasets have 1,864 observations, four comparison results and four percentile results per all-metric run. Each site's percentile reference has 930 dates across 30 years. Full reference coverage does not mean every day in all 30 years was acquired or every grid cell was validated.

These are selected read-only evidence snapshots. Original databases, raw grids and some daily artifacts are omitted. Original acceptance snapshots/manifests retain their complete-run identities; they do not certify this reduced folder as a complete queryable publication. Use the replay guide to create a new complete publication. The packet verifier checks the retained files against both original publication manifests and this review manifest.

## Verify before sharing

```bash
python3 tools/verify_review.py
```

The verifier needs only Python's standard library; it is a maintainer utility, not a user workflow dependency. `.gitattributes` preserves the bytes of fingerprinted artifacts across Git checkouts. Captured logs and the pinned producer schema retain their original formatting.

`BUILD-RECORD.json` identifies the source review packets and frozen runtime digest. Previous accepted publications and review packets were preserved. No staging, commit or push was performed in preparing this package; existing staging was preserved. The earlier pushed implementation remains the comparison baseline. This review addition does not install code into the Amadeus package namespace.
