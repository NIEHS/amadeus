# Metrics update: review before manual push

Target: `NIEHS/amadeus`, branch `gridmet-catalog-schema-integration-review`. No commit or push is performed automatically.

1. Compare your checkout HEAD to the verified base in `../evidence/BRANCH-QUALIFICATION.json`. A changed base requires renewed compatibility review.
2. Read README.md, CHANGE-SUMMARY.md and the rule/evidence inventory. This is a scoped optional cached Tmax integration, not general dataset/backend qualification.
3. Review the pending decisions in profiles/HUMAN-REVIEW.csv: scientific interpretation, native units, temporal support, reference membership, quantile method, missingness and acceptance policies. Record actual human decisions and adopt governed schema/profile/method/rule versions.
4. Inspect the fresh branch-specific evidence. Confirm ordinary-source parity, derived arithmetic, lineage, positive/negative rules, request failures and publication guards. Passing tests establish only their stated coverage.
5. Retain full run publications and the required external annual caches in durable storage; selected evidence here cannot be used as a complete saved-query publication.
6. Review producer adoption of the additive derived capability definitions. Native producer gridmet.json is unchanged; user metadata selections cannot silently alter scientific profiles.
7. Copy/stage only this metrics folder. Leave the existing catalog review, package code, all previous pilot material and unrelated staged files untouched. Inspect the staged path list before manually committing/pushing.

Scientific, model and production approvals remain pending. `technical_accepted=true` describes only the specific implemented checks. No automatic reviewer signature, provenance truth guarantee, clinical claim or runtime/memory improvement is implied.

The context manifest states that the candidate uses a newly created scoped catalog bridge. Legacy context completeness field names apply to that current context only. No historical events are reconstructed, and no previous pilot publication is included.

Before production, agree supported package/system combinations and qualify broader dates/sites, interruption recovery, concurrency, storage policies and full-workflow performance. Byte hashing and whole-data checks involve real I/O. Parquet typing cannot replace scientific/relational validation.
