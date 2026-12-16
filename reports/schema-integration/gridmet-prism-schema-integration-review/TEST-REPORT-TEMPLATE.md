# Workflow test report

Copy this template into a separate results directory. Keep local requests, caches and generated outputs outside the fingerprinted implementation inputs.

`tools/user_test.R` automatically creates stage/checkpoint/rejection results, package/environment information, logs and a receipt. Attach those outputs and complete the human assessment below. Automated output does not establish tester independence or scientific approval.

The compact `user-test-report.tar.gz` collects selected diagnostics. Review its contents before sharing; attach additional request/result evidence only when needed.

## Execution identity

| Item | Recorded value |
| --- | --- |
| Test date and tester identifier | |
| Operating system / platform | |
| Repository commit | |
| Amadeus version and installation path, if used | |
| R version and relevant package versions | |
| Runtime contract identity | |
| Dataset / variables / sites / dates | |
| Mode: saved replay, fresh native execution or fresh heat derivation | |
| Source mode: new acquisition, verified cached files or accepted-observation reuse | |
| Command and working directory | |
| Request/configuration file locations and hashes | |
| Source-index location/hash, if used | |
| Heat reference years, prior year and profile, if used | |
| Output directory | |

## Checkpoint outcomes

Use `passed`, `failed`, `reused evidence` or `not exercised`. A saved replay reuses build/native-execution evidence; it does not establish a new catalog build or native calculation.

| Checkpoint | Status | Evidence location / explanation |
| --- | --- | --- |
| Build/pin: catalog/model/generated contract identity | | |
| Request/source binding and native execution | | |
| Post-calculation schema/SQL/Parquet/database acceptance | | |
| Publication integrity and guarded queries | | |

## Results and artifacts

| Item | Outcome / file location |
| --- | --- |
| Final console message and exit status | |
| Replay or workflow receipt | |
| Expected / observed ordinary record count | |
| Expected / observed comparison and percentile counts | |
| Rule failures or unexpected missing values | |
| Acceptance, validation and database receipts | |
| Values and lineage query outputs | |
| Complete error/log location, if unsuccessful | |
| Diagnostic archive location and contents reviewed before sharing? | |
| Artifacts not created because execution stopped | |
| Additional steps or undocumented dependencies | |
| Completed from README and Quick Start without assistance? If no, record the point of uncertainty and help required | |
| Elapsed time / memory, only if actually measured and method recorded | |

## Assessment

- Were the documented commands sufficient?
- Did the outputs match the stated execution mode and expected counts?
- Was request-to-result and source/event lineage understandable?
- Which issues require reproduction or a scientific decision?

Attach the relevant receipts and logs. Preserve exact private source paths when needed for diagnostics; remove credentials and sensitive information before sharing. A technical pass does not constitute scientific or production approval.
