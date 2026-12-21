# What this update adds

| Aspect | Previous temperature-metrics review | This review update |
| --- | --- | --- |
| Main demonstration | Shared heat definitions and Tmax evidence | Ordinary dataset observations first; optional heat exposure extension |
| Catalog source | gridMET producer catalog and earlier PRISM Tmax proposal | Both unmodified producer catalogs from one pinned matching bundle |
| Native daily coverage here | Tmax-centered comparisons | 16 gridMET variables and seven daily PRISM variables |
| Dataset reuse | Heat definitions, algorithms and storage rules | Ordinary model/runner/boundary/query plus shared heat framework; explicit native interpretation per dataset |
| Contract boundary | Heat publication contract | Ordinary publication contract linked to the heat contract; 70 combined pinned files |
| Stored observations | Temperature observations and references | General daily observations in native units, plus linked temperature/reference derivations |
| Rules | Heat JSON and 37 semantic SQL rules | Ordinary JSON and 20 SQL rules, plus the retained heat contract and 37 rules |
| Latest package qualification | Earlier recorded package evidence retained | Fresh native target execution on the exact target branch's Amadeus 2.1.2, with verified historical references reused |
| Review portability | Selected snapshots and local-run instructions | Readable snapshots plus complete owned saved archives and a fresh-folder R replay |
| Scientific and production status | Pending approval | Still pending; broader technical evidence does not substitute for approval |

The initial gridMET pilot placed more workflow-specific support around the ordinary scientific calls. This update makes the supported daily profiles, shared instance contracts and acceptance rules explicit and reusable. The runner still performs necessary request/source checks and captures observed calls. JSON/SQL/Parquet/database publication checks run after calculation at the storage boundary. It is inaccurate to describe this as having no runtime checks.

There is no new SQL gate or provenance hook installed inside Amadeus by this review update. An internal capture or public API option remains a separate package change; it should preserve native arguments/results and reuse the existing boundary rather than create a second policy implementation.
