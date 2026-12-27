# field_development module report: topsides cost from cited inputs

The [module report](index.html) reviews
`src/digitalmodel/field_development/cost_estimation.py`: topsides cost as dry
weight x a cited USD/tonne rate x a cited complexity factor, in exact decimals
rounded once to cents half-even. It works invented inputs by hand and through
the public API. No code change; two open findings are recorded. No cost data
is bundled.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_field_development_cost_estimation_module_report.py --output-dir docs/reports/modules/field_development_cost_estimation
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_field_development_cost_estimation_module_report.py` checks
the hand calculation against `results.json`, a byte-identical rebuild and the manifest.
