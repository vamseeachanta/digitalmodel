# field_development module report: CAPEX and OPEX screening estimators

The [module report](index.html) reviews
`src/digitalmodel/field_development/capex_estimator.py` and `opex_estimator.py`:
low, base and high CAPEX for floating hosts and subsea tiebacks, and annual
OPEX with capacity and field-age factors. It works eight synthetic cases by
hand and through the public API. One defect is fixed (F1, a host-type string
in `estimate_opex`); four open findings are recorded. The cost levels are
screening assumptions, not sourced.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_field_development_cost_estimators_module_report.py --output-dir docs/reports/modules/field_development_cost_estimators
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_field_development_cost_estimators_module_report.py` checks
the hand calculation against `results.json`, a byte-identical rebuild and the manifest.
