# BHA database module report

The [module report](index.html) reviews `src/digitalmodel/bha_database`,
works the three synthetic teaching assemblies by hand and sweeps mud weight
on the pendulum assembly. The weight-on-bit check excludes drill pipe even
without HWDP and uses 42 U.S. gallons for singular and plural oilfield barrels.
Five findings remain open. Every catalogue value is synthetic.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_bha_database_module_report.py --output-dir docs/reports/modules/bha_database
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_bha_database_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.

## Continual improvement

For strings that combine alloys, record material density per component (F3).
