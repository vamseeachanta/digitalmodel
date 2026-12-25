# Riser database module report

The [module report](index.html) reviews the core of `src/digitalmodel/riser_database`
(loader, citation getters and code-check getter): it loads the five public tables,
counts and joins them by hand, and works the design-factor arithmetic. It records
two fixed defects (a malformed manifest entry escaped the fail-closed error; a
boolean override was accepted) and four open findings. Factor values are not
checked against the standards.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_riser_database_module_report.py --output-dir docs/reports/modules/riser_database
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_riser_database_module_report.py` checks the hand counts
and arithmetic against `results.json`, a byte-identical rebuild and the manifest.
