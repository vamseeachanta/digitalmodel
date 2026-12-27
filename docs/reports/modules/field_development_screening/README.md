# field_development module report: cable and flowline sizing screens

The [module report](index.html) reviews
`src/digitalmodel/field_development/screening.py`: conductor-loss-only cable
sizing and a Darcy-Weisbach flowline diameter sweep with the API RP 14E
erosional limit. It works an invented 300 kW cable and the module's own
flowline example by hand and through the public API. No code change; five open
findings are recorded. The lumped cable thermal resistance and reactance are
not established against a published source.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_field_development_screening_module_report.py --output-dir docs/reports/modules/field_development_screening
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_field_development_screening_module_report.py` checks
the hand calculation against `results.json`, a byte-identical rebuild and the manifest.
