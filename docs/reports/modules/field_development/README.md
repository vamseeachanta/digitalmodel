# field_development module report: production-profile core

The [module report](index.html) reviews the production-profile core of
`src/digitalmodel/field_development`: `production_profile.py`,
`production_schedule.py` and `water_production.py`. It works one synthetic
ramp-plateau-Arps well and a two-well field by hand and through the public API,
with watercut water, gas, reserves categories and an Arps exponent sweep. No
correctness defect was found; five open findings are recorded. The other
field_development modules are not covered yet.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_field_development_module_report.py --output-dir docs/reports/modules/field_development
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_field_development_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
