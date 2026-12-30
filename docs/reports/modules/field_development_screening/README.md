# field_development module report: cable and flowline sizing screens

The [module report](index.html) reviews
`src/digitalmodel/field_development/screening.py`: conductor-loss-only cable
sizing over the configured subset of IEC 60228 sizes and a Darcy-Weisbach
flowline diameter sweep. The API RP 14E two-phase correlation supplies an
assumed screening criterion for single-phase oil. The report checks a 300 kW
cable and the flowline example by hand and through the public API.
The lumped cable thermal resistance and reactance are not established
against a published source.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_field_development_screening_module_report.py --output-dir docs/reports/modules/field_development_screening
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
Use a directory with no conflicting files or an intact previous build.
`tests/reporting/test_field_development_screening_module_report.py` checks
the hand calculation against `results.json`, a byte-identical rebuild and the manifest.
