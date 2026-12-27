# field_development module report: four-axis concept screening

The [module report](index.html) reviews
`src/digitalmodel/field_development/concept_screening.py`: schedule, rig-day,
CAPEX and intervention axes for six offshore host types, blended with the
concept_selection suitability score. It works an invented prospect by hand and
through the public API. No code change; six open findings are recorded. The
parameter table is not established against a published source.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_field_development_concept_screening_module_report.py --output-dir docs/reports/modules/field_development_concept_screening
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_field_development_concept_screening_module_report.py` checks
the hand calculation against `results.json`, a byte-identical rebuild and the manifest.
