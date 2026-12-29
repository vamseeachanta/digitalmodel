# field_development module report: host concept ranking

The [module report](index.html) reviews
`src/digitalmodel/field_development/concept_selection.py`: weighted screening
scores for five offshore host types from water depth, reserves, distance to
infrastructure and fluid. It works an invented case by hand and through the
public API. Revision B records that PR #8964 closed F3 and narrowed F4. The thresholds
and weights are not established against a published source.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_field_development_concept_selection_module_report.py --output-dir docs/reports/modules/field_development_concept_selection
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_field_development_concept_selection_module_report.py` checks
the hand calculation against `results.json`, a byte-identical rebuild and the manifest.
