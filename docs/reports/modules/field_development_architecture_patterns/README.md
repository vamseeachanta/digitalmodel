# field_development module report: subsea architecture pattern statistics

The [module report](index.html) reviews
`src/digitalmodel/field_development/architecture_patterns.py`: layout, tieback,
equipment and flowline statistics over project records the caller supplies. It
works four synthetic records by hand and through the public API, and fixes F1:
concept labels are now merged as in `benchmarks.concept_probability_matrix`
("FPSO" and "fpso" are one concept). Revision B fixes F2: a metric with no
data has min, max and mean None (not established), not zero.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_field_development_architecture_patterns_module_report.py --output-dir docs/reports/modules/field_development_architecture_patterns
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_field_development_architecture_patterns_module_report.py` checks
the hand calculation against `results.json`, a byte-identical rebuild and the manifest.
