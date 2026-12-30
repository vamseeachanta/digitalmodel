# field_development module report: manifold selection over supplied candidates

The [module report](index.html) reviews
`src/digitalmodel/field_development/subsea_architecture.py`: the total
straight-line flowline length of a star layout for each manifold location the
caller supplies. It works one synthetic two-well layout by hand and through the
public API (centre 14 m, west 16.211 m, at-host 17.088 m; centre chosen), the
same layout in km and an exact tie. No defect was found and no code changed.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_field_development_subsea_architecture_module_report.py --output-dir docs/reports/modules/field_development_subsea_architecture
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_field_development_subsea_architecture_module_report.py` checks
the hand calculation against `results.json`, a byte-identical rebuild and the manifest.
