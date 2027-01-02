# Structural FE module report

The [module report](index.html) reviews `src/digitalmodel/structural/fe`, works a
synthetic cantilever and two Euler columns by hand and sweeps the mesh. It
records the corrections to beam stress, load direction, element orientation,
extreme-fibre distance and displacement. Section 8 lists the remaining limits.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_structural_fe_module_report.py --output-dir docs/reports/modules/structural_fe
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_structural_fe_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
