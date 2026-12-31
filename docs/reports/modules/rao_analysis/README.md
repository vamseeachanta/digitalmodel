# RAO analysis module report

The [module report](index.html) reviews `src/digitalmodel/hydrodynamics/rao_analysis`
and works its five vessel-type RAO checks by hand on one synthetic long-wave
row (40 s, 45 deg heading, deep water). It records one fixed input defect
(a boolean heading factor) and three open findings. The checks are a
long-wave consistency screen, not a validation of the RAOs.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_rao_analysis_module_report.py --output-dir docs/reports/modules/rao_analysis
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_rao_analysis_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
