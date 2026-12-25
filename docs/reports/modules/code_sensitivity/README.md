# Code sensitivity module report

The [module report](index.html) reviews the entry point and the comparison
rules of `src/digitalmodel/code_sensitivity` and works the towline comparison by hand: three class
rules at a 60 t bollard pull and a 150 t line, with one verdict that changes.
It also sweeps the bollard pull. It records one fixed defect (wind_basis read
a boolean input as 1) and four open findings.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_code_sensitivity_module_report.py --output-dir docs/reports/modules/code_sensitivity
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_code_sensitivity_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
