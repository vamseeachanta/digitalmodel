# Code sensitivity module report

The [module report](index.html) reviews the entry point and the comparison
rules of `src/digitalmodel/code_sensitivity` and works the towline comparison by hand: three class
rules at a 60 t bollard pull and a 150 t line, with one verdict that changes.
The sweep shows how the required loads and their spread change with pull.
Section 8 covers wind and pipe input checks, comparison fixes and limits.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_code_sensitivity_module_report.py --output-dir docs/reports/modules/code_sensitivity
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_code_sensitivity_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
