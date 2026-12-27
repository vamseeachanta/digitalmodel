# Code sensitivity module report

The [module report](index.html) reviews the entry point and the comparison
rules of `src/digitalmodel/code_sensitivity` and works two comparisons by hand: the towline (three
class rules at a 60 t bollard pull and a 150 t line, one verdict that changes)
and the splash-zone corrosion allowance (NORSOK M-001 and the DNV-OS-J101 rate
bounds for a 25-year structure and an 8 mm allowance). The sweeps show how the
results and their spread change with pull and with design life.
Section 8 covers wind and pipe input checks, comparison fixes and limits.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_code_sensitivity_module_report.py --output-dir docs/reports/modules/code_sensitivity
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_code_sensitivity_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
