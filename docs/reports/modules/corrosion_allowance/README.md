# Corrosion allowance module report

The [module report](index.html) reviews `src/digitalmodel/corrosion_allowance`, works the reference
case (12.700 mm wall, 25-year life) by hand across NORSOK M-001, DNV-OS-J101 and
DNV-OS-F101, an ASME B31.4 wall, an API 570 remaining life and an API 579 FCA,
and sweeps the design life. It records one fixed defect (`spread_summary`
KeyError at 17.5 years or less) and four open findings.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_corrosion_allowance_module_report.py --output-dir docs/reports/modules/corrosion_allowance
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_corrosion_allowance_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
