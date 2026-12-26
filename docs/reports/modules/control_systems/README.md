# Subsea control systems module report

The [module report](index.html) reviews `src/digitalmodel/subsea/control_systems`
and works one synthetic two-tree multiplex topology with dual umbilicals by
hand: FMEA single points, a signal-loss budget and availability by state
enumeration. It records one fixed defect (a bare string fault set split into
characters) and five open findings. Connectivity is not physical qualification.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_control_systems_module_report.py --output-dir docs/reports/modules/control_systems
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_control_systems_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
