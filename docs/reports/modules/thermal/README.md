# Thermal module report: data-centre air side and engine-room ventilation

The [module report](index.html) reviews `datacenter` and `iso8861` in
`src/digitalmodel/thermal`, works a rack pod, the Rack Cooling Index and the ISO 8861
ventilation of a generic engine room by hand, and sweeps the liquid-cooling
share. It records one fixed defect (`rci` counted NaN inlets as compliant)
and four open findings. The other thermal modules are not covered yet.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_thermal_module_report.py --output-dir docs/reports/modules/thermal
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_thermal_module_report.py` checks the hand calculation
against `results.json`, a byte-identical rebuild and the manifest.
