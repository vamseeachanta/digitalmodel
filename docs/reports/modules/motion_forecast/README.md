# Motion forecast module report

The [module report](index.html) reviews the core of `src/digitalmodel/motion_forecast`
(conventions, models, RAO adapter, reconstruction, governing quantities,
criteria and the rolling decision). It works one synthetic wave component by
hand through a two-period RAO test file to the crane-tip vertical velocity and
the go/no-go lead times, and sweeps the wave amplitude. It records one fixed
defect (RAO queries outside the grid held the edge value) and seven open findings.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_motion_forecast_module_report.py --output-dir docs/reports/modules/motion_forecast
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_motion_forecast_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
