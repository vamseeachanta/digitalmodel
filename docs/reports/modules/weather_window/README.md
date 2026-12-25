# Weather-window module report

The [module report](index.html) reviews `src/digitalmodel/weather_window`,
counts one synthetic Hs record by hand, sweeps the Hs limit and the required
window, and works one O&M vessel access trade-off. It records one fixed defect
(a boolean workability target accepted) and three open findings. It counts
persistence only; no standard's factors are applied.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_weather_window_module_report.py --output-dir docs/reports/modules/weather_window
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_weather_window_module_report.py` checks the hand count
against `results.json`, a byte-identical rebuild and the manifest.
