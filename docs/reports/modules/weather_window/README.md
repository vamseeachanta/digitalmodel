# Weather window module report

The [module report](index.html) reviews `src/digitalmodel/weather_window`, works one synthetic
3-hourly Hs series by hand (windows, calm hours, workability, window fit),
the forecast path on the same series and a two-vessel O&M trade-off, and
sweeps the Hs limit. It records one fixed defect (forecast samples converted
by `float()` before the reading check) and five open findings.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_weather_window_module_report.py --output-dir docs/reports/modules/weather_window
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_weather_window_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
