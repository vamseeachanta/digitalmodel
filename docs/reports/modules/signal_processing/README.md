# Signal-processing core module report

The [module report](index.html) reviews
`src/digitalmodel/signal_processing/signal_analysis/core`: rainflow counting on
the MathWorks reversal sequence, a three-tone FFT worked by hand, record
statistics and an off-bin leakage sweep. It records two fixed defects (an
explicit zero sampling rate replaced by the constructor rate; an unknown
detrend string accepted as none) and three open findings.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_signal_processing_module_report.py --output-dir docs/reports/modules/signal_processing
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_signal_processing_module_report.py` checks the hand
calculation and an independent rainflow count against `results.json`, a
byte-identical rebuild and the manifest.

## Continual improvement

Keep the method names in the report aligned with the CLI and the public API
as their handling of unknown names evolves.
