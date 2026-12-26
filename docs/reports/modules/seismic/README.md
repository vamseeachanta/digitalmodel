# Seismic module report

The [module report](index.html) reviews the core of `src/digitalmodel/seismic`
(`sdof.py`, `spectrum.py`, `design_spectra.py`), works a step-loaded
oscillator, the intensity measures of a constant record, an ASCE 7
two-period spectrum and an EN 1998-1 elastic spectrum by hand, and sweeps
the EN 1998-1 ground types. It records two fixed defects and four open
findings.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_seismic_module_report.py --output-dir docs/reports/modules/seismic
```

The builder uses the standard library, NumPy and the public package only. It
writes `index.html`, `results.json`, `changes.json`, `README.md` and
`manifest.json`. `tests/reporting/test_seismic_module_report.py` checks the
hand calculation against `results.json`, a byte-identical rebuild and the
manifest.
