# VIV analysis module report: vortex shedding core

The [module report](index.html) reviews `VortexSheddingAnalyzer` in
`src/digitalmodel/subsea/viv_analysis/vortex_shedding.py`, works one synthetic
member by hand (Strouhal frequency, Reynolds number, a linear current profile)
and sweeps current velocity. It records two fixed defects (profile surface
condition ignored; booleans accepted) and four open or recorded findings. It
computes the shedding frequency only, not lock-in, amplitude or fatigue.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_viv_analysis_module_report.py --output-dir docs/reports/modules/viv_analysis
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
Use an empty destination or an intact previous build. The builder checks
the previous manifest against all four artifacts and the source digests in
the page before writing. Save any edits separately before rebuilding.
`tests/reporting/test_viv_analysis_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
