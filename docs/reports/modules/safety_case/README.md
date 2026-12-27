# Safety-case module report

The [module report](index.html) reviews `src/digitalmodel/asset_integrity/safety_case`
(ALARP classification, gross-disproportion check, MAH register, the two
scenario helpers and the bow-tie LOPA), works a synthetic case by hand and
sweeps the individual risk, the measure cost and the tolerable frequency. It
records two fixed defects (risk overflow and duplicate credit for a shared
valve) and five open findings.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_safety_case_module_report.py --output-dir docs/reports/modules/safety_case
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_safety_case_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
