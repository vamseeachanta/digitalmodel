# Safety-case module report

The [module report](index.html) reviews `src/digitalmodel/asset_integrity/safety_case`
(ALARP classification, gross-disproportion check, MAH register and the two
scenario helpers), works a synthetic case by hand and sweeps the individual
risk and the measure cost. It records one fixed defect (an overflowing risk
product returned inf) and four open findings. The bow-tie sub-module is left
to a follow-up report.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_safety_case_module_report.py --output-dir docs/reports/modules/safety_case
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_safety_case_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
