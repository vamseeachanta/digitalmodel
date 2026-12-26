# Uncertainty module report

The [module report](index.html) reviews `src/digitalmodel/uncertainty`, works a fixed
five-row design by hand (percentiles, standardized regression coefficients,
Spearman ranks) and runs a 50-sample Latin Hypercube Arps decline study
checked row by row against the closed form. It records one fixed defect
(`run_matrix` accepted boolean outputs) and three open findings.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_uncertainty_module_report.py --output-dir docs/reports/modules/uncertainty
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_uncertainty_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
