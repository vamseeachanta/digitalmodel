# Riser results exchange module report

The [module report](index.html) reviews `src/digitalmodel/riser_results`, works
a synthetic dynamic extreme case and a static functional case by hand through
`build_documents` (equivalent-stress utilisation, rainflow histogram and FAT80
screening damage), and shows the validator refusing tampered documents. It
records two fixed fail-opens (F1 integer overflow, F2 boolean case-row values)
and four open findings. The values are screening numbers on assumed factors.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_riser_results_module_report.py --output-dir docs/reports/modules/riser_results
```

The builder uses the public package and its NumPy dependency. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_riser_results_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.

## Continual improvement

Compare the synthetic examples with licensed readback across mesh refinements.
