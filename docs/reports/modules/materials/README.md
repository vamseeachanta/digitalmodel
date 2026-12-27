# Materials module report

The [module report](index.html) reviews `src/digitalmodel/materials` (the
grade matrix and the API 5L line-pipe catalog), works X52 NPS 10 STD by hand
and sweeps the NPS 10 schedules listed in the catalog. It records three fixed defects (boolean
sizes accepted; non-API grades labelled API 5L line pipe; a docstring weight
coefficient) and five open findings. It stores strengths and geometry only,
not code capacity.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_materials_module_report.py --output-dir docs/reports/modules/materials
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_materials_module_report.py` checks the hand calculation
against `results.json`, a byte-identical rebuild and the manifest.
