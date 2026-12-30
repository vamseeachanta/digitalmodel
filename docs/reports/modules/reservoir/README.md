# Reservoir module report

The [module report](index.html) reviews `src/digitalmodel/reservoir`, works a volumetric OOIP
and recovery case, petrophysical cutoffs on an unevenly sampled log and a
formation-top correlation by hand, and sweeps the porosity cutoff. It records
the fixes to zone edges and beds across missing samples, and three open findings.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_reservoir_module_report.py --output-dir docs/reports/modules/reservoir
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_reservoir_module_report.py` checks the hand calculation
against `results.json`, a byte-identical rebuild and the manifest.

## Continual improvement

Compare field cutoffs with core and well-test measurements.
