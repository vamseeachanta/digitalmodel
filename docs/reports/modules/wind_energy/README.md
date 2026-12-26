# Wind energy module report: physics layers

The [module report](index.html) reviews the three physics layers of
`src/digitalmodel/wind_energy` (`atmosphere`, `resource`, `power_curve`), works one synthetic
example by hand (density, shear profiles, Weibull fits, sectors, power,
thrust and annual energy) and sweeps the shear exponent. It records two fixed
defects (non-finite `air_density` inputs, a NaN direction in `sector_index`)
and four open findings.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_wind_energy_module_report.py --output-dir docs/reports/modules/wind_energy
```

The builder uses the standard library, SciPy and the public package. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_wind_energy_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
