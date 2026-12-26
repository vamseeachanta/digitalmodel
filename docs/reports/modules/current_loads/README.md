# Current loads module report

The [module report](index.html) reviews `src/digitalmodel/current_loads`, works
the #5003 reference case by hand for the slab, 1/7 power-law and DNV
wind-generated profiles, checks a tidal-plus-wind sum against an independent
quadrature and sweeps surface speed and water depth. It records two fixed
defects (nested sums lost kink depths; zero-current spread raised
ZeroDivisionError) and five open findings. It computes mean current drag only.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_current_loads_module_report.py --output-dir docs/reports/modules/current_loads
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_current_loads_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
