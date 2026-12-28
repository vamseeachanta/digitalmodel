# Wave loads module report

The [module report](index.html) reviews `src/digitalmodel/wave_loads`, works a 2 m, 8 s Airy
wave on a 1 m member in 30 m of water by hand (dispersion, KC, DNV-RP-C205
smooth coefficients, closed-form Morison base shear and moment) and tabulates
the reference-case spread across codes. It records three fixed defects and three
open findings.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_wave_loads_module_report.py --output-dir docs/reports/modules/wave_loads
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_wave_loads_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
