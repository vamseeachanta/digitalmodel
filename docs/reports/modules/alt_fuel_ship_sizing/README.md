# Alternative-fuel ship sizing module report: tonnage and sail forces

The [module report](index.html) reviews the `tonnage` and `sail_forces`
modules of `src/digitalmodel/alt_fuel_ship_sizing`, works ITC 1969 gross and net tonnage (with
passengers and with the Reg 4 floors) and the sail forces of a synthetic rig by
hand, and sweeps the true wind angle. It records two fixed defects and three
open findings. The other modules of the package are not covered yet.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_alt_fuel_ship_sizing_module_report.py --output-dir docs/reports/modules/alt_fuel_ship_sizing
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_alt_fuel_ship_sizing_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
