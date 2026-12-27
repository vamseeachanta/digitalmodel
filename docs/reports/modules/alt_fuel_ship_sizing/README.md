# Alternative-fuel ship sizing module report: tonnage, sail forces and fuel chain

The [module report](index.html) reviews the `tonnage`, `sail_forces`
and `lh2_fuel_chain` modules of `src/digitalmodel/alt_fuel_ship_sizing`, works ITC 1969 gross and net
tonnage (with passengers and with the Reg 4 floors), the sail forces of a
synthetic rig and a three-leg LH2 voyage with port dwell by hand, and sweeps the
true wind angle. It records four fixed defects and four open findings.
Revision C adds the shaft power at speed of `trade_study`, worked by hand,
and three more fixed defects (F8 to F10). The `wind_assist` and `workflow`
modules are not covered yet. Revision D marks the LH2 density and NBP
assumed, as the cited sources give other values (F11).

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_alt_fuel_ship_sizing_module_report.py --output-dir docs/reports/modules/alt_fuel_ship_sizing
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_alt_fuel_ship_sizing_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
