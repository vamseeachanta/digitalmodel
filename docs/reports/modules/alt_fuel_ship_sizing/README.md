# Alternative-fuel ship sizing module report

The [module report](index.html) reviews the `tonnage`, `sail_forces`
and `lh2_fuel_chain` modules of `src/digitalmodel/alt_fuel_ship_sizing`, works ITC 1969 gross and net
tonnage (with passengers and with the Reg 4 floors), the sail forces of a
synthetic rig and a three-leg LH2 voyage with port dwell by hand, and sweeps the
true wind angle. Revision E fixes F4, revision F fixes F3 and F5 is fixed in revision I.
Revision C adds the shaft power at speed of `trade_study`, worked by hand,
and three more fixed defects (F8 to F10). Revision D adds `wind_assist`, a hand check
of interpolation and wind-rose savings, and fixes F11 and F12. Revision G
re-reads the twelve fuel constants from the NIST Chemistry WebBook (all within
0.1 %) and fixes F13 in their docstrings. Revision H reviews `workflow`
(the engine route) and fixes F14 and F15. The side force and heeling moment
are signed about the wind (positive to leeward) in revision I, which fixes F5.
Revision J limits sail matrices to their original ship speed and accounts
for vented excess gas on each sea leg.

To rebuild from the repository root, run

```sh
PYTHONPATH=src python scripts/reports/build_alt_fuel_ship_sizing_module_report.py --output-dir docs/reports/modules/alt_fuel_ship_sizing
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_alt_fuel_ship_sizing_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.

## Continual improvement

Compare predicted thrust and tank losses with measured voyage data.
