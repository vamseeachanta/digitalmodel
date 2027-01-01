# Thermal module report: data-centre air side, engine-room ventilation, subsea vessel, resistance networks, liquid cooling and cold plates

The [module report](index.html) reviews all six modules in `src/digitalmodel/thermal`:
`datacenter`, `iso8861`, `natick`, `lumped_network`, `liquid_cooling` and
`cold_plate`. It works a rack pod, the Rack Cooling Index, the ISO 8861
ventilation of a generic engine room, the heat balance of a subsea
data-centre vessel, a duct and fin-array network, a liquid-cooling loop and a
700 W bare-die cold plate by hand, and sweeps the liquid-cooling share, the
internal hull-side convection, the current, the duct Reynolds number, the
facility water temperature, a branch loss coefficient and the cold-plate
coolant flow. It records five fixed defects (`rci` counted NaN inlets as
compliant; `natick` accepted impossible inputs; `lumped_network` read booleans
as numbers and could return infinite results; `liquid_cooling` could return
non-finite results; `cold_plate` gave a complex spreading resistance and
accepted negative inputs) and eight open findings.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_thermal_module_report.py --output-dir docs/reports/modules/thermal
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_thermal_module_report.py` checks the hand calculation
against `results.json`, a byte-identical rebuild and the manifest.
