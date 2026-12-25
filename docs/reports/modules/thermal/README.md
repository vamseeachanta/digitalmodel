# Thermal module report: data-centre air side, engine-room ventilation and subsea vessel

The [module report](index.html) reviews `datacenter`, `iso8861` and `natick`
in `src/digitalmodel/thermal`, works a rack pod, the Rack Cooling Index, the ISO 8861
ventilation of a generic engine room and the heat balance of a subsea
data-centre vessel by hand, and sweeps the liquid-cooling share, the internal
hull-side convection and the current. It records two fixed defects (`rci`
counted NaN inlets as compliant; `natick` accepted impossible inputs) and six
open findings. `cold_plate`, `liquid_cooling` and `lumped_network` are not
covered yet.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_thermal_module_report.py --output-dir docs/reports/modules/thermal
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_thermal_module_report.py` checks the hand calculation
against `results.json`, a byte-identical rebuild and the manifest.
