# Production engineering module report: inflow performance

The [module report](index.html) reviews the inflow performance models in
`src/digitalmodel/production_engineering/ipr_models.py`, works linear, Vogel,
Fetkovich and composite cases by hand and sweeps the IPR curve. It records two
fixed defects (non-finite rates turned into pressures; composite flow at zero
drawdown below bubble point) and five open findings. Revision B adds ESP sizing
(`esp_pump_hydraulics.py`) worked by hand and fix F8 (a rate below the pump
minimum now governs the failed screen). Revision C adds the outflow traverse
(`vlp_correlations.py`) and the nodal operating point (`nodal_solver.py`)
worked by hand, with fixes F10 (zero rate) and F11 (no intersection).

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_production_engineering_module_report.py --output-dir docs/reports/modules/production_engineering
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_production_engineering_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
