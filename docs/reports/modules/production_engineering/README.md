# Production engineering module report: inflow performance

The [module report](index.html) reviews the inflow performance models in
`src/digitalmodel/production_engineering/ipr_models.py`, works linear, Vogel,
Fetkovich and composite cases by hand and sweeps the IPR curve. It records two
fixed defects (non-finite rates turned into pressures; composite flow at zero
drawdown below bubble point) and five open findings. Revision B adds ESP sizing
(`esp_pump_hydraulics.py`) worked by hand and fix F8 (a rate below the pump
minimum now governs the failed screen). Revision C adds the outflow traverse
(`vlp_correlations.py`) and a numerical regression for `nodal_solver.py`,
with fixes F10 (zero rate) and F11 (no intersection). The regression pairs
a prescribed Vogel curve with assumed gas-free outflow. The crossing tests
the solver and gives no physical rate prediction.
Revision D adds the method selector (`method_selector.py`) checked against its
decision rule, with fix F14 (a non-text VLP regime is refused as unknown).
Revision E adds the PI diagnostics (`pi_diagnostics.py`) worked by hand, with
fix F15 (the triage refuses a NaN choke, a water cut outside 0 to 1 and a
negative GOR). Revision F adds the test quality scorer
(`test_quality_scorer.py`) worked by hand, with fixes F16 (a 0 psi static
pressure raised ZeroDivisionError) and F17 (invalid records are refused instead
of scored). Revision G adds the nonlinearity flags (`nonlinearity_flags.py`)
checked against their rules, with fix F19 (invalid records are refused instead
of reported clean). Revision H adds the model-to-test rate check
(`gigo_detector.py`) worked by hand, with fixes F22 (invalid records are
refused), F23 (a test GOR of 0 is no longer read as 500 scf/bbl) and F24 (a
non-finite model rate is refused instead of reported unflagged). Revision I
adds the reconciliation workflow (`reconciliation_workflow.py`) checked against
its stage rules, with fix F27 (the choke and gas-lift nonlinearity flags get a
recommendation instead of the closing "proceed" line). Revision J adds the
marginal well economics (`marginal_well_economics.py`) worked by hand and the
engine route (`workflow.py`) against the revision C regression, with fixes F29
(non-finite prices and discount rates are refused instead of giving NaN NPVs and
a decision), F30 (invalid workover inputs are refused), F31 (the horizon must be
an integer) and F33 (the rationale counts the positive months correctly).

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_production_engineering_module_report.py --output-dir docs/reports/modules/production_engineering
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_production_engineering_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.

## Continual improvement

Compare the models with well tests that document reservoir drive and fluid rates.
