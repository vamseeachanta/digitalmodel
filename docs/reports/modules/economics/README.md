# Economics module report

The [module report](index.html) reviews `pipeline_cost_model` in
`src/digitalmodel/economics` (revision A). It prices a synthetic 24 m pipe by hand through
the steel, coating and weld base and the eight installed-cost categories,
and sweeps the wall thickness. It records two fixed defects (F1, F2: an
input whose category was not evaluated was dropped) and two open findings;
revision D fixes one of them (F3: a misspelt `capex_sensitivity` key raised
TypeError) and leaves F4 open.

Revision B reviews `lng_terminal_cost` on a synthetic reference class of
ten rows built on chosen multipliers: the fit, the 10 mtpa estimate and the
overrun quantiles are checked by hand. It records one fixed defect (F5: the
reference-class loader read NaN and non-positive numbers as given).

Revision C reviews `lng_export_economics`. An assumed cargo loses
0.100 USD/MMBtu. The fixed fee recovers capital in 1.625 discounted years,
while the lower fee falls short at expiry. Sections 5 and 6 give the hand
checks and the NumPy Financial v1.0.0 `pmt` example. F6 to F8 cover invalid
inputs, term limits and margins without port charges.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_economics_module_report.py --output-dir docs/reports/modules/economics
```

The builder calls the public modules in the project environment. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_economics_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
