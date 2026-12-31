# Economics module report

The [module report](index.html) reviews `pipeline_cost_model` in
`src/digitalmodel/economics` (revision A). It prices a synthetic 24 m pipe by hand through
the steel, coating and weld base and the eight installed-cost categories,
and sweeps the wall thickness. It records two fixed defects (F1, F2: an
input whose category was not evaluated was dropped) and two open findings;
revision D fixes one of them (F3: a misspelt `capex_sensitivity` key raised
TypeError), and revision H fixes F4 (the concrete bore).

Revision B reviews `lng_terminal_cost` on a synthetic reference class of
ten rows built on chosen multipliers: the fit, the 10 mtpa estimate and the
overrun quantiles are checked by hand. It records one fixed defect (F5: the
reference-class loader read NaN and non-positive numbers as given).

Revision C reviews `lng_export_economics`. An assumed cargo loses
0.100 USD/MMBtu. The fixed fee recovers capital in 1.625 discounted years,
while the lower fee falls short at expiry. Sections 5 and 6 give the hand
checks and the NumPy Financial v1.0.0 `pmt` example. F6 to F8 cover invalid
inputs, term limits and margins without port charges.

Revision E checks the `lng_terminal_cost` prediction interval by hand on a
case with known residuals (2 degrees of freedom): the 80 % interval is
742.196 to 1347.354 USD/tpa about 1000 USD/tpa. No code changed.

Revision F reviews `ppa_vs_grid_screen` on a synthetic two-year contract:
the levelised price is 88 / 2.1 = 41.905 USD/MWh against a flat 50 USD/MWh
grid, the hourly match is 62.5 % and 10 t CO2e are avoided at an assumed
0.4 t/MWh. It fixes F9: the levelised price returned NaN or inf where its
direct sums overflowed; it is now taken in log space there, and a value above
the largest float is refused.

Revision G reviews `energy_tech_screen` on a synthetic plant at a zero cost
of capital: CRF 1 / 20, (60 + 27.6) / 4.38 = 20 USD/MWh of capital and fixed
O&M, 3 USD/MWh variable and 7.5 x 4 = 30 USD/MWh fuel give 53.000 USD/MWh;
the capacity-factor and WACC rows span 43.000 to 73.000 USD/MWh. No code
changed.

Revision H fixes F4: `estimate_pipeline_capex` takes an optional
`anticorrosion_coating_thickness_m` and places the concrete coat on the bore
OD + 2 t_ac (8.369 m3 against 8.294 m3 for 0.1 m of concrete over a 0.005 m
coat on the synthetic 1.0 m pipe). Unset, every earlier result is unchanged.

Revision `I` reviews `interconnection_queue_screen` on a synthetic queue of
eight records: five solar matches, a withdrawal share of 2 / 3 of exited
records, a median study duration of 365 days and 500 - 370 = 130 MW of
remaining headroom. It fixes F10: a county name found in two states of the
ISO was screened as one place; headroom is now not established there.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_economics_module_report.py --output-dir docs/reports/modules/economics
```

The builder calls the public modules in the project environment. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_economics_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
