# Bottom-up fixed-bottom wind farm workflow

Package: `src/digitalmodel/wind_energy/`. Tests: `tests/wind_energy/`.
Reference case: `src/digitalmodel/base_configs/modules/wind_energy/fixed_bottom_reference.yml`.
Stored results: `examples/wind_energy/fixed_bottom_reference_results.json` and
`examples/wind_energy/fixed_bottom_reference_sensitivities.json`.

```bash
python -m digitalmodel.wind_energy --out results.json --sensitivities sens.json
```

The workflow runs from an hourly buoy record and a turbine table to farm energy,
a screening foundation, an installation campaign, capital cost and levelised
cost. Each step is a separate module that other workflows import on its own.
All results are screening level and require checking by a qualified engineer
before use.

## Shared physics layers

| Layer | Module | Method | Reused from or by |
|---|---|---|---|
| Atmosphere | `atmosphere.py` | Ideal gas density; power law and neutral log wind profile | Any wind load or yield calculation |
| Resource | `resource.py` | Weibull fit (moments, maximum likelihood); 12 direction sectors; joint table | Energy yield, fatigue bins |
| Turbine | `power_curve.py` | Tabulated power and Ct; IEC 61400-12-1 density normalisation; energy from series or Weibull | Wake, thrust load, energy |
| Wake | `wake.py` | Jensen/Katic top hat and Bastankhah and Porte-Agel Gaussian, root-sum-square superposition, Gaussian direction uncertainty | Farm energy, layout studies |
| Waves | `waves.py` | Airy kinematics; Morison load on a vertical cylinder; Hmax = 1.86 Hs capped at 0.78 h | Reuses `subsea.pipeline.free_span.wave_velocity.solve_dispersion` |
| Foundation | `monopile.py` | Factored mudline moment; API minimum wall; Rayleigh first frequency against 1P and 3P | Cost quantities |
| Installation | `installation.py` | Hour-by-hour campaign with a weather window per step (Hs and crane wind limits) | Reuses `weather_window.workflow.assess_weather_window` |
| Cost | `costing.py` | Quantity x rate lines, allowances, soft cost fractions; LCOE by fixed charge rate | Cross-check through `floating_wind.economics.compute_lcoe` |

Table 1. Layers in the package and the existing modules they reuse.

## Reference case results (2023 USD)

| Quantity | Workflow | NREL 2024 reference | Note |
|---|---|---|---|
| Hub height mean wind speed | 9.34 m/s at 150 m | 9.05 m/s at 137 m | Buoy 44008 at 3.8 m, shear exponent 0.10, long-term factor 1.07 |
| Gross capacity factor | 53.8% | 58.0% | IEA 15 MW against a 12 MW, 216 m reference turbine |
| Wake loss (Gaussian; Jensen) | 5.6%; 6.8% | not published separately | 40 turbines on a 7 D grid |
| Total losses | 13.9% | 15.5% | Non-wake losses 8.8% (assumed split) |
| Net capacity factor | 46.4% | 49.0% | |
| Monopile | 7.6 m diameter, 85.000 mm wall, 1,311 t | IEA design: 10 m, 41.058 to 55.341 mm wall, 1,318 t | Frequency check governs |
| Capital cost | 4,194 USD/kW | 5,411 USD/kW | 26% of the workflow total is bottom-up |
| LCOE (FCR 6.76% real, OpEx 135 USD/kW-yr) | 103 USD/MWh | 117 USD/MWh | |

Table 2. Reference case results against the NREL Cost of Wind Energy Review: 2024 Edition fixed-bottom reference.

## Validation

- Horns Rev 1, 270 deg +/- 2.5 deg at 8 m/s (UpWind WP8, Riso-R-1765, Table 11):
  with a 5 deg Gaussian direction uncertainty the Gaussian model matches the
  measured row efficiencies to an RMS error below 0.045 and the Jensen model
  below 0.065. Without direction uncertainty the second turbine reads 0.50
  against 0.67 measured.
- Morison inertia load against the closed form rho Cm (pi D^2/4) g H tanh(kh)/2
  within 0.5%.
- Rayleigh frequency of a uniform cantilever with tip mass within 2% of the
  closed form. For the IEA 15 MW support structure the screen gives 0.149 Hz
  against the published 0.17 Hz; the frequency criterion is therefore applied
  with a stiffness shortfall of about 12%, which adds steel.
- NREL's 117 USD/MWh is reproduced as 116.6 USD/MWh by the fixed charge rate
  function from the published capital cost, operating cost and net energy.

## Not yet covered

Fatigue, soil capacity and pile driving, tower and rotor dynamics (an
aero-servo-elastic solver such as OpenFAST), substation design (an allowance
is used), port and marshalling costs, long-term correction against a
reanalysis, atmospheric stability in the shear profile, and blockage.

## Sources

Listed in `src/digitalmodel/wind_energy/data/SOURCES.md` and in the YAML case
file next to each input.
