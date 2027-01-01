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
| Waves | `waves.py` | Airy kinematics with Wheeler stretching to the crest; Morison load on a vertical cylinder; Hmax = 1.86 Hs capped at 0.78 h; Ursell number reported | Reuses `subsea.pipeline.free_span.wave_velocity.solve_dispersion` |
| Foundation | `monopile.py` | Arany et al. (2017) load cases E-2 (extreme turbulence + 50-year wave) and E-3 (extreme operating gust + 1-year wave); API minimum wall; Rayleigh first frequency against 1P and 3P with added mass, internal water and transition piece | Cost quantities |
| Installation | `installation.py` | Hour-by-hour campaign with a weather window per step (Hs and crane wind limits); operations chained by vessel and dependency | Reuses `weather_window.workflow.assess_weather_window` |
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
| Monopile | 9.3 m diameter, 102.000 mm wall, 2,102 t | IEA design: 10 m, 41.058 to 55.341 mm wall, 1,318 t | Strength under E-3 (gust) governs with annular section modulus. f1 0.176 Hz |
| Capital cost | 4,466 USD/kW | 5,411 USD/kW | 29% of the workflow total is bottom-up |
| LCOE (FCR 6.76% real, OpEx 135 USD/kW-yr) | 108 USD/MWh | 117 USD/MWh | |

Table 2. Reference case results against the NREL Cost of Wind Energy Review: 2024 Edition fixed-bottom reference.

## Resource bases

The case file also holds named wind resource bases. `reference` (the
default) is the single 2023 year of buoy 44008 scaled by the long-term factor
1.07, as published in Table 2. `isd_44008_1984_2008` is 18 calendar years of
the same buoy from the NOAA Integrated Surface Database (136,706 hours, gaps
and processing in `src/digitalmodel/wind_energy/data/SOURCES.md`). It
replaces the wind of the energy calculation only, with no long-term factor
because the record is itself the long-term sample; the foundation, the
installation campaign and so the capital cost keep the 2023 year, where wind
and waves are paired hour by hour.

```bash
python -m digitalmodel.wind_energy --resource-basis isd_44008_1984_2008 --out multiyear.json
python examples/wind_energy/multiyear_resource.py multiyear.json checks.json
```

| Quantity | 2023 year x 1.07 | 18 years, all hours | Year to year (18 years) |
|---|---|---|---|
| Hub height mean wind speed | 9.34 m/s | 9.51 m/s | 8.44 to 10.36 m/s |
| Gaussian wake loss | 5.58% | 5.27% | |
| Net capacity factor | 46.4% | 47.8% | mean 47.5%, std 4.0 points, 42.0% to 53.4% |
| LCOE (FCR) | 107.6 USD/MWh | 104.4 USD/MWh | mean 105.6, std 8.6, 93.5 to 118.8 USD/MWh |

Table 3. Reference case on the single year and on the multi-year record;
stored results `examples/wind_energy/fixed_bottom_multiyear_results.json`.

| Case (multi-year basis) | Hub mean (m/s) | Net CF | LCOE (USD/MWh) |
|---|---|---|---|
| Base: shear exponent 0.10, anemometer 3.8 m | 9.51 | 47.8% | 104.4 |
| Shear exponent 0.14 | 11.01 | 53.2% | 94.8 |
| Anemometer height 5.0 m | 9.25 | 46.3% | 107.8 |
| Only the 9 years with at least 90% of hours (mean of years) | | 49.9% | 100.5 |

Table 4. Sensitivities of the multi-year basis
(`examples/wind_energy/fixed_bottom_multiyear_checks.json`).

Limits of the multi-year basis:

- The year-to-year spread includes any change of hull or anemometer height
  over 1984 to 2008; that history is not established (NDBC station history not
  readable). The years 1988 to 1992 average 7.1 m/s at the anemometer against
  5.8 to 6.6 m/s in 1984 to 1987; the record alone cannot separate climate from
  a sensor change.
- Each year is the mean over its recorded hours. Where gaps fall in one season
  the year mean departs from the mean of its monthly means by up to 0.38 m/s
  (1998: 5.90 against 6.28 m/s), so the year-to-year spread is partly a gap
  effect.
- Shear: no open measured offshore wind profile was readable from the session
  that built the basis (the NREL OEDI data lake lists none; FINO and lidar
  buoy hosts were not reachable). The shear exponent 0.10 is therefore not
  compared with a measured profile; Table 4 gives its effect.

## Cost bases

The case file holds named cost bases. `reference` is the case as published
(Table 2) and is the default; `quantities` builds more of the capital cost
from quantities. Select one with `--cost-basis NAME` or
`run(cfg, cost_basis=NAME)`; the stored result of the second is
`examples/wind_energy/fixed_bottom_quantities_results.json`.

```bash
python -m digitalmodel.wind_energy --cost-basis quantities --out quantities.json
```

The `quantities` basis changes these items and keeps every other input:

- Offshore substation: the NREL 2024 allowance (243 USD/kW) is replaced by
  NREL ORBIT `OffshoreSubstationDesign` (orbit-nrel 1.3.1). For 600 MW it
  gives one substation with three 230 MW transformers, a 2,941.5 t topside,
  a 1,176.6 t substructure and a 411.8 t pile. Transformers, shunt reactors,
  switchgear, topside structure and substructure are priced from these
  quantities; the topside design lump sum (193.14 million USD per HVAC
  substation in ORBIT's `common_costs.yaml`), the ancillary systems and the
  land assembly factor remain allowances.
- Installation port: the monthly port rate (2,498,449 USD per month) times
  the months of all six campaigns (18.9 months), as ORBIT
  `InstallPhase.port_costs` charges it. Campaigns that overlap each pay rent.
- Offshore substation installation: the heavy lift vessel and one feeder, with
  the steps of ORBIT `OffshoreSubstationInstallation`.
- Scour protection placement: rock mass per pile from the pile diameter (ORBIT
  `ScourProtectionDesign`; 4,113 t at 9.3 m), two piles per trip. The rock
  itself stays in the 25 USD/kW allowance.
- Crews ashore: hours of the port, landfall and onshore cable crews at the
  employer cost of construction labour (BLS, December 2023). Crew sizes and
  progress rates come from a public construction plan for an Atlantic coast farm
  (Vineyard Northeast, Appendix II-A). They are planning values for a larger
  project; the onshore route is ORBIT's default 3 km.
- Onshore substation construction: ORBIT's rate per substation. The same plan
  gives 20 people for 33 months, which is 5.3 million USD of labour at 46.50
  USD per hour against 5.2 million USD (2024) from ORBIT.

ORBIT rates are 2024 USD and take the same CPI factor (0.97135) to 2023 USD
as the other ORBIT rates in the case.

| Quantity | reference | quantities |
|---|---|---|
| Share of capital cost built from quantities | 29.2% | 31.8% |
| Offshore substation | 243.0 USD/kW (allowance) | 468.0 USD/kW (138.8 from quantities) |
| Installation | 295.9 USD/kW (vessels only) | 406.5 USD/kW |
| Capital cost | 4,466 USD/kW | 4,879 USD/kW |
| LCOE (fixed charge rate) | 107.6 USD/MWh | 114.5 USD/MWh |
| LCOE (discounted cross-check) | 103.7 USD/MWh | 110.2 USD/MWh |

Table 5. Reference and quantities cost bases, 2023 USD. Energy and foundation
quantities are the same in both.

### Installation against the NREL 2024 reference

| Component | Workflow, USD/kW | NREL 2024, USD/kW | Difference |
|---|---|---|---|
| Turbine installation | 67.7 | 112 | -44.3 |
| Substructure and foundation installation | 97.4 | 172 | -74.6 |
| Array cable installation | 49.1 | 226 | -176.9 |
| Export cable installation | 80.0 | 305 | -225.0 |
| Offshore substation installation | 3.0 | 15 | -12.0 |
| Mobilisation | 15.1 | not shown | |
| Port rent | 76.3 | not shown | |
| Port, landfall and onshore cable crews | 9.5 | not shown | |
| Total in the NREL scope | 398.1 | 830 | -431.9 |
| Onshore substation construction | 8.4 | outside | |

Table 6. Installation in the quantities basis against NREL/PR-5000-91775
slides 37 and 65. The NREL cable rows are differences between its total and
its supply lines (477 - 251 and 532 - 227).

Cables carry 402 of the 432 USD/kW difference on vessel time alone. Port rent, crews and
onshore works add 94 USD/kW in all and do not explain the gap. NREL does not
publish the cable campaign behind its figure, so no cause is claimed here. No
rate was adjusted towards the NREL total. The result lists what is not priced
under `installation.not_priced`: offshore technicians above the vessel crew
(an input, because no public head count per operation was found), support
vessels, the landfall drilling rig, onshore cable supply and plant, route
clearance and cable protection.

The rise in capital cost comes mainly from ORBIT's HVAC topside design lump
sum, which alone (187.6 million USD in 2023 USD, 312.7 USD/kW) exceeds the
whole NREL 2024 substation allowance (145.8 million USD). The quantities
basis therefore does not reproduce the NREL substation figure; the
difference is between two public NREL sources, not a result of the sizing.

Items that keep an allowance, and the evidence a build-up still lacks:

- Turbine (1,770 USD/kW): no public cost per unit of a turbine quantity in
  the sources used; NREL and ORBIT give USD/kW only.
- Scour protection (25 USD/kW): ORBIT computes the rock mass from the pile
  diameter, but has no default rock rate; its example configurations use
  40 USD/t with no price year.
- Substation pile steel: ORBIT's `oss_pile_cost_rate` is 0 USD/t, so the
  411.8 t of pile carry no cost in either basis.
- Development and lease (290 USD/kW): ORBIT gives lump sums per project,
  not quantities.
- Onshore substation equipment and the onshore transmission line: not priced
  in either basis. ORBIT prices the equipment per export cable, but needs its
  reactive compensation calculation, which this package does not have; its line
  formula states no money year.
- Soft costs (contingency, financing, insurance, commissioning,
  decommissioning): fractions of hard cost in both bases.

## Validation

- Horns Rev 1, 270 deg +/- 2.5 deg at 8 m/s (UpWind WP8, Riso-R-1765, Table 11):
  with a Gaussian direction spread of 5 deg standard deviation (chosen to match
  this row, so a calibration rather than an independent check) the Gaussian
  model matches the measured row efficiencies to an RMS error of 0.036 and the
  Jensen model 0.052. With the +/- 2.5 deg bin only, the second turbine reads
  0.50 against 0.67 measured.
- Lillgrund, a farm not used for tuning (`wake_validation.py`; measured row
  power from the PyWake 2.6.5 validation data, MIT licence, see
  `data/SOURCES.md`): 48 SWT-2.3-93 turbines at 3.3 D and 4.3 D spacing, free
  stream 9 m/s, directions 105, 120, 207 and 222 deg +/- 2.5 deg, two rows
  each, 48 measured downstream turbines. With the constants tuned to Horns
  Rev 1 unchanged (k 0.027 Gaussian, 0.04 Jensen, direction spread 5 deg), the
  RMS error of the power ratio is 0.132 for the Gaussian model (mean error
  +0.056, power over-predicted) and 0.094 for Jensen (mean error -0.010),
  against 0.036 and 0.052 at Horns Rev 1. The largest errors are in the
  207 deg rows, which run at an angle through the farm: the Gaussian model
  gives 0.57 at the last turbine of row D against 0.28 measured. The
  standard error of each measured mean is 0.004 to 0.019.
- Sensitivity only (the reference case keeps its constants): over direction
  spreads of 0 to 10 deg the Lillgrund error is lowest at 5.5 to 6 deg, 0.131
  Gaussian and 0.090 Jensen. Refitting k at 5 deg gives 0.115 (Gaussian,
  k 0.020) and 0.091 (Jensen, k 0.032). On a grid of spread (1 deg steps)
  and k (0.005 steps) the lowest errors are 0.104 (Gaussian, 8 deg,
  k 0.015) and 0.083 (Jensen, 6 deg, k 0.030). No value of the direction
  spread brings the Lillgrund error to the Horns Rev level, so the shortfall
  is not a direction-spread calibration. Its cause (superposition, ambient
  turbulence, the near-wake form at 3.3 to 4.3 D) is not established by this
  comparison.
- Arany et al. (2017) worked example, section 3.3.1: 50-year wind 35.7 m/s,
  gust 8.1 m/s and gust thrust 1.63 MN reproduced.
- Morison inertia load against the closed form rho Cm (pi D^2/4) g H tanh(kh)/2
  within 0.5%.
- Rayleigh frequency of a uniform cantilever with tip mass within 2% of the
  closed form. For the IEA 15 MW support structure (uniform 50.000 mm wall,
  E = 210 GPa) the screen gives 0.151 Hz against the published 0.17 Hz, about
  11% low; the frequency criterion is therefore applied with a stiffness
  shortfall, which adds steel when frequency governs.
- NREL's 117 USD/MWh is reproduced as 116.6 USD/MWh by the fixed charge rate
  function from the published capital cost, operating cost and net energy.

## Not yet covered

In the reference basis: fatigue, soil capacity and dynamic amplification (the
`foundation` basis has them, see `monopile-checks.md`). In every basis: pile
driving, buckling,
nonlinear (stream function) wave kinematics, tower and rotor dynamics (an
aero-servo-elastic solver such as OpenFAST), substation design (an allowance
in the reference basis; ORBIT sizing in the quantities basis), long-term correction against a
reanalysis, atmospheric stability in the shear profile, and blockage.

Notes: the Gaussian wake model uses root-sum-square superposition, as the
Jensen model does (the original paper sums deficits linearly). The ORBIT 66 kV
630 mm2 cable rate is the library value (650,000 USD/km); ORBIT's 2024 cost
table lists 483,084 USD/km. The power and thrust table is the current IEA
repository version (241.35 m rotor) while masses and the 240 m rotor come from
the 2020 report; the difference is about 1% on thrust.

## Sources

Listed in `src/digitalmodel/wind_energy/data/SOURCES.md` and in the YAML case
file next to each input.
