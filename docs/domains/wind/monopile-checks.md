# Monopile soil, fatigue and tapered-wall checks

Module: `src/digitalmodel/wind_energy/monopile_checks.py`. Tests with a hand
calculation per check: `tests/wind_energy/test_monopile_checks.py`. Stored
result: `examples/wind_energy/fixed_bottom_foundation_results.json`.

```bash
python -m digitalmodel.wind_energy --cost-basis foundation --out foundation.json
```

The sized pile satisfies the strength, frequency, lateral and axial criteria
and does not satisfy the wave fatigue criterion: design fatigue factor times
damage is 14.6 against a limit of 1.0 (DNV-OS-J101 Sec. 7 J500). Its cost is
therefore the cost of a pile that still needs a fatigue solution. The
`reference` basis and the results published from it are unchanged.

## Checks

| Check | Criterion | Source |
|---|---|---|
| Tapered wall, 5 m cans | Bending plus axial stress against fy / 1.10; API minimum wall | DNV-OS-J101 (October 2007, amended December 2008) Sec. 7 C103; can length from NREL/TP-5000-75698 Table 4-2 |
| Lateral capacity, ULS | Cyclic p-y resistance, force and moment balance of a rigid pile; 1.15 on tan(phi), 1.25 on undrained strength | J101 Sec. 10 C106, C202, C204 (1); App. F B200, B300 |
| Pile head rotation | Beam on nonlinear springs, characteristic loads; the limit is an input | J101 Sec. 10 C204 (2), C206 |
| Axial capacity, ULS | API capacity / 1.25 | API RP 2GEO (2011) Sec. 8.1; J101 Sec. 10 C107 |
| Wave fatigue | Miner sum x design fatigue factor <= 1.0 on S-N curve D at the girth welds | J101 Sec. 7 J400 to J700, Tables J1 and J2; App. C |

Table 1. Checks, criteria and clauses. DNV-ST-0126 and later editions of J101
are not held; nothing is cited from them.

Functions reused: `geotechnical.lateral_soil_response`, `geotechnical.py_curves`,
`geotechnical.piles.axial_capacity`, `fatigue.sn_library`, `fatigue.scf_library`
and `fatigue.damage`.

Inputs without a default: soil strengths, p-y modulus, S-N curve, design
fatigue factor and first-mode damping. The rotation limit and the wind moment
ranges are optional; without them the result gives the value and no verdict.

## Result

| Quantity | reference | foundation | foundation, fatigue sets the wall |
|---|---|---|---|
| Diameter | 9.3 m | 8.6 m | 6.2 m |
| Wall | 102.000 mm, constant | 93.000 to 126.000 mm | 69.000 to 230.000 mm |
| Embedment | 41.85 m (4.5 D) | 35.0 m | 35.0 m |
| Mass per pile | 2,102 t | 1,852 t | 2,268 t |
| First frequency | 0.176 Hz | 0.168 Hz | 0.157 Hz |
| Lateral utilisation (limit 1.0) | not checked | 0.90 | 0.93 |
| Axial utilisation (limit 1.0) | not checked | 0.54 | 0.86 |
| Pile head rotation, characteristic extreme load | not checked | 0.47 deg | 0.63 deg |
| Design fatigue factor x wave damage (limit 1.0) | not checked | 14.6 | 0.99 |
| Share of capital cost built from quantities | 29.2% | 28.3% | 29.7% |
| Capital cost | 4,466 USD/kW | 4,394 USD/kW | 4,514 USD/kW |
| LCOE (fixed charge rate) | 107.6 USD/MWh | 106.4 USD/MWh | 108.4 USD/MWh |

Table 2. Reference case with and without the checks, 2023 USD. The last column
sets `fatigue_sets_wall: true`.

The share falls in the `foundation` basis because the monopile line was already
built from quantities and the tapered, shorter pile weighs less.

The last column is a sensitivity and not a design. A 230.000 mm wall at 6.2 m
diameter is the outcome of the search and has not been checked for fabrication
or driving. Between 8.0 and 12.0 m the same option gives 2,868 to 3,271 t.

## Limits

- Fatigue: J101 Sec. 7 J306 asks for a time domain analysis when the natural
  period is above 2.5 s. The period here is near 6 s, so the frequency domain
  value is a screening result. Damage comes mostly from waves that excite the
  first mode, so it depends strongly on the damping: 9.4% in operation and
  1.0% parked, both from one published study of the same turbine on another
  pile. The turbine runs in 86.5% of the hours of the record.
- Waves and bending are taken in one plane. Directional spread lowers the
  damage; a wave across the rotor plane meets less damping and raises it.
- Wind turbulence fatigue is not calculated; it needs an aero-elastic load set.
  It adds to the wave damage.
- The soil is the OC3 sand profile, not a survey of the site. Its source stops
  at 36 m, and the sizing does not go deeper. The relative density class is an
  assumption and enters the axial check only.
- The p-y curves come from small piles and are not calibrated at monopile
  diameter (J101 Sec. 10 C103).
- The first frequency keeps the fixity depth of the reference case (3.5 D).
- Permanent rotation is not established; accumulated tilt under cyclic load is
  not calculated. J101 Sec. 10 C206 gives 0.5 deg total only as an example.
- Shell buckling and driving fatigue are not checked. Scour is not included.
