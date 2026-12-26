# Thermal resistance hand check

Compare a steady CFD temperature with an independent estimate at the same heat load and fluid temperature. All lengths are in m, thermal conductivity in W/(m K), heat load in W, and resistance in K/W. Each convection result includes its correlation name, mean Nusselt number, heat-transfer coefficient, and the numerical validity checks. Out-of-range inputs raise `ValueError`.

## Worked example: duct-cooled heat sink

Ten straight fins divide a shrouded duct into eleven identical channels, each 5 mm wide, 25 mm high and 200 mm long. For one channel, the hydraulic diameter is `4 A_flow / P_wetted = 8.333 mm`. Assume smooth, fully developed flow with a bulk-fluid Reynolds number of 20,000 based on that diameter, Prandtl number 0.70, and fluid conductivity 0.026 W/(m K). Dittus-Boelter with hydraulic diameter approximates heat transfer in each rectangular channel.

Each fin is 1 mm thick with conductivity 200 W/(m K). The model treats the tips as insulated, all lateral fin faces as exposed, and the base as isothermal. The exposed base area between fins is `11 x 0.005 x 0.200 = 0.011 m2`. Take 25 deg C as the representative bulk-fluid temperature, 100 W as the heat rejected, and 0.20 K/W as an assumed junction-to-base resistance.

For an interface specified by an area-specific contact resistance (m²·K/W), divide that value by the contact area (m²) before passing it to `series_resistance`. For example, 0.0002 m²·K/W across 0.001 m² contributes 0.20 K/W.

```pycon
>>> from digitalmodel.thermal import lumped_network as net
>>> dh = 4 * (0.005 * 0.025) / (2 * (0.005 + 0.025))
>>> flow = net.dittus_boelter(20_000, 0.70, 0.026, dh, 0.200, fluid_mode="heating")
>>> round(flow.nusselt, 2), round(flow.h_w_m2k, 2)
(55.03, 171.69)
>>> sink = net.fin_array_resistance(
...     fin_count=10, exposed_base_area=0.011, height=0.025,
...     width=0.200, thickness=0.001, conductivity=200, h=flow.h_w_m2k)
>>> round(sink, 5)
0.06755
>>> round(net.node_temperature(25, 100, sink), 2)  # base, deg C
31.76
>>> round(net.node_temperature(25, 100, net.series_resistance(0.20, sink)), 2)
51.76

```

The hand calculation gives a fin efficiency of 0.7485 and an effective convection area of `0.011 + 10 x 0.7485 x 0.01005 = 0.08622 m2`. The base rises 6.76 K above the bulk fluid. Compare this rise with the CFD base-to-bulk temperature difference. A comparison using inlet temperature also includes downstream fluid warming.

For an external isothermal plate, the two plate functions return length-average coefficients using film-temperature properties. The turbulent function includes a laminar leading edge with transition at a local Reynolds number of 500,000.

The equations follow *Fundamentals of Heat and Mass Transfer*, 7th ed., chapters 3, 7 and 8. The mixed-plate correlation and its range are given in section 7.2.3, Eq. 7.38 and Table 7.7.

Eleven closed-form vectors for these relations are in `tests/fixtures/test_vectors/thermal/closed_form_thermal.yaml`. Their outputs were evaluated with Python `math` outside digitalmodel, and `tests/thermal/test_closed_form_thermal_vectors_161.py` checks the engine against them at a relative tolerance of 1e-12 (issue 161).

## Chilled-water plant sizing check (#8043)

At the assumed 1.5 m/s limit, the smaller load needs the larger pipe.
The temperature rise falls from 8.21 K to 4.42 K, so flow increases.
The 15 mm bore would reach 2.047 m/s in the second case. The 20 mm bore
leaves 0.349 m/s of margin.

| Time (s) | Cooling (W) | Supply → return (°C) | Published (kg/s) | Screen (kg/s) | Difference |
|---:|---:|---:|---:|---:|---:|
| 25,800 | 7,908 | 6.67 → 14.88 | 0.2301 | 0.229668 | −0.188% |
| 26,400 | 6,708 | 6.67 → 11.09 | 0.3620 | 0.361597 | −0.111% |

Table 1. Evaporator mass flow against the public EnergyPlus simulation in
[LBNL Buildings v12.0.0, IndirectAbsorptionChiller.dat, lines 446 and 456](https://github.com/lbl-srg/modelica-buildings/blob/v12.0.0/Buildings/Resources/Data/Fluid/Chillers/Validation/IndirectAbsorptionChiller/IndirectAbsorptionChiller.dat#L445-L456).
Use zero-based columns 2–5 for cooling duty, inlet, outlet and mass flow.
The evaporator outlet supplies the loop. The preceding point at 25,740 s
has a 15.30 °C inlet and exceeds the screen's 15 °C limit.

The [validation model, lines 152–160](https://github.com/lbl-srg/modelica-buildings/blob/v12.0.0/Buildings/Fluid/Chillers/Validation/AbsorptionIndirectSteam_EnergyPlus.mo#L152-L160)
identifies the EnergyPlus 9.2 example. The exact simulation build is
not established. The assumed comparison tolerance is ±0.3% of published
mass flow to allow for water property differences and rounded inputs.
The hand checks use the precision of the last digit shown in the tests.

### Hand calculation

Interpolate [NIST Chemistry WebBook SRD 69, water](https://webbook.nist.gov/cgi/fluid.cgi?ID=C7732185&Action=Page),
0.101325 MPa isobar, at the mean temperature. The 10 and 11 °C rows
give 4193.951 J/(kg K) and 999.62915 kg/m³ at 10.775 °C. The 8 and 9 °C
rows give 4197.0684 J/(kg K) and 999.79204 kg/m³ at 8.88 °C.

- At 25,800 s, 7908 / (4193.951 × 8.21) = 0.22966782 kg/s.
  Dividing by density gives 0.22975303 L/s after conversion.
- At 26,400 s, 6708 / (4197.0684 × 4.42) = 0.36159693 kg/s.
  The same conversion gives 0.36167215 L/s.

For the assumed loop, assign the entire load to IT, use 10 kW chillers,
0.30 L/s pumps and N+1 for each. One duty chiller plus one spare covers
both cases. Pump duty rises from one to two units, plus one spare.
Assume a 20 m round trip, Darcy factor 0.02, minor loss coefficient 4,
5 m fixed head and 75% pump efficiency. With flow Q in m³/s and bore D
in m, v = 4Q/(πD²), H = 5 + (0.02 × 20/D + 4)v²/(2g) and shaft power
is mass flow × g × H / 0.75, with g = 9.80665 m/s².

| Time (s) | Bore (mm) | Velocity (m/s) | Head (m) | Shaft power (W) |
|---:|---:|---:|---:|---:|
| 25,800 | 15 | 1.30014 | 7.64298 | 22.9521 |
| 26,400 | 20 | 1.15124 | 6.62178 | 31.3082 |

Table 2. Hand checks for the assumed loop. Published comparisons for
unit counts, hydraulics and power are not established.

Run `python -m pytest tests/thermal/test_chilled_water_plant_8043.py`.

Screening result. Verify with a qualified engineer before use.
