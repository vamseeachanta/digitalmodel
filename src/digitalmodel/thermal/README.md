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
