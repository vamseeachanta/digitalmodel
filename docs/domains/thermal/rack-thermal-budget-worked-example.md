# Rack thermal budget: loss-of-cooling worked example (#8059)

`digitalmodel.thermal.rack_thermal_budget` gives the time for the liquid loop to reach a trip
temperature after the liquid cooling stops. The values below come from the regression inputs
`BASE` in `tests/thermal/test_rack_thermal_budget_8059.py`, with
`thermal_mass_j_per_k=2e6` and `trip_temp_c=60`. `tests/thermal/test_rack_thermal_budget_8059.py`
reads this table and checks every printed value against the function.

## Inputs and hand calculation

- Liquid leg: 10 nodes × 10,000 W × 0.8 capture = 80,000 W per rack.
- Water at the 30 °C inlet: density 995.649 kg/m³, cp 4179.82 J/(kg K); flow 120 L/min = 0.002 m³/s.
- Return temperature: 30 + 80,000 / (995.649 × 0.002 × 4179.82) = 39.611610203 °C.
- Adiabatic time (UA = 0): 2,000,000 × (60 − 39.611610203) / 80,000 = 509.709745 s.
- With heat loss: t = −(C/UA) ln(1 − (T_trip − T0) UA / P_liq), evaluated with `log1p`.

## Time to trip

| UA (W/K) | Time to trip (s) |
|---:|---:|
| 0 | 509.710 |
| 1e-13 | 509.710 |
| 1e-12 | 509.710 |
| 1e-9 | 509.710 |
| 500 | 545.238 |

Table 1: time to trip; each printed value is the function result rounded to three decimals.

Before #8103 the solver used `log(1 − x)`, which loses the digits of a small x. On those
inputs it returned 509.814 s at UA = 1e-9 W/K, 444.089 s at 1e-12 W/K and −0.0 s at
1e-13 W/K. The pull request text of #8103 printed 509.700 s for the adiabatic case and
509.592 s for the 1e-9 W/K case; both were transcription errors, and the values above replace them.
