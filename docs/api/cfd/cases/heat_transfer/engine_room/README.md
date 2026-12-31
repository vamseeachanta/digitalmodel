# Engine room ventilation: ISO 8861 against CFD

The bulk air temperature rise found by CFD is within 16 % of the
energy-balance hand calculation. Neither reaches the ISO 8861 design rise of
12.5 K. The reason is that the engines draw their combustion air from the
room, so 55 % of the supply air leaves through the engines and carries heat
with it. Air above the 12.5 K rise fills 0.32 % of the volume, and all of it
lies within 1 m of an engine surface. Radiation is off in this run. An fvDOM
radiation check was attempted and did not converge (see below), so the effect
of radiation is not yet established.

## Basis

| Item | Value | Basis |
|---|---|---|
| Engine room | 24.0 m long x 19.2 m wide x 12.0 m high box, no platforms | Assumed typical for a mid-size (Supramax class) bulk carrier |
| Main engine | Two-stroke, 9,000 kW MCR; block 8.1 x 3.0 x 7.2 m | Assumed |
| Gensets | 2 x 1,000 kWe, alternator efficiency 0.96; blocks 4.8 x 1.8 x 2.7 m | Assumed |
| Radiated heat | Main engine 1.2 % of MCR (108 kW); genset diesel 3.0 % of engine power (31.3 kW each) plus alternator loss P(1 - eta)/eta (41.7 kW each) | Order of the "heat radiation" lines in engine maker project guides; replace with maker data for a real ship |
| Total heat | 253.8 kW | Sum, ISO 8861 heat sources limited to these three items |
| Design air | 35 C outside, rise 12.5 K, rho 1.13 kg/m3, c 1.01 kJ/(kg K) | ISO 8861:1998 |
| Combustion air | 0.0023 kg/(kW s) two-stroke, 0.0020 kg/(kW s) four-stroke | ISO 8861 defaults when maker data are absent |
| Supply | 4 openings, 1.2 x 1.2 m, on the side shell at 3.0 to 4.2 m height, 44.97 kg/s total | ISO 8861 total q as computed before #6274 (39.80 m3/s, no cl. 5.3 deduction) |
| Engine intakes | Turbocharger and filter intakes on top of each engine draw room air (20.7 and 2 x 2.08 kg/s) | Combustion air not ducted |
| Exhaust | 2 openings of 2.4 x 2.4 m in the deckhead to the casing, total-pressure boundary | |
| Walls | Adiabatic, as in ISO 8861 | |

Table 1. Case basis.

ISO 8861 hand calculation:

- q_c = (20.7 + 2 x 2.083) / 1.13 = 22.01 m3/s (combustion air, q_dp + q_dg)
- q_h = 253.8 / (1.13 x 1.01 x 12.5) - 0.4 x 22.01 = 17.79 - 8.80 = 8.99 m3/s
  (heat evacuation air, ISO 8861 cl. 5.3 deduction of 0.4 (q_dp + q_dg) + q_b; no boilers)
- q = max(q_c + q_h, 1.5 q_c) = max(31.00, 33.01) = 33.01 m3/s (1.5 q_c governs)

The CFD run below predates the deduction (#6274) and imposes 39.80 m3/s,
the earlier q_c + q_h without it. The run has not been repeated at 33.01 m3/s;
the energy-balance comparators in Table 2 use the imposed 39.80 m3/s.

## Results

| Quantity | CFD | Hand calculation | Difference | Cause of difference over 10 % |
|---|---|---|---|---|
| Supply air (m3/s at 1.13 kg/m3) | 39.80 (imposed) | 33.01 (ISO 8861 with cl. 5.3 deduction) | +20.6 % | The run imposed the earlier hand value without the deduction (#6274); not rerun |
| Heat leaving with all outflows (kW) | 259.7 | 253.8 (input) | +2.3 % | |
| Casing exhaust rise (K) | 4.73 | 5.60 (energy balance, engines draw room air) | -15.6 % | Hot plumes rise into the genset intakes (rise 12.0 to 13.1 K) and leave there, so the casing air is cooler than the mixed mean |
| Casing exhaust rise (K) | 4.73 | 12.5 (ISO 8861 design, combustion air ducted to the engines) | -62 % | The ISO rise applies to the heat-removal air only. In this layout the combustion air also removes heat |
| Volume-mean rise (K) | 4.59 | 5.60 (fully mixed) | -18 % | Supply jets keep the lower level near ambient; heat concentrates in plumes above the engines |
| 95th percentile rise (K) | 5.67 | 12.5 (ISO 8861 limit) | below limit | |
| Volume above 12.5 K rise | 0.32 % | 0 % (fully mixed assumption) | | All of it within 1 m of an engine surface |
| Maximum rise (K) | 62.3 at the aft lower corner of the main engine | | | First air cell on a hot wall with wall functions. This is a near-wall value, not a room air temperature |

Table 2. Engine room CFD against the hand calculation, radiation off. Steady RANS (realizable k-epsilon), 196,592 cells of 0.3 m, 6,000 SIMPLE iterations.

Outflow temperatures (flux weighted): casing exhaust 39.7 C, main engine intake
40.3 C, genset intakes 48.1 and 47.6 C. Hot spots next to the gensets reach
31 to 45 K above ambient within 1 m of the casing. The upper level (7.5 to
9.5 m) has a mean rise of 4.6 K and a maximum of 11.4 K.

Volume-mean rise drift over the last 20 % of iterations is 0.18 K. The
2.3 % energy imbalance is the steady-state convergence error.

![Engine room temperature](results/radiation_off/engine_room_temperature.png)

## What the comparison means

ISO 8861 sizes the heat-removal air for a 12.5 K rise *on the assumption that
combustion air reaches the engines at outside temperature*. In this layout
the turbochargers draw room air, so all 39.8 m3/s carry heat and the bulk
rise is near 5.6 K. A real engine room with combustion air ducted straight to
the turbochargers would approach 12.5 K at the casing. The CFD adds what the
hand calculation cannot show: hot pockets beside the gensets and a plume rising
off the main engine.

## Radiation check (not established)

`make_case.py --radiation fvDOM` writes an fvDOM case (grey, 36 directions,
wall emissivity 0.9). The walls use a zero-net-flux condition, so radiation
absorbed by a wall returns to the air. The run started from the converged
radiation-off field (`MAP_FROM`) and diverged in the second iteration, with
wall flux relaxation 0.3 and qr relaxation 0.05. The intensity field from the
first, partly converged radiation solve gives wall fluxes that the 0.3 m
wall cells cannot carry. Next steps: converge the radiation solve fully
before coupling (`maxIter` 50, solver frequency 1 for the first iterations),
or use viewFactor surface-to-surface radiation, which suits a transparent
medium better. Engine maker radiated-heat figures already include the
radiant share, so the hand calculation does not change.

## Reproduce

```sh
NP=6 ./Allrun <run_dir> none 4000        # OpenFOAM resolved by ../common/openfoam_env.sh
# continue to 6000: python make_case.py <run_dir> --iters 6000, then mpirun -np 6 buoyantSimpleFoam -parallel
python analyze.py <run_dir> results/radiation_off
```

`results/radiation_off/` holds `results.json`, three slice CSVs and the plots.
`run_manifest.json` records hardware, OpenFOAM version, mesh size and wall time.
