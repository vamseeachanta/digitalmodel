# Monopile lateral response after scour: p-y chain against a published FE case

Issue #5832, steps 1 to 3. Reproduce with
`PYTHONPATH=src python examples/geotechnical/monopile_scour_benchmark.py`.

## Result

With the 4.5 m local scour hole, the p-y chain gives head force within −3 % to +8 % of the published FE values at the head travel read from Fig. 6, 0.107 m to 0.538 m. That agreement holds only on the Fig. 6 readings. At the nominal Sec. 3.3 travel of 0.12 m to 0.60 m the head force is +3 % to +19 % above the published values (Table 4 below). Rotation at the scour base is within +1 % to +13 %. The small-displacement points of Fig. 14 agree within −12 % to +6 %. At 0.538 m head travel the chain gives 18.82 MN, against 19.41 MN read from Fig. 7. The post that prompted the issue quotes 19.30 MN.

Peak section shear does not reproduce. The positive peak is the head force in the free length, so it carries the head-force band above. The negative peak below the rotation point comes out 1.76 to 1.90 times the published value (−30.6 MN against −16.1 MN at 0.538 m). The p-y model therefore puts the maximum shear magnitude below the seabed, where the FE model has it at the head. The cause is not established. Two likely contributors:

- The p-y pile has a free toe. The FE pile carries a base shear of about −4.4 MN at the last step (Fig. 7) and a base moment.
- Between the scour base and the rotation point the API sand springs give more resistance than the FE soil at z/L_scour = 0.35, but less at 0.16. z is measured from the scour base and L_scour = 24 − 4.5 = 19.5 m (Shen Table 5 and Sec. 4.2). At 0.35, 6.825 m below the scour base and 14.325 m below the head, the FE P is 2.90 MN/m, Lin's model 6.75 MN/m and the local run 4.76 MN/m. At 0.16, 3.12 m below the scour base and 10.62 m below the head, the FE P is 5.53 MN/m, Lin's model 3.23 MN/m and the local run 2.64 MN/m. Shen Sec. 3.4 derives Table 5 P at a head displacement of 0.2D, 0.600 m, the fifth nominal step. The local run gives the same reactions to two decimals at 0.600 m and at the 0.538 m Fig. 6 reading of that step: 2.64 and 4.76 MN/m. The excess resistance therefore explains a larger reverse couple below only for the band near 0.35, and the deficit at 0.16 works the other way. The net effect is not established.

Shen et al. report no no-scour response for the D = 3 m pile. Their only no-scour FE run is the Sec. 3.1 calibration against a field test. The no-scour run is the chain's own prediction: 26.69 MN at 0.538 m. On that basis local scour lowers the head force at 0.538 m by 29 % and general scour by 42 %.

## Source and choice

Shen et al. (2023), J. Mar. Sci. Eng. 11(1), 183, doi 10.3390/jmse11010183, CC BY. The paper publishes the full input set, so it is used directly and the PISA fallback is not needed:

- Soil, Table 2: Mohr-Coulomb sand, γ' = 10.4 kN/m³, φ' = 39°, K0 = 0.4.
- Pile, Table 3: D = 3 m, t = 0.04 m, L = 24 m, equivalent solid modulus 21.5 GPa.
- Load path, Sec. 3.3: displacement control, 0.2D applied at the head in steps of 0.04D. For D = 3 m the nominal head travel is 0.12, 0.24, 0.36, 0.48 and 0.60 m.
- Geometry, Fig. 5b and Table 4: head D = 3 m above the original seabed. Conical hole, Sd = 4.5 m at the pile face, reaching the original seabed Sw = 6 m from the face.

The Table 5 soil resistances are tabulated values, taken at 0.2D = 0.600 m head travel (Sec. 3.4). All other published response values are digitised from Figs. 6, 7 and 14 at 300 dpi. Inputs and readings are in `data/geotechnical/benchmarks/shen2023_monopile_scour.yaml`, with read uncertainty ±0.003 m, ±0.2 MN and ±5 % on rotation.

Two head-travel series are recorded separately. The nominal input is k × 0.04D (Sec. 3.3). The head travel used in Tables 1 to 3 is Fig. 6 extrapolated to the head, 0.107 to 0.538 m. The gaps are 13, 23, 36, 44 and 62 mm, all larger than the ±3 mm read uncertainty. The cause is not established, and neither series is shown to be correct. A public post quotes an inferred 19.30 MN at 542 mm. That is 0.11 MN and 4 mm from the Fig. 6 reading, and 4 mm is outside the ±3 mm read uncertainty. The post's source reading and its uncertainty are not established.

## Model

- Backbones: API sand tanh p-y from `lateral_soil_response`. C1, C2 and C3 come from the closed-form Reese, Cox and Koop (1974) wedge and flow equations with K0 = 0.4. The backbones are sampled into `py_curves.Curve` and solved with `py_curves.solve_lateral_pile` on a 0.1 m mesh. A 0.05 m mesh changes head travel by less than 0.01 %.
- Subgrade modulus: 125 lb/in³ (33.9 MN/m³), the usual value for dense sand below the water table. The paper gives no p-y modulus. Halving or doubling it moves the 0.538 m head force by −7 % and +4 %.
- Scour: no springs above the scour base at the pile. Below it, each backbone uses the equivalent depth σ'v/γ'. `scour.post_scour_vertical_stress_kpa` sets out σ'v:
  - General scour: γ'z'.
  - Local scour: γ'z' plus the Boussinesq stress from the soil left above the scour base outside the hole.

## Results

| Head travel (m) | Published F (MN) | Local scour F (MN) | Diff | General scour F (MN) | No scour F (MN) |
|---|---|---|---|---|---|
| 0.107 | 5.77 | 6.25 | +8 % | 5.51 | 11.10 |
| 0.217 | 9.84 | 10.60 | +8 % | 9.28 | 16.66 |
| 0.324 | 13.38 | 13.79 | +3 % | 11.89 | 20.57 |
| 0.436 | 16.64 | 16.60 | −0 % | 14.01 | 23.99 |
| 0.538 | 19.41 | 18.82 | −3 % | 15.57 | 26.69 |

Table 1. Head force against head travel. Published: Shen et al. Fig. 7 (shear in the free length) and Fig. 6 (head travel).

| Head travel (m) | Published min shear (MN) | Local scour (MN) | Ratio | Depth below head (m) | General scour (MN) | No scour (MN) |
|---|---|---|---|---|---|---|
| 0.107 | −4.3 | −7.5 | 1.76 | 17.1 | −6.6 | −9.2 |
| 0.217 | −7.9 | −14.0 | 1.77 | 18.2 | −12.4 | −15.8 |
| 0.324 | −11.0 | −19.7 | 1.79 | 19.2 | −17.5 | −21.4 |
| 0.436 | −13.8 | −25.4 | 1.84 | 20.1 | −22.8 | −26.9 |
| 0.538 | −16.1 | −30.6 | 1.90 | 20.6 | −27.5 | −31.7 |

Table 2. Most negative section shear. The published minimum lies at about 21 m below the head (Fig. 7). The positive peak equals the head force in Table 1.

| Head travel (m) | Published (rad) | Local scour (rad) | Diff | General scour (rad) | No scour, at seabed (rad) |
|---|---|---|---|---|---|
| 0.107 | 0.0066 | 0.0075 | +13 % | 0.0073 | 0.0106 |
| 0.217 | 0.0136 | 0.0147 | +8 % | 0.0143 | 0.0197 |
| 0.324 | 0.0203 | 0.0214 | +6 % | 0.0207 | 0.0278 |
| 0.436 | 0.0278 | 0.0282 | +1 % | 0.0270 | 0.0358 |
| 0.538 | 0.0331 | 0.0341 | +3 % | 0.0325 | 0.0427 |

Table 3. Pile rotation at the soil surface at the pile face: the scour base with scour, the original seabed without. Published: slope of Fig. 6 at the scour base, 3 + 4.5 = 7.50 m below the head.

| Nominal head travel, Sec. 3.3 (m) | Fig. 6 head travel (m) | Gap (mm) | Published F (MN) | Local scour F at nominal travel (MN) | Diff |
|---|---|---|---|---|---|
| 0.12 | 0.107 | 13 | 5.77 | 6.86 | +18.9 % |
| 0.24 | 0.217 | 23 | 9.84 | 11.34 | +15.3 % |
| 0.36 | 0.324 | 36 | 13.38 | 14.74 | +10.2 % |
| 0.48 | 0.436 | 44 | 16.64 | 17.59 | +5.7 % |
| 0.60 | 0.538 | 62 | 19.41 | 20.05 | +3.3 % |

Table 4. Head force at the nominal Sec. 3.3 travel. Published F is plotted against the Fig. 6 travel, so this table shows the size of the travel ambiguity and is not an agreement claim. The first three rows fall outside the −5 %/+10 % band used in Table 1. At 0.36 m the upper limit is 1.10 × 13.38 = 14.718 MN and the run gives 14.739 MN, 21 kN over. At the Fig. 6 travel all five rows are inside the band (Table 1).

## Limits

These are static monotonic backbones. Cyclic loading, soil stress history after scour, pile-soil gapping, and base shear and moment at the toe are NOT_EVALUATED. The Boussinesq stress is an elastic half-space estimate. The head-stiffness lookup (step 5) is `head_stiffness_vs_scour` in `monopile_scour_lateral.py`. The PISA comparison (step 4, through openpile) remains open; it depends on #5773. The maximum bending moment is not compared: Shen et al. (2023) publish a moment profile only for the field-test validation pile without scour (Fig. 4b, 272.16 kN), and none for a scour case.
