# openpile matched cases (pilot P15, #5773)

**Keep openpile as an optional out-of-process cross-check.** The sand
and clay comparisons support keeping the existing digitalmodel solvers.
The largest sand head difference at 1 to 10 MN is 0.83 %. The 10 kN case
shows the effect of openpile's spring spacing. Since this pilot began,
digitalmodel has added PISA springs (#7394, #7436) and beam terms (#7492).
The Cowden check below covers the lateral spring only.

Scope: openpile 1.0.3 (PyPI, GPL-3.0) installed only in the worker sandbox
and run through `scripts/oss_pilots/geotech_gpl_worker.py` in a separate
interpreter (#5834). Executable cases:
`tests/geotechnical/test_openpile_matched_cases.py`. These tests skip unless
`DIGITALMODEL_GPL_PYTHON` names an interpreter with openpile 1.0.3. The hand
calculations in that module run in every test session.

## Already on main before this pilot (#5834)

- Matlock (1970) static curve, openpile `matlock_1970` against `soft_clay_py`,
  4 depths: within 2 % of pu.
- Free-head clay pile, FB-MultiPier vs LPILE Example 2-3 and an 8 m monopile,
  openpile `API_clay` model against `solve_lateral_pile`.
- Axial API RP 2GEO capacity against groundhog.

This pilot adds the API sand springs, openpile's `api_clay` curve at depth, a
sand pile against a closed form, Euler-Bernoulli matching, and PISA.

## Comparison

| # | Quantity (same input) | digitalmodel | openpile 1.0.3 | Reference | Which is right |
|---|---|---|---|---|---|
| 1 | API sand p-y, phi 30/35/39 deg, D 3 m, gamma' 10 kN/m3, k 33.93 MN/m3, z 1, 3, 6, 12, 20 m: 15 static and 15 cyclic curves; one more cyclic curve at phi 35 deg, z 6 m, k 16 MN/m3 | `lateral_soil_response` with C1..C3 from `reese_sand_coefficients(phi, 0.4)` | `py_curves.api_sand` | Hand calc phi 35 deg: C1 2.9704, C2 3.4192, C3 = 49.97946 + 3.81399 = 53.793 (Shen et al. 2023, eq. 2); z 6 m: pu 1684.8 kN/m (shallow; deep 9682.8 kN/m), static A 1.4, A pu 2358.7 kN/m; cyclic A 0.9, A pu 1516.3 kN/m | Both equal to the hand values, static and cyclic. Max difference under 1e-6 of A pu at all 31 curves (openpile float32) |
| 2 | API soft clay p-y, Example 2-3 soil and monopile soil, z 0.5 to 30 m | `soft_clay_py` (exponent 1/3); API table | `py_curves.api_clay` (behind `API_clay`) | Matlock (1970): p/pu = 0.5 (y/y50)^(1/3); API RP 2GEO table 0.23, 0.33, 0.50, 0.72, 1.00 at y/y50 0.1, 0.3, 1, 3, 8 ('assumed': main's `API_CLAY_STATIC_TABLE`, not checked against the paid standard) | pu identical at all depths. openpile codes exponent 0.33: 0.2339 and 0.7185 at 0.1 and 3 y50 against Matlock 0.2321 and 0.7211. Largest gap at the sampled points 0.26 % of pu (3 y50); analytic gap approaches 0.69 % just below 8 y50. Matlock's 1/3 rounds to every table entry; openpile's 0.3361 at 0.3 y50 rounds to 0.34, not 0.33. digitalmodel follows the published exponent |
| 3 | Sand pile, Shen et al. (2023) D 3 m inputs without scour, 10 kN at head 3 m above mudline | Mudline 4.430e-5 m, head 6.722e-5 m | Mudline 4.494e-5 m (Euler-Bernoulli), +1.6 % more with Timoshenko | Matlock and Reese (1960) long pile, T 4.789 m, L/T 5.01: mudline 4.435e-5 m, head 6.729e-5 m | digitalmodel -0.12 %. openpile +1.3 %: its `Model` builds 15-point springs, so the first chord is tanh(4/14)/(4/14) = 0.9736 k z (2.6 % softer). Extrapolating the closed form to L/T = 4.985 with that softer n_h gives 4.500e-5 m (+1.46 %); openpile is -0.13 % from it |
| 4 | Same pile, 1, 5, 10 MN | Head 6.751e-3, 3.692e-2, 9.116e-2 m; Mmax 6050, 31923, 70977 kN m | Head 6.807e-3, 3.707e-2, 9.131e-2 m; Mmax 6054, 31933, 70964 kN m | No published p-y response without scour | Head within 0.83 % (-0.83, -0.41, -0.17 %), moment within 0.056 % (-0.056, -0.031, +0.018 %), openpile as denominator. The head gap falls as the load rises (item 3 cause) |
| 5 | Clay pile, Example 2-3 (Euler-Bernoulli) | 1.987 in, 138.0 kip-ft at 17.1 ft | 2.026 in, 136.4 kip-ft at 16.5 ft | Plot readings (Figure 2.3): 2.0 to 2.1 in, about 137 kip-ft at 17 to 18 ft | Neither lies wholly inside the plot readings: digitalmodel's deflection is 0.013 in below 2.0 in; openpile's peak depth is 0.5 ft shallower than 17 ft. Both lie within this comparison's engineering tolerance: deflection and moment within 3 % of the readings (1.940 to 2.163 in; 132.9 to 141.1 kip-ft), peak depth within 1 ft (16 to 19 ft; openpile's 0.5 m nodes resolve depth to 0.82 ft) |
| 6 | Clay monopile 8 m, 1 and 4 MN, API table form | Mudline 9.133e-3, 4.445e-2 m | 9.003e-3, 4.336e-2 m (Euler-Bernoulli) | Not published | +1.5 % and +2.5 %: openpile's 0.2339 and 0.3361 points are stiffer than the table's 0.23 and 0.33 (table values 'assumed', see row 2). Moments within 0.1 % |
| 7 | PISA Cowden clay p-y, D 8 m, su 100 kPa, G0 50 MPa, z 1 to 30 m | `pisa_cowden_clay_py` gives 3.9806 at the hand point | `py_curves.cowden_clay` | Hand evaluation of the published conic (Byrne et al. 2020). At z/D 0.5, x = 0.1 x_u: p/(su D) 3.9806 | openpile equals the conic to 1e-4 at every point. Constants (x_u 241.4; k 10.6 - 1.650 z/D; n 0.9390 - 0.03345 z/D; y_u 10.7 - 7.101 exp(-0.3085 z/D)) match the second-stage values recorded from Byrne et al. Table 4 in #8603 |
| 8 | PISA m-theta, H_B and M_B springs: Cowden (D 8 m, su 100 kPa, G0 50 MPa, z 4 m, L 32 m) and GDSM (Dr 75 %, D 8 m, L 32 m; m-theta at z 4 m, sig 40 kPa, G0 60 MPa, p 500 kN/m; base at sig 320 kPa, G0 150 MPa) | `pisa_cowden_clay_mt/hb/mb`, `pisa_dunkirk_sand_mt/hb/mb` through `pisa_spring_difference` | `mt_curves`, `Hb_curves`, `Mb_curves` | Hand: Cowden m-theta m_u 1702.56 kN m/m at 3.87852e-4 rad; GDSM M_B 30597 kN m at 0.095765 rad | All six springs agree within 4e-8 of the ultimate resistance at openpile's 20 points (float32) |

Table 1. Matched cases. Lengths in m unless stated; Example 2-3 in its
published imperial units. Tests: `test_openpile_matched_cases.py`.
The openpile values in rows 3 to 6 are from the worker's own runs of
openpile 1.0.3 (Python 3.11); CI does not run them, because the `gpl` tests
skip without the worker. `test_openpile_report_values_at_printed_precision`
pins them at the printed precision when the worker is present.
Case 6 uses the `monopile` inputs from `test_crosscheck_open_source.py`,
with `curve="api_table"` and `element_type="EulerBernoulli"`.

The comparison checks the published openpile 1.0.3 implementation and
the repository's source records. These include the Shen benchmark inputs,
the Example 2-3 readings and the Cowden Table 4 regression
(`test_pisa_cowden_byrne2020_7317.py`). Independent confirmation from
the original paper pages and plot, and exact API edition and clause
conformance, are **not established** in this review.

## Findings

- No error was found in digitalmodel's p-y or Winkler code. No issue was
  opened.
- openpile `api_clay` uses the exponent 0.33 instead of 1/3. At its sampled
  points the deviation from Matlock (1970) is about 0.26 % of pu (0.2636 %, at 3 y50);
  the analytic deviation approaches 0.69 % of pu just below 8 y50, where the
  function changes from 0.993 pu at 8 y50 to pu above it. In these two
  cases the float32 sample at 8 y50 rounds up, so the sampled value is pu.
- openpile samples the API sand tanh backbone at equal steps up to
  4 A pu/(k z) for the depths here (z >= 0.1 m). Its `Model` requests 15 points (`construct.py`, `spring_dim`),
  not the 20 that `py_curves.api_sand` returns on its own. The secant
  stiffness of the first step is tanh(4/14)/(4/14) = 0.9736 of k z, 2.6 %
  low. This raises small-load mudline deflection by 1.3 % against the closed
  form (case 3). `test_openpile_model_builds_15_point_sand_springs` reads the
  springs the model builds at all 48 element bottoms below the mudline
  (0.5 to 24 m); the worker raises on a failed first spring point rather
  than skipping the node. Every curve comparison first requires the
  requested number of finite (y, p) pairs: 20 for sand and PISA, 8 for clay.
- openpile defaults to Timoshenko elements. The existing adapter
  `openpile_lateral_head` passes a fixed 50.000 mm wall and Poisson ratio 0.2. Its
  shear deformation therefore belongs to a section the case does not define.
  The adapter now accepts `element_type="EulerBernoulli"` to match
  `solve_lateral_pile`. The default is unchanged, so existing numbers do not
  change.
- openpile `API_sand` fixes K0 = 0.4 in C1 and C3 and, unless k is given,
  uses its own quadratic fit of k against phi. The matched cases pass k
  explicitly.

## Recommendation and reasons

1. **Use the implemented PISA springs for the comparison.** The Cowden
   parameters in `pisa_py.py` are pinned to Byrne et al. (2020), Table 4,
   second stage, p. 1040 (#8603). At z/D = 0.5 and x = 0.1 x_u the conic
   gives p/(su D) = 3.9806 in the hand calculation and both programs.
2. **Keep it as an optional out-of-process cross-check.** For API sand and
   clay p-y, openpile agrees with digitalmodel within the bounds in Table 1.
   It replaces nothing, and digitalmodel is the closer of the two to the
   published and closed-form values (cases 2 and 3).
3. **Do not adopt it as a runtime adapter.** Running GPL libraries only in a
   separate process is project policy (`crosscheck.py`, #5834), not a GPL
   prohibition: GPL-3.0 permits running the program (section 2) and sets
   conditions on conveying a covered combined work (section 5(c)). The policy
   keeps the distributed MIT package free of those conditions. openpile 1.0.3
   requires `numpy<2.0` and an unversioned `numba`. digitalmodel also requires
   `numpy<2.0.0` today, so there is no NumPy conflict now; openpile's bound
   would block the planned NumPy 2 migration (`pyproject.toml`, metocean
   extra). The worker's `numba<0.60` is the worker's own constraint, not
   openpile's. openpile's curves are float32, and two discretisation choices
   (cases 2 and 3) differ from the published forms.

The four-component Dunkirk sand run reproduces the published 1D model of
Burd et al. (2020) Table 7 (piles C1 and C4, DR 75 %): C1 within 0.17 % and
C4 1.43 % (H_sd) and 1.66 % (H_ult) stiffer, with the Euler-Bernoulli beam
against the paper's Timoshenko elements
(`test_pisa_dunkirk_burd2020_table7_5773.py`). **Not established** is the
response of a PISA monopile against a field test or the 3D finite element
calibration data; it needs that data. The Dunkirk constants were
read from Burd et al. (2020) Table 6 in #8685, and row 8 compares the m-theta,
H_B and M_B springs.

## Accepted inputs

`openpile_sand_head` and `openpile_sand_springs` check every case value
openpile uses before the worker starts: diameter, embedded length, EI, gamma'
and k must be finite and positive, phi in (0, 90) degrees, the head height
above the mudline finite and nonnegative, scour 0 and the wall under D/2. The
case's k0 must be exactly 0.4 (`API_SAND_K0`), because openpile `API_sand` has
no K0 input and fixes K0 = 0.4; any other k0, or NaN or None, is refused
rather than run as different soil. A missing k is refused; openpile itself
would replace it by its own phi fit (38,625.8 kN/m3 at phi = 39 deg, against
the case's 33,930.9). Python and NumPy integers and floats are accepted;
bool, NaN, inf, None, strings and NumPy values of any other dtype
(np.timedelta64, np.datetime64) are refused with ValueError. The mesh size and
scour top width are not used: openpile meshes by `coarseness`, and the scour
width matters only when scour is above 0. Inside (0, 90) degrees openpile
1.0.3 itself accepts phi only in [15, 45]; outside that the worker fails and
the adapter raises RuntimeError. `api_sand_curve_difference` checks phi the
same way and sends it as a float. The standalone sand curve lacks the
soil model's additional [15, 45] degree restriction.

Both head adapters round elevations to millimetres and require positive
embedment after rounding. The clay and PISA adapters also convert finite
numeric inputs to Python floats before the worker starts. PISA uses depths,
diameters and lengths in m, stresses and moduli in kPa and Dunkirk relative
density in percent (45 to 90), with L/D from 2 to 6. The adapter checks the digitalmodel
calibration domain first. At Cowden z/D = 7, for example, k = 10.6 −
1.650 × 7 = −0.95. Openpile would silently replace the conic with a straight
line to the ultimate point.

## References

- Matlock, H. (1970). Correlation for design of laterally loaded piles in
  soft clay. OTC 1204, doi:10.4043/1204-MS.
- Matlock, H. and Reese, L.C. (1960). Generalized solutions for laterally
  loaded piles. J. Soil Mech. Found. Div., ASCE 86(SM5).
- Reese, L.C., Cox, W.R. and Koop, F.D. (1974). Analysis of laterally loaded
  piles in sand. OTC 2080.
- Byrne, B.W. et al. (2020). PISA design model for monopiles for offshore wind
  turbines: application to a stiff glacial clay till. Geotechnique 70(11),
  1030-1047. doi:10.1680/jgeot.18.P.255.
- Burd, H.J. et al. (2020). PISA design model for monopiles for offshore wind
  turbines: application to a marine sand. Geotechnique 70(11), 1048-1066.
- Shen, J. et al. (2023). J. Mar. Sci. Eng. 11(1), 183 (inputs in
  `data/geotechnical/benchmarks/shen2023_monopile_scour.yaml`).
- University of Florida Bridge Software Institute, FB-MultiPier p-y Modeling
  Comparison, Example 2-3 (see `tests/geotechnical/test_crosscheck_open_source.py`).
