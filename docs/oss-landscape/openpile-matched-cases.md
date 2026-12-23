# openpile matched cases (pilot P15, #5773)

**Recommendation: keep openpile as an optional out-of-process cross-check and
learn from it for PISA. It should not become a runtime adapter.** On every matched
API p-y case, openpile 1.0.3 and digitalmodel agree, or differ by a reason
traced to openpile's discretisation. digitalmodel already reproduces the
published and closed-form values used here. openpile adds one capability, the
PISA conic soil-reaction models. Its conic algebra matches the published form.
Its calibration constants are not established against the papers in this
pilot: the paper hosts were not reachable from the worker.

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
| 1 | API sand p-y, phi 30/35/39 deg, D 3 m, gamma' 10 kN/m3, k 33.93 MN/m3, z 1, 3, 6, 12, 20 m, static and cyclic | `lateral_soil_response` with C1..C3 from `reese_sand_coefficients(phi, 0.4)` | `py_curves.api_sand` | Hand calc phi 35 deg: C1 2.9704, C2 3.4192, C3 53.794; z 6 m: pu 1684.8 kN/m, A 1.4, A pu 2358.7 kN/m | Both equal to the hand value. Max difference 5e-8 of A pu (openpile float32) |
| 2 | API soft clay p-y, Example 2-3 soil and monopile soil, z 0.5 to 30 m | `soft_clay_py` (exponent 1/3); API table | `py_curves.api_clay` (behind `API_clay`) | Matlock (1970): p/pu = 0.5 (y/y50)^(1/3); API RP 2GEO table 0.23, 0.33, 0.50, 0.72, 1.00 at y/y50 0.1, 0.3, 1, 3, 8 | pu identical at all depths. openpile codes exponent 0.33: 0.2339 and 0.7185 at 0.1 and 3 y50 against Matlock 0.2321 and 0.7211. Largest gap 0.7 % of pu. digitalmodel follows the published exponent |
| 3 | Sand pile, Shen et al. (2023) D 3 m inputs without scour, 10 kN at head 3 m above mudline | Mudline 4.430e-5 m, head 6.722e-5 m | Mudline 4.494e-5 m (Euler-Bernoulli), +1.6 % more with Timoshenko | Matlock and Reese (1960) long pile, T 4.789 m, L/T 5.01: mudline 4.435e-5 m, head 6.729e-5 m | digitalmodel within 0.12 %. openpile +1.3 %: its 20-point linear sampling of tanh gives a first chord of 0.9855 k z |
| 4 | Same pile, 1, 5, 10 MN | Head 6.751e-3, 3.692e-2, 9.116e-2 m; Mmax 6050, 31923, 70977 kN m | Head 6.807e-3, 3.707e-2, 9.131e-2 m; Mmax 6054, 31933, 70964 kN m | No published p-y response without scour | Agreement within 0.8 % (head) and 0.06 % (moment). The gap falls as the load rises (item 3 cause) |
| 5 | Clay pile, Example 2-3 (Euler-Bernoulli) | 1.987 in, 138.0 kip-ft at 17.1 ft | 2.026 in, 136.4 kip-ft at 16.5 ft | Published figure readings: 2.0 to 2.1 in, about 137 kip-ft at 17 to 18 ft | Both within the figure-reading band |
| 6 | Clay monopile 8 m, 1 and 4 MN, API table form | Mudline 9.133e-3, 4.445e-2 m | 9.003e-3, 4.336e-2 m (Euler-Bernoulli) | Not published | +1.5 % and +2.5 %: openpile's 0.2339 and 0.3361 points are stiffer than the table's 0.23 and 0.33. Moments within 0.1 % |
| 7 | PISA Cowden clay p-y, D 8 m, su 100 kPa, G0 50 MPa, z 1 to 30 m | Not implemented | `py_curves.cowden_clay` | Hand evaluation of the published conic (Byrne et al. 2020). At z/D 0.5, x = 0.1 x_u: p/(su D) 3.9806 | openpile equals the conic to 1e-4 at every point. Constants (x_u 241.4; k 10.6 - 1.650 z/D; n 0.9390 - 0.03345 z/D; y_u 10.7 - 7.101 exp(-0.3085 z/D)) are openpile's; conformance with the paper's table is not established |

Table 1. Matched cases. Lengths in m unless stated; Example 2-3 in its
published imperial units. Tests: `test_openpile_matched_cases.py`.

## Findings

- No error was found in digitalmodel's p-y or Winkler code. No issue was
  opened.
- openpile `api_clay` uses the exponent 0.33 instead of 1/3, a deviation from
  Matlock (1970) of at most 0.7 % of pu below 8 y50. It also jumps from 0.993 pu
  to pu at 8 y50.
- openpile `api_sand` samples the tanh backbone at 20 equal steps up to
  4 A pu/(k z). The secant stiffness of the first step is 1.45 % below k z.
  This softens small-load response by about 1.3 % (case 3).
- openpile defaults to Timoshenko elements. The existing adapter
  `openpile_lateral_head` passes a fixed 50 mm wall and Poisson ratio 0.2. Its
  shear deformation therefore belongs to a section the case does not define.
  The adapter now accepts `element_type="EulerBernoulli"` to match
  `solve_lateral_pile`. The default is unchanged, so existing numbers do not
  change.
- openpile `API_sand` fixes K0 = 0.4 in C1 and C3 and, unless k is given,
  uses its own quadratic fit of k against phi. The matched cases pass k
  explicitly.

## Recommendation and reasons

1. **Learn from it for PISA.** PISA is the only capability openpile adds. A
   digitalmodel conic and the Cowden and Dunkirk constants should be written
   from the published papers (Byrne et al. 2020; Burd et al. 2020, both
   CC-BY). They should be checked against the papers' own tables and
   calibration-pile responses before any use. openpile then serves as a
   second implementation (case 7).
2. **Keep it as an optional out-of-process cross-check.** For API sand and
   clay p-y, openpile agrees with digitalmodel within the bounds in Table 1.
   It replaces nothing, and digitalmodel is the closer of the two to the
   published and closed-form values (cases 2 and 3).
3. **Do not adopt it as a runtime adapter.** GPL-3.0 bars importing it into
   the MIT package. Its `numpy<2` and `numba` pins need a separate
   interpreter. Its curves are float32, and two discretisation choices
   (cases 2 and 3) differ from the published forms.

Not established: openpile's Dunkirk sand constants (depend on Dr and L/D)
and the reaction components beyond p-y (m-psi, H_B, M_B). A PISA monopile
response against a published calibration pile is also open. Each needs the
PISA paper tables, which were not reachable from the worker.

## References

- Matlock, H. (1970). Correlations for design of laterally loaded piles in
  soft clay. OTC 1204.
- Matlock, H. and Reese, L.C. (1960). Generalized solutions for laterally
  loaded piles. J. Soil Mech. Found. Div., ASCE 86(SM5).
- Reese, L.C., Cox, W.R. and Koop, F.D. (1974). Analysis of laterally loaded
  piles in sand. OTC 2080.
- Byrne, B.W. et al. (2020). PISA design model for monopiles for offshore wind
  turbines: application to a stiff glacial clay till. Geotechnique 70(11),
  1030-1047.
- Burd, H.J. et al. (2020). PISA design model for monopiles for offshore wind
  turbines: application to a marine sand. Geotechnique 70(11), 1048-1066.
- Shen, J. et al. (2023). J. Mar. Sci. Eng. 11(1), 183 (inputs in
  `data/geotechnical/benchmarks/shen2023_monopile_scour.yaml`).
- University of Florida Bridge Software Institute, FB-MultiPier p-y Modeling
  Comparison, Example 2-3 (see `tests/geotechnical/test_crosscheck_open_source.py`).
