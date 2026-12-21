# J-tube pull-in screen

`digitalmodel.marine_ops.installation.jtube_pull_in` gives a quasi-static,
closed-form pull force at the top of a J-tube and the product curvature in its
bends. It is an independent check on finite-element pull-in models, and it needs
no licence. Issue #5309.

**Answer for D04.** The D04 model file holds enough data for the screen except
the back tension at the bellmouth, which is a result of the dynamic run. With the
model's own friction (0.2), clearance (0.225 m) and line properties, the screen
gives a top tension of 36.94 kN plus 1.60 times the bellmouth back tension at
the end of the 27.5 m haul-in, for back tensions from 0 to 50 kN. The factor is
the capstan term exp(0.2 × 2.35 rad) over the three bends. The riser bending stress in the bottom bend is
10.39 MPa at 0.276 1/m curvature. D04 states no allowable stress, so the bend
check is NOT EVALUATED. The comparison with a licensed D04 run is NOT EVALUATED.

## Method

The line is a string sliding at constant speed. Element equilibrium in the
vertical plane of the tube gives, with `phi` the inclination of travel, `eps` the
hand of the bend and `R` the centreline radius:

- contact force per length `q = |eps T / R - w cos(phi)|`;
- `dT/ds = w sin(phi) + mu q`.

Round a bend the second equation is linear in `T` and has a closed-form
solution while the contact side is fixed. The derivation, the zero-friction
limit (back tension plus weight times rise) and the weightless capstan limit
`T0 exp(mu |dphi|)` are in the module docstring and the tests. The convention
for friction and force is that of `shore_approach.hdd_pull`.

The pull force is split into four terms that add to the top tension: back
tension, submerged weight times rise, sliding friction on straights and friction
round the bends. The product is taken to lie on the wall it bears on, radius
`R - c` on the intrados with `c` the radial clearance, and its bending stress is
`EI kappa (D/2) / I`.

Inputs without default: friction coefficient, back tension, radial clearance,
and in `check_bending` the allowable bending stress. Each is passed as
`Declared(value, basis)`; an empty basis, a non-finite value or a physically
impossible value (negative friction, clearance at or above the bend radius, a
kink in the path, a line that would need compression) raises `ValueError`.

Left out: product bending stiffness, so no extra force or contact at the bend
ends; ovalisation; dynamics, drag and boundary motion; contact concentrations at
the pull head, bellmouth flare and clamps; J-tube deflection; out-of-plane
geometry; torsion; the catenary outside the tube. No design-code clause is
implemented.

## Hand check

Path: 10 m straight at 30°, a 5 m radius bend from 30° to 90°, 20 m vertical.
Submerged weight 1 kN/m, friction 0.25, back tension 20 kN, radial clearance
0.1 m, product 0.30 m OD, 0.25 m ID, EI 500 kN·m².

| Step | Hand calculation | Value | Module |
|---|---|---|---|
| Straight | 20 + 1·10·sin 30° + 0.25·1·cos 30°·10 | 27.165 kN | 27.165 kN |
| Bend coefficients | a = 0.25, b = wR = 5, c = −μwR = −1.25; A = −(b + ac)/(1 + a²), B = (c − ab)/(1 + a²) | A = −4.412, B = −2.353 | n/a |
| Bend exit | B + (27.165 − T_p(30°))·exp(0.25·π/3), T_p(30°) = −4.997 | 39.434 kN | 39.434 kN |
| Contact at bend exit | 39.434 / 5 − 1·cos 90° | 7.887 kN/m | 7.887 kN/m |
| Top | 39.434 + 1·20 | 59.434 kN | 59.434 kN |
| Split | 20 + 29.330 (weight) + 2.165 (straight) + 7.939 (bend) | 59.434 kN | 59.434 kN |
| Bending | M = 500/(5 − 0.1) = 102.041 kN·m; σ = M·0.15/2.0586e-4 m⁴ | 74.352 MPa | 74.352 MPa |
| Zero friction | T0 + w·rise | exact | `rel=1e-12` |
| Weightless, 90° | 100·exp(0.2·π/2) | 136.911 kN | 136.911 kN |

Table 1. Hand calculation against the module (`tests/marine_ops/installation/test_jtube_pull_in.py`).
The closed form also matches a numerical integration of the equilibrium
equation in arc length to a relative 1e-8, including a case in which the line
moves from the extrados to the intrados inside the bend.

## D04 inputs

`examples/domains/installation/jtube_pull_in_d04.py` reads every value below from
`docs/domains/orcaflex/library/model_library/d04_j_tube_pull_in/monolithic/D04 J-tube pull in.yml`.

| Input | Value | Model key |
|---|---|---|
| J-tube path, bellmouth to top | 5 m at 45.3°; R 3.846 m to vertical; 50 m vertical; R 6.369 m dogleg 45° out and back; 10 m vertical | `Lines: J Tube` sections and `PreBendCurvaturey` 0.26 and ±0.157 1/m |
| Path length | 78.000 m | same |
| Friction | 0.2 | `LineContactData Relationship1 AxialFrictionCoefficient` (lateral 0) |
| Radial clearance | 0.225 m | (`J Tube Line` ID 0.8 − `Riser Props` OD 0.35) / 2 |
| Riser submerged weight | 0.811 kN/m | `Riser Props` 0.181325 te/m, OD 0.35 m, water 1.025 te/m³, g 9.80665 m/s² |
| Pull head | 2 m, 4.621 kN/m | `Pullhead` 0.6 te/m, OD 0.4 m |
| Wire | 88 m, 0.085 kN/m | `Wire` 0.00997425 te/m, OD 0.04 m |
| Riser EI, OD, ID | 117.1875 kN·m², 0.35 m, 0.25 m | `Riser Props` |
| Haul-in | 0.1 m/s at End A for 275 s = 27.5 m | `Riser` End A payout −0.1, `StageDuration` |
| Back tension | not in the model | dynamic result |
| Allowable stress | not in the model | `AllowableStress: ~` |

Table 2. D04 inputs and their source in the model file.
The nominal pre-bend path closes on the static End B position in the file to
0.10 m horizontally and 0.02 m vertically. The build-up stage adds haul-in
under a ramp whose form is not verified here; 27.5 m excludes it.

## D04 screen

The pull-head front starts 9 m outside the bellmouth (88 m of wire less 1 m above
the tube less 78 m of tube). The bottom bend lies 5.000 to 8.000 m along the tube from the
bellmouth and the dogleg 58.000 to 68.000 m. The riser therefore passes the bottom bend
but never reaches the dogleg; the wire alone is in the dogleg throughout.

| Haul-in (m) | Head front above bellmouth (m) | Top, T_back 0 (kN) | Top, T_back 10 (kN) | Top, T_back 50 (kN) | Bend friction, T_back 10 (kN) | Peak bend contact, T_back 10 (kN/m) | Riser bending stress (MPa) |
|---|---|---|---|---|---|---|---|
| 0.0 | −9.0 | 8.48 | 24.48 | 88.48 | 8.01 | 3.71 | not in bend |
| 9.0 | 0.0 | 8.48 | 24.48 | 88.48 | 8.01 | 3.71 | not in bend |
| 13.0 | 4.0 | 22.82 | 38.82 | 102.82 | 13.38 | 5.96 | not in bend |
| 15.0 | 6.0 | 23.75 | 39.37 | 103.37 | 12.96 | 6.05 | not in bend |
| 17.0 | 8.0 | 26.20 | 42.00 | 106.00 | 13.19 | 6.54 | 10.39 |
| 19.0 | 10.0 | 28.49 | 44.49 | 108.49 | 13.90 | 6.85 | 10.39 |
| 27.5 | 18.5 | 36.94 | 52.94 | 116.94 | 16.17 | 8.18 | 10.39 |

Table 3. D04 screen by haul-in step. Back tension is a parametric sweep, not a D04 value.
Reproduce with `python examples/domains/installation/jtube_pull_in_d04.py
--back-tension-kn 0 10 50 --back-tension-basis "parametric sweep"`. Until the
head leaves the tube the back tension is the tension in whichever line section
is at the bellmouth. The riser bending stress uses the intrados radius
3.846 − 0.225 = 3.621 m. The screen omits bending stiffness, so the stress
does not include end effects of a 117 kN·m² riser forced into the bend.

## What a licensed D04 run must report

Status: **NOT EVALUATED.** No licensed run exists for this comparison.

| Item | Requirement for the licensed run | Screen counterpart |
|---|---|---|
| Force read point 1 | Effective tension at `Riser` End A (fixed, 1 m above the tube top) against time and haul-in | Top tension plus 1 m of wire weight (0.085 kN) |
| Force read point 2 | Effective tension in the line at the J-tube top (z = −38 m), a fixed position, not a fixed arc length, because End A hauls line in | `top_tension_kn` |
| Force read point 3 | Effective tension in the line at the bellmouth (J-tube End B) | Input `back_tension_kn`; feed this value to the screen |
| Tension type | State effective or wall tension at each point; a comparator that reports axial section force needs the wall value | Effective tension |
| Pulled-length steps | Haul-in 0, 9, 13, 15, 17, 19 and 27.5 m, with the time of each including the build-up ramp | Table 3 rows |
| Boundary motion | End A haul-in 0.1 m/s (ramped); End B on `Vessel1` paying out 0.1 m/s; `Vessel1` superimposed motion `RAOs + harmonics` in a Dean stream wave of 3 m, 8 s from 180°; current 0 | None; quasi-static |
| Motion isolation | Repeat with vessel motion and waves off, so the quasi-static part can be compared alone | Table 3 |
| Bend contact | Peak and distribution of `Relationship1` contact force per length over the bottom bend | `max_contact_kn_m` |
| Product bending | Peak riser curvature and bending stress in the bottom bend, with the stress diameters used | `curvature_1_m`, `bending_stress_mpa` |
| J-tube deflection | End B displacement from the nominal pre-bend path | Not modelled |

Table 4. Reporting requirements for the licensed D04 comparison.
Agreement between two finite-element programs that share the same boundary
motion and read force at the same point is not independent validation; the
screen is independent of both but is quasi-static and stiffness-free, so a
difference from it has to be explained term by term before either result is
taken as validated.
