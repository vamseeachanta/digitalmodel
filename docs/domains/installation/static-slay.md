# Static S-lay of a plain pipe (#9813)

`digitalmodel.installation.pipelay.static_slay.static_slay` solves a plain pipe
from the firing line over a stinger arc to the seabed with the in-house
large-rotation beam solver (`installation/pipelay/ils/beam.py`). It returns the
overbend, stinger-tip and sagbend bending strains and moments, the departure
angle, the touchdown distance, the suspended length, the top and bottom
tensions and a horizontal equilibrium residual. `required_tension` finds the
smallest lay tension that meets a sagbend strain limit. `strain_spread` gives
the strains at the user's point and at ±10 % tension and depth.

**Limits:** static, plane (2D), no current, no vessel motion, frictionless
firing line, stinger and seabed, horizontal firing line, moment-curvature in
pure bending (no axial force, pressure or ovalisation effect). A screening
estimate, not installation qualification.

## Worked case

12.75 in x 0.625 in pipe (OD 0.3239 m, wall 0.0159 m), SMYS 450 MPa,
submerged weight 1000 N/m, stinger radius 150 m, firing line 10 m above the
water, water depth 100 m, lay tension 300 kN.

| Output | Value |
|---|---:|
| Overbend strain | 0.109 % |
| Sagbend strain | 0.079 % |
| Departure angle | 38.6 deg |
| Touchdown distance from the stinger start | 270.5 m |
| Suspended length | 198.1 m |
| Bottom tension | 190.0 kN (T − w h = 190 kN) |
| Horizontal equilibrium residual | 1.4 N of 300 kN |
| Tension for a 0.07 % sagbend strain limit | 328.7 kN |

Worked case outputs (solver commit on this branch; comparator classes below).

## Checks

**Closed form, deep water.** As the bending length λ = sqrt(EI/H) becomes small
against the catenary parameter a = H/w, the stiffened-catenary sagbend
curvature tends to the natural-catenary touchdown curvature w/H. Linear elastic
pipe, seabed stiffness 2e7 N/m²; the tolerance |1 − κ/(w/H)| ≤ λ/a is the
boundary-layer length over the catenary length:

| Depth (m) | Tension (kN) | Sagbend strain | (w/H)·D/2 | Ratio | λ/a |
|---:|---:|---:|---:|---:|---:|
| 300 | 600 | 0.05404 % | 0.05584 % | 0.968 | 0.039 |
| 1000 | 1500 | 0.03267 % | 0.03305 % | 0.988 | 0.018 |
| 2000 | 2600 | 0.02720 % | 0.02745 % | 0.991 | 0.014 |

Stiffened-catenary sagbend strain against the natural-catenary limit.

**Overbend.** The strain on the stinger lies between D/(2R) = 0.108 % and the
unsupported-string curvature 1/R + w/T.

**Equilibrium closure.** Lay tension = horizontal components of the stinger
contact forces + the horizontal tension at the seabed anchor, within 1e-4 of the
lay tension (1.4 N of 300 kN in the worked case).

**Convergence** (worked case):

| Element size near lift-off and touchdown (m) | Contact stiffness share | Overbend strain | Sagbend strain |
|---:|---:|---:|---:|
| 1.0 | 1 | 0.1122 % | 0.07920 % |
| 0.5 (default) | 1 | 0.1091 % | 0.07918 % |
| 0.25 | 1 | 0.1085 % | 0.07919 % |
| 0.5 | 0.1 | 0.1087 % | 0.07918 % |
| 0.5 | 10 | 0.1093 % | 0.07918 % |

Mesh and stinger contact-stiffness convergence. Halving the default mesh moves
the overbend strain by 0.6 % and the sagbend strain by 0.01 %.

**Published example: not established.** No open S-lay example with full inputs
has been opened and checked, so no validation is claimed. The checks above are
closed-form, conservation and self-convergence comparators.

**Run time:** about 0.05 s for one case (test asserts under 1 s).

## Lookup table

`data/static_slay/strain_table.csv` (80 rows, rebuilt and checked by
`python scripts/reusable/build_static_slay_table.py [--check]`): bare, empty
8.625 x 0.500, 12.75 x 0.625, 16 x 0.750 and 24 x 1.000 in pipe, SMYS 65 ksi
(448.2 MPa), stinger radius 150 m, water depth 50 to 1000 m, lay tension 1.5, 2,
3 and 5 times the column weight (submerged below the water, in air for the 10 m
above). Steel 7850 kg/m³ and seawater 1025 kg/m³ are input defaults. The table
is this solver's own output: comparator class `archived-run`, a regression
record and not a validation.

Next: a Deckhand tool `slay_static` in aceengineer-website once this is checked.
Related: #2765, #7300.
