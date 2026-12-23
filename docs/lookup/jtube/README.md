# J-tube and I-tube pull-in tension lookup tables (P14 module 13)

**Answer.** Three tables hold **237,520 cells** (138,480 in the base grids). No cell breaks an invariant. More friction, a larger bend angle or more back tension never lowers the pull-in tension, and the tension is never below the back tension. The same holds for 2,000 random probes off the grid across the Deckhand tool's full input limits. The closed form agrees with an independent Runge-Kutta integration within 1.8e-8 relative. Six hand calculations agree exactly, and a seventh cell is correctly refused. Eleven Deckhand tool outputs agree within 4.5e-16 relative, and its twelfth call is refused for compression, as the table is. No issue was opened, because no invariant broke.

Every number here is in `summary.json`, which `scripts/lookup/build_jtube_table.py` writes (about 4 minutes).

## What each cell is

Each cell is one call of `digitalmodel.marine_ops.installation.jtube_pull_in.jtube_pull_in`, the function behind the Deckhand tool `jtube_pull_in`. `digitalmodel.lookup.jtube` builds the path and line and repeats no formula. Radial clearance is 0 and no product is given, because clearance changes only the bending stress, not the tension.

| Table | Path from the bellmouth up | Line | Cells (base) |
|---|---|---|---|
| `jtube` | bend of radius R from 90 - theta to 90 degrees, then a vertical straight of length L | w >= 0 | 194,400 (116,640) |
| `jtube_buoyant` | same | w < 0 (buoyant) | 28,000 (6,720) |
| `itube` | one straight of length L at inclination alpha | w >= 0 | 15,120 (15,120) |

A larger bend angle adds bend at the bellmouth end and leaves the rest of the path unchanged. The I-tube result is linear in every input except alpha, so that table is not refined.

### Axes (base values; refinement adds midpoints)

| Axis | `jtube` | `jtube_buoyant` | `itube` |
|---|---|---|---|
| bend angle theta, deg | 1 to 90, 12 values | 5, 30, 60, 90 | - |
| inclination alpha, deg | - | - | 0 to 90, 12 values |
| bend radius R, m | 1, 3, 10, 30, 300 | 3, 10, 30 | - |
| friction mu | 0 to 2, 18 values | 0 to 2, 7 values | 0 to 2, 7 values |
| submerged weight w, kN/m | 0, 0.01, 0.1, 1, 5, 20 | -5, -1, -0.1, -0.01 | 0, 0.01, 0.1, 1, 5, 20 |
| tube length L, m | 1, 50, 1000 | 1, 10, 50, 200 | 1, 10, 50, 200, 1000 |
| back tension T0, kN | 0, 1, 10, 100, 1000, 10000 | 0, 1, 10, 100, 1000 | 0, 1, 10, 100, 1000, 10000 |

The ranges lie inside the tool's limits (friction 0 to 2, back tension to 100,000 kN, weight -100 to 100 kN/m, radius to 5000 m). Where the tool states an ordinary range (radius 1 to 300 m, weight to 20 kN/m, back tension to 10,000 kN), the axes stop there. They are sweep ranges, not design values. The random probes cover the tool's full limits.

Friction and bend angle have dense axes because the tension grows as exp(mu theta). Within one contact regime the tension is affine in T0 and linear in w, R and L, so interpolation between nodes on those axes is exact.

### Flags and refinement

- `extrados_contact`: in part of the bend the line bears on the outer wall (a heavy line at low back tension). `contact_switch`: the line moves to the inner wall inside the bend. On this geometry the two flags are always equal: a line on the outer wall always switches before the vertical top.
- `refused` (`jtube_buoyant`): the module refuses the cell because the line would need compression. Its tension outputs are NaN.

The sweep tool adds midpoints wherever a flag flips between neighbours. `jtube` was refined twice and `jtube_buoyant` once, and both stopped at their cell caps of 200,000 and 30,000.

## Invariants (every cell)

| Invariant | Tables | Breaks |
|---|---|---|
| T non-decreasing in mu | all | 0 |
| T non-decreasing in back tension | all | 0 |
| T non-decreasing in bend angle | `jtube` | 0 |
| T >= back tension | `jtube`, `itube` | 0 |
| T non-decreasing in tube length | `jtube`, `itube` | 0 |
| refusal does not appear as mu or back tension rises | `jtube_buoyant` | 0 |
| no NaN (outside refused cells) | all | 0 |
| top = back + weight + straight friction + bend friction | all | 0 |
| friction terms >= 0 | all | 0 |

The invariants are declared only where the physics requires them. With w >= 0 and inclinations from 0 to 90 degrees, dT/ds = w sin(phi) + mu q cannot be negative. A buoyant line loses tension as it rises, so its table checks only friction, back tension and the order of refusal.

Off the grid, `probes()` in the build script draws 2,000 random J-tube cells (seed 13). It nudges each up in mu, bend angle and back tension, and integrates 500 of them by Runge-Kutta. The cells span R 0.5 to 5000 m, w 0 to 100 kN/m, mu 0 to 2, T0 0 to 100,000 kN, L 0.5 to 5000 m and theta 0.001 to 90 degrees. The result is 0 breaks and 0 errors, with a maximum difference from the integration of 1.8e-8. Of 1,000 buoyant probes, the module refused 644 and accepted 356. In every one it agreed with the integration on whether the line needs compression.

## Hand checks

Inputs are shown as (theta, R, mu, w, L, T0), and the table value is at a node.

1. **H1, capstan (w = 0):** inputs (90, 10, 0.25, 0, 50, 100). T = 100 exp(0.25 x pi/2) = 100 x 1.480973 = **148.097267 kN**. Table: 148.097267.
2. **H2, no friction:** inputs (45, 10, 0, 1, 50, 10). The bend rises R (cos 45 - cos 90) = 7.071068 m. T = 10 + 1 x 7.071068 + 1 x 50 = **67.071068 kN**. Table: 67.071068.
3. **H3, inner wall throughout:** inputs (90, 3, 0.25, 1, 50, 100). At the bellmouth T0/R = 33.3 > w cos 0 = 1, so the line bears on the inner wall. The closed form uses a = mu = 0.25, b = wR = 3 and c = -mu w R = -0.75. Then A = -(b + ac)/(1 + a^2) = -2.647059, B = (c - ab)/(1 + a^2) = -1.411765, and T(90) = B + (T0 - A) exp(a pi/2) = -1.411765 + 102.647059 x 1.480973 = 150.605724. Adding wL = 50 gives **200.605724 kN**. Table: 200.605724.
4. **H4, outer wall then inner wall:** inputs (90, 10, 0.5, 5, 50, 1). At the bellmouth T0/R = 0.1 < w = 5, so the line is on the outer wall. There a = -0.5, b = 50 and c = +25, so A = -30, B = 40 and T = -30 cos phi + 40 sin phi + 31 exp(-phi/2). The line switches walls where T/R = w cos phi, at phi = **50.5520 deg**, with T = 31.768905 kN. On the inner wall, a = 0.5, A = -30 and B = -40. The constant is 31.768905 + 30 cos phi_s + 40 sin phi_s = 81.718. T(90) = -40 + 81.718 exp(0.5 x 0.688498) = 75.298790. Adding wL = 250 gives **325.298790 kN**. Table: 325.298790, with the switch at 50.5520 deg.
5. **H5, I-tube at 60 degrees:** alpha 60, mu 0.25, w 1, L 200, T0 100. T = T0 + wL (sin alpha + mu cos alpha) = 100 + 200 x (0.866025 + 0.125) = **298.205081 kN**. Table: 298.205081.
6. **H6, horizontal I-tube:** alpha 0, mu 1, w 20, L 10, T0 0. T = mu w L = **200 kN**. Table: 200.
7. **H7, buoyant refusal:** inputs (90, 3, 0.1, -1, 200, 10). The vertical straight alone loses |w| L = 200 kN, far more than the 10 kN back tension plus the gain in the bend. The line would need compression, and the table cell is `refused`.

H3 and H4 follow the module's own closed form, so they check the arithmetic, not the derivation. The Runge-Kutta integration (`ode_top_tension`) integrates the balance dT/ds = w sin(phi) + mu |T/R - w cos(phi)| without the closed form, and it is the independent check of H3, H4 and the probes.

## Deckhand tool

The tool `jtube_pull_in` (server aceengineer 1.0.0, commit c6f946f9, a JavaScript port of the module) was called on 23 Dec 2026 by `scripts/lookup/capture_jtube_deckhand.py`. It ran at 12 table nodes covering every regime: capstan, no friction, inner wall, wall switch, mu = 2, T0 = 10,000 kN, theta = 1 degree, buoyant, and inclined, vertical and horizontal I-tubes. The outputs are in `tests/lookup/data/jtube_deckhand_cells.json`.

- 11 calls give a top tension and components that match the table nodes within 4.5e-16 relative, with the same contact side.
- One call, the buoyant cell of H7, is refused for compression, and the table refuses the same cell.

## How to read the table

- Rebuild with `python scripts/lookup/build_jtube_table.py`. It writes CSV, Parquet and meta JSON to `reports/lookup/jtube/`, which git ignores. The `jtube` CSV is about 41 MB.
- To look up a value, call `digitalmodel.lookup.jtube.lookup_tension(table, bend_angle_deg=..., bend_radius_m=..., mu=..., w_kn_m=..., tube_length_m=..., back_tension_kn=...)`. It returns interpolated tensions with `trusted`, `flags` and `outside_grid`. It refuses NaN, infinity, bool, a missing axis, an argument that is not an axis, and a text output.
- **Accuracy** of `top_tension_kn`, relative to a direct call at 1,000 random points per table (seed 194):

  | Table | Trusted points: median / p99 / max | All points: p99 / max |
  |---|---|---|
  | `jtube` (647 of 1,000 trusted) | 0.15 % / 2.3 % / 2.9 % | 18 % / 119 % |
  | `jtube_buoyant` (500 points not NaN) | 1.6 % / 9.3 % / 10.1 % | same |
  | `itube` | 0.010 % / 0.28 % / 0.36 % | same |

  Where `trusted` is False, the cell spans a change of contact side or a refusal. The interpolated value then mixes two regimes, so call the module directly.
- **Speed.** A lookup takes about 120 to 290 µs. A direct call takes about 580 µs for a J-tube and 16 µs for an I-tube. The tables are for review and cross-checking, and for speed only on bends.

## Scope and limits

The tables carry the module's own exclusions: no bending stiffness of the product, ovalisation, dynamics, bellmouth or clamp concentrations, or out-of-plane geometry, and the back tension is an input. Not swept:

- bends that turn downward (theta > 90 degrees, or a falling inclination), where the owner's bend-angle invariant is not physical;
- several line sections;
- the bending stress (`check_bending`).

## Sources

| Value | Status |
|---|---|
| Capstan relation T = T0 exp(mu theta), theta in radians (the w = 0 limit, H1) | **assumed**. Read in one source: Weisstein, "Capstan Equation", Wolfram MathWorld, which gives T_high = T_low e^(mu theta), theta in radians, with the kinetic coefficient for steady sliding. A second source was not read in full: the abstract of Jayawardana, arXiv:2012.13353, does not state the formula. |
| Balance dT/ds = w sin(phi) + mu q and its closed form | The module's own derivation (module docstring). It is checked here only against an independent numerical integration, not against a published source. |

No code clause and no licensed text is used. Friction, back tension and weight are sweep values, not recommended design values.
