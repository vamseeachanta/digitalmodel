# Single-line mooring catenary as a lookup table (pilot P14, third module)

**The 35,208 grounded cells pass all four physical checks with the weight direction
corrected below.** The other 22,707 of 57,915 cells exceed the available line length.
They carry a lift-off flag and no physical result. 519 valid cells lie within 5 %
of lift-off. The public `mooring_catenary` tool was run on every cell at EA = 1e5 kN (the tool
ignores EA). It agrees with the table on all 11,736 valid cells to 4.4e-16 relative, and it
refuses all 7,569 lift-off cells. The issue words invariant 3 as "a heavier line hangs a longer
suspended length". The closed form gives the opposite, and the table agrees: in all 32,391
neighbour pairs along the weight axis the arc gets shorter. The table checks the corrected
direction, together with the rise in vertical load.

## What this adds

* `src/digitalmodel/lookup/catenary.py`: the cell function and the axes, the four invariants
  and the count of the issue's wording. Each cell calls
  `CatenaryAnalyzer.solve_catenary` and `calculate_stiffness`
  (`digitalmodel.subsea.mooring_analysis.catenary`). The catenary module
  and the sweep tool (`lookup/table.py`) are unchanged.
* `scripts/lookup/build_catenary_table.py` builds the full table and writes `summary.json` and
  the chart in this folder. The table and the violation list go to `reports/lookup/catenary/`,
  which git ignores. With `--website PATH` the script also runs the website tool once per distinct input.
* `tests/lookup/test_catenary_lookup.py` contains:
  * five hand-checked cells;
  * a lift-off cell and the near-lift-off flag;
  * a small table checked against every invariant;
  * a planted break that the invariants must catch;
  * ten recorded website-tool cells (`tests/lookup/data/catenary_deckhand_cells.json`).

## Grid

| Axis | Base values | Refined count |
|---|---|---|
| submerged weight, kg/m | 10, 30, 100, 300, 700 | 15 (geometric midpoints) |
| EA, kN | 1e5, 5e5, 2e6 | 3 |
| water depth (fairlead height above seabed), m | 50, 100, 300, 1,000, 2,000 | 9 |
| horizontal tension H, kN | 10 to 10,000, 7 values log spaced | 13 (geometric midpoints) |
| line length, m | 200, 500, 1,000, 2,000, 4,000, 6,000 | 11 |

Table 1: Sweep definition. The base grid has 3,150 cells. A midpoint is added where neighbouring
grounded fractions differ by more than 0.1, fairlead angles by more than 5°, or a flag
(`lifted_off`, `near_liftoff`) flips. Refinement stopped at the 60,000-cell cap after 57,915
cells.

The axes cover fibre rope to heavy chain and shallow to deep water. The sweep adds
midpoints on all axes except EA. A change in flag brackets the boundary between samples.

## Outputs per cell

`fairlead_tension_kn`, `vertical_tension_kn` (w s), `arc_length_m` (s), `span_m` (x, touchdown to
fairlead), `anchor_offset_m` (X = L − s + x), `grounded_length_m`, `grounded_fraction`,
`fairlead_angle_deg`, `k_geometric_kn_m`, `k_elastic_kn_m` (EA/L), `k_horizontal_kn_m` (series),
`k_vertical_kn_m`, `status` (`ok` or `lift-off`) and the two flags. A lift-off cell keeps NaN
outputs. The module's model is an inextensible grounded catenary with a horizontal tangent at
touchdown. EA enters only the series horizontal stiffness, not the geometry.

## Invariants

1. **Fairlead tension at least H.** Checked on 35,208 grounded cells.
2. **More offset never needs less tension.** Along every grid line in H, the anchor offset and
   the fairlead tension are both non-decreasing: 31,797 neighbour pairs each.
3. **Heavier line at the same H.** The vertical load w s is non-decreasing in weight, and the arc
   s = sqrt(z² + 2 z H / w) is non-increasing: 32,391 pairs each. The issue's wording (arc
   longer) holds in 0 pairs.
4. **Elastic never stiffer than inextensible.** The series stiffness
   1 / (1/k_geom + L/EA) is not above k_geom nor above EA/L. Checked on 35,208 grounded cells.

The status and output checks cover all 57,915 rows. A grounded result needs finite physical
values with grounded length ≥ 0 and span ≤ arc. A refusal needs NaN outputs. The 5 % flag
excludes equality within 1e-12 relative tolerance.

## Hand-checked cells

Inputs are submerged weight m (kg/m), EA (kN), depth z (m), H (kN) and line length L (m). The
working uses w = m · 9.81 / 1000 kN/m and a = H/w, then:

* s = sqrt(z² + 2az);
* x = a acosh(1 + z/a);
* T = sqrt(H² + (ws)²);
* k_geom = w / (acosh(1 + z/a) − 2z/s);
* k_h = 1 / (1/k_geom + L/EA).

The fairlead tension also equals H + wz. The independent check uses the grounded equations
in [MoorPy 1.3.0](https://pypi.org/project/MoorPy/1.3.0/), `Catenary.py`, `eval_func_cat`
(lines 1207–1217) in the inextensible limit. With V = ws, invert the derivative of (X, z)
with respect to (H, V) to obtain the two inextensible stiffnesses. The suspended length
decreases as weight increases because ds/dw = −zH/(w²s). The series compliance L/EA includes the grounded length because the bed
is frictionless. Agreement with a fully elastic line is not established.

Across all grounded cells the largest relative difference for the 12 outputs was
2.19e-12 or less. Screening result. Verify with a qualified engineer before use.

| m, EA, z, H, L | s, m | T, kN (= H + wz) | X, m | k_h, kN/m |
|---|---|---|---|---|
| 100, 5e5, 100, 1,000, 1,000 | 462.4647 | 1,098.1 | 985.446908 | 110.251399 |
| 300, 5e5, 300, 316.227766, 2,000 | 393.027343 | 1,199.127766 | 1,822.752816 | 5.965500 |
| 10, 5e5, 2,000, 100, 4,000 | 2,842.089367 | 296.2 | 2,941.004873 | 0.2863523 |
| 700, 5e5, 50, 10,000, 500 | 384.868807 | 10,343.35 | 495.654796 | 823.010349 |
| 30, 5e5, 1,000, 3,162.277660, 6,000 | 4,742.379591 | 3,456.57766 | 5,858.149054 | 29.564775 |

Table 2: Five cells against the hand formulas. The module's cells agree to 1e-12 relative on
every output (`test_spot_cells_match_hand_calculation`).

## Website tool

The `mooring_catenary` tool (`mcp-server/tools/mooring-catenary.js`, aceengineer-website at
`c6f946f`) was run offline with Node.js 24 on the 19,305 cells at EA = 1e5 kN:

| Result | Cells |
|---|---|
| valid cells compared | 11,736 |
| largest relative difference (fairlead tension, arc, span, grounded length, angle) | 4.4e-16 |
| lift-off cells the tool refuses | 7,569 |
| lift-off cells the tool accepts | 0 |
| valid cells the tool refuses | 0 |

Table 3: Website tool against the table.

The two sides use different tolerances at the lift-off boundary. The module raises
`LiftOffError` when the arc exceeds the line by more than 1e-12 relative. The tool uses the
service's 1e-9 relative rule, so it accepts an arc up to 1e-9 longer than the line and reports
grounded length 0. At m = 100 kg/m, z = 100 m and L = 500 m, lift-off occurs at
H = w (L² − z²) / (2z) = 1,177.2 kN. At 1,177.2 × (1 + 1e-9) kN the suspended arc is
500.00000024 m. The module refuses this input and the tool accepts it. The tolerance
difference changes no grid cell.

## Use and speed

In this 2,000-point run one lookup averaged 172 µs and one direct call 25 µs.
The direct calculation is faster. At the 1,075 unflagged points, interpolated fairlead
tension differs from the direct call by at most 8.9e-16 relative. T = H + wz is linear in each axis, so
interpolation of it is exact. Other outputs, such as stiffness and offset, are not linear; read
those with `spread` or at grid nodes.

![Fairlead tension against offset, depth 300 m, line 1,000 m](catenary_tension_vs_offset.png)

Figure 1: Table cells at depth 300 m, line 1,000 m and EA 2e6 kN, one curve per submerged weight.
Each curve ends at its last grounded sample. At 10 kg/m the last sample has H = 100 kN,
while lift-off occurs at 148.785 kN.

## Rebuild

```sh
python scripts/lookup/build_catenary_table.py --website ../aceengineer-website
```
