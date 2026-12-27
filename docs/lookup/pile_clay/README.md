# Pile axial capacity in clay as a lookup table (P14 module 6)

**Answer.** The four tables hold 116,960 cells in total (30,016 in the base grids). No cell breaks an
invariant: alpha stays in (0, 1.0], unit shaft friction never exceeds Su, capacity is never
negative, and capacity never falls as penetration, diameter or strength rises. The tip bounds between tables also hold at all 30,240
shared nodes. So no invariant issue was opened. Six hand-calculated cells agree with the table
to within the rounding of the hand figures (largest difference 1.3e-6, relative). Twelve outputs
of the Deckhand tool `pile_axial_capacity_clay` agree with the table nodes to 1.8e-16, relative,
and give the same tip basis, compared strictly, in all 12. One further tool call, with a closed
tip, is reported apart as an equivalence and is not counted as a table match.

Two side findings came from testing unusual inputs. Neither is an invariant break:

* the generic `lookup` returns NaN for a NaN input and marks it trusted (#6170);
* the module's existing input gaps, with comments added to #5986 (sigma_v' = 0 gives
  `ZeroDivisionError`) and #5987 (`np.float32` wall refused).

A lookup does not save time, as for F101. One lookup takes about 50 to 100 µs, and one direct
call takes 3 to 6 µs (about 70 µs for the profile; timings vary from run to run). The tables are for review: the invariant sweep, the
spread over neighbouring cells, and a record that a tool or another code can be checked against.

## What is built

* `src/digitalmodel/lookup/pile_clay.py`: cell functions, `build_table`, `build_all`, the
  invariants, `cross_table_checks` and `lookup_capacity`. Each cell calls the module code:
  `pile_capacity.alpha_method_capacity` (one layer) or `alpha_method_capacity_multilayer` (the
  profile). The profile cells also call `piles.skin_friction_clay` once per layer, to read alpha
  and f. No formula is repeated, and `geotechnical/` is unchanged.
* `scripts/lookup/build_pile_clay_table.py`: builds the tables and writes `summary.json` and the
  chart in this folder. It writes the tables (CSV, Parquet, meta JSON) and the violation list to
  `reports/lookup/pile_clay/`, which git ignores (CSV 3.7 to 10.4 MB per table).
* `tests/lookup/test_pile_clay_lookup.py`: small grids, hand cells, the Deckhand cells
  (`tests/lookup/data/pile_clay_deckhand_cells.json`), unusual inputs, and a rebuild check of
  `summary.json`.
* The sweep tool (`lookup/table.py`, `lookup/invariants.py`) is unchanged.

## The four tables

| Table | Function | Tip | Axes (base values) | Base cells | Refined cells |
|---|---|---|---|---|---|
| `uniform_plugged` | `alpha_method_capacity` | stated "plugged" (a closed tip gives the same numbers) | D 8, L 7, Su 8, sigma_v' 9 | 4,032 | 19,992 |
| `uniform_open_lower_bound` | `alpha_method_capacity` | open-ended, wall not given: lesser of plugged tip and outer shaft friction | as above | 4,032 | 19,440 |
| `uniform_wall` | `alpha_method_capacity` | open-ended with wall t = (t/D) D: lesser of plugged and unplugged tip | as above, plus t/D 5 | 20,160 | 58,320 |
| `profile_plugged` | `alpha_method_capacity_multilayer` | stated "plugged" | D 4, L 7, su0 4, k 4, gamma' 4 | 1,792 | 19,208 |

Table 1: The four tables. Nc = 9 (the module default) in all of them.

| Axis | Range | Base values |
|---|---|---|
| D, m | 0.3 to 3 | 0.3, 0.5, 0.75, 1, 1.5, 2, 2.5, 3 (profile: 0.5, 1, 2, 3) |
| L (penetration), m | 10 to 100 | 10, 20, 30, 40, 60, 80, 100 |
| Su, kPa | 10 to 200 | 10, 15, 25, 40, 60, 100, 150, 200 |
| sigma_v' (shaft average), kPa | 10 to 500 | 10, 20, 40, 75, 100, 150, 250, 350, 500 |
| t/D | 0.005 to 0.08 | 0.005, 0.01, 0.02, 0.04, 0.08 (t = 0.0015 to 0.24 m) |
| su0 (mudline Su), kPa | 0 to 20 | 0, 5, 10, 20 |
| k (Su gradient), kPa/m | 0.5 to 2 | 0.5, 1, 1.5, 2 |
| gamma' (submerged unit weight), kN/m3 | 4 to 10 | 4, 6, 8, 10 |

Table 2: Axes. The D, L, Su and sigma_v' ranges are the typical ranges in
`piles.validate_pile_inputs`, which the module calls project screening values, not limits of API
RP 2GEO; the Deckhand tool has the same four limits. `validate_pile_inputs` has no wall
parameter. The tool takes a wall of 0.001 to 0.25 m; the t/D axis gives 0.0015 to 0.24 m, inside
that range but not equal to it. The su0, k and gamma' ranges are chosen for this table.

**Profile.** Su(z) = su0 + k z and sigma_v'(z) = gamma' z. The pile is cut into 1 m layers (the
last ends at L), and each layer takes the values at its mid-depth. The module takes the tip Su
from the last layer, so the end bearing uses Su 0.5 m or less above the tip. In this table that
is up to 1 kPa below the tip value (k at most 2 kPa/m).

**Refinement.** A midpoint is added where neighbouring alpha differ by more than 0.05 or a flag
flips: alpha reaches the 1.0 cap (psi = 0.25), the exponent changes (psi = 1), the wall case
turns from plugged to unplugged, or the lower bound turns from plugged tip to shaft friction.
Each flag is the branch the module took: `tip_is_shaft` compares the module's own lower-bound tip
with the module's own plugged tip, so last-bit rounding cannot set it.
Midpoints are geometric on D, Su, sigma_v' and t/D. Every table stopped at its cap (20,000
cells; 60,000 for the wall table) after one or two passes.

## Invariants

On every cell:

1. 0 < alpha <= 1.0 (profile: in every layer, from `alpha_min_layer` and `alpha_max_layer`);
2. unit shaft friction f <= Su (profile: in every layer, and at the tip layer);
3. no NaN or infinite output;
4. total = shaft + tip;
5. total, shaft and tip capacity >= 0.

Along every grid line:

6. total capacity does not fall as L rises;
7. total capacity does not fall as D rises (for `uniform_wall` the wall t = (t/D) D grows with D);
8. total capacity does not fall as Su rises (profile: as su0 rises, and as k rises).

Between tables, at every node they share: lower bound <= wall case <= plugged.

**Result: 0 violations in every table, 0 in the cross-table check (30,240 pairs).**

## How to read the table

```python
from digitalmodel.lookup import pile_clay as pc

table = pc.build_table("uniform_wall")             # a few seconds; or read_csv(...) of a saved one
r = pc.lookup_capacity(table, ["Q_total_kn", "Q_tip_kn"], D=1.2, L=35, Su=45, sigma_v=90, t_D=0.02)
r.values      # interpolated outputs, kN
r.trusted     # False if a point is outside the grid or the cell spans a flag change
r.flags       # e.g. {"alpha_capped": False, "psi_above_1": False, "unplugged": False}
```

* Columns: `Q_total_kn`, `Q_shaft_kn`, `Q_tip_kn`, `alpha` and `f_kpa` (for the profile, both at
  the tip layer), `tip_basis` (text), `psi`, the flags, and for the profile `alpha_max_layer`,
  `alpha_min_layer` and `f_over_su_max_layer`.
* `lookup_capacity` refuses a NaN or infinite input (the generic `lookup` does not, #6170), a
  value that is not a real number (text, `True`, `None`), an argument that is not a swept input
  (for example `t_D` on a plugged table), and a `tip` that differs from the table's own. It
  interpolates numeric outputs only: the default is all of them, and `tip_basis` or an unknown
  name is refused. A name asked for twice is returned once (the generic `lookup` adds one
  interpolation per occurrence, which doubled the value). On the profile table only the
  capacities are interpolated. The layer outputs (`alpha`, `f_kpa`, `layers`, `Su_tip_layer`,
  `psi_tip_layer`, `alpha_max_layer`, `alpha_min_layer`, `f_over_su_max_layer`) come from the
  layers at the point, clamped to the grid, and only when asked for. Interpolated, they broke what they report: at
  L 10.5 m 10.6 layers where the profile has 11, and at L 12 m, su0 0, k 2, gamma' 8 a tip
  friction of 23.4 kPa over a tip Su of 23.0 kPa (direct 23.0 kPa). NumPy scalars
  such as `int32` and `float32` are accepted.
* Interpolation is multilinear. Relative error of `Q_total_kn` against a direct call, at 1,000
  random points per table (seed 146), all points first, then by `trusted`:

| Table | Median, all 1,000 | 99th percentile, all 1,000 | Trusted points | Median, trusted | Max, trusted | Max where the cell spans a flag change |
|---|---|---|---|---|---|---|
| `uniform_plugged` | 0.12 % | 1.70 % | 798 | 0.10 % | 1.27 % | 3.54 % |
| `uniform_open_lower_bound` | 0.18 % | 3.64 % | 705 | 0.12 % | 1.23 % | 5.10 % |
| `uniform_wall` | 0.47 % | 5.20 % | 590 | 0.37 % | 1.55 % | 6.24 % |
| `profile_plugged` | 0.94 % | 3.37 % | 642 | 1.05 % | 4.76 % | 4.49 % |

Table 3: Interpolation error. Percentiles take the sorted errors at index int(f (n - 1)). Where
`trusted` is False, call the module directly.

![alpha against psi at every node, and tip resistance against penetration](pile_clay_alpha_and_tip.png)

Figure 1: Left, alpha at every node of `uniform_plugged`: the cap at psi 0.25 and the change of
exponent at psi 1 are the two bends. Right, the tip resistance of a 3 m pile in soft clay: the
open-ended pile is unplugged below L = 13.23 m with the wall t/D 0.01, and bounded by its shaft
friction below L = 13.50 m without a wall. The table has nodes at L = 10 and 15 m only, so the
lookup line cuts the bend and reads the tip up to 8.30 % low (with the wall) and 7.78 % low
(without) there; both cells are flagged, so `trusted` is False.

## Hand checks

Nc = 9; Ap = pi D^2/4; As = pi D L; psi = Su/sigma_v'.

* **H1 (plugged, 0.25 < psi <= 1).** D 1, L 40, Su 40, sigma_v' 100. psi = 0.4,
  alpha = 0.5 x 0.4^-0.5 = 0.790569, f = 31.6228 kPa, As = 125.664 m2, Qs = 3,973.84 kN.
  Qp = 360 x 0.785398 = 282.743 kN. **Q = 4,256.58 kN.** Table 4,256.5786.
* **H2 (alpha capped).** D 0.3, L 10, Su 10, sigma_v' 500. psi = 0.02,
  0.5 x 0.02^-0.5 = 3.536, capped to 1.0, f = 10 kPa. Qs = 10 x 9.42478 = 94.2478 kN,
  Qp = 90 x 0.0706858 = 6.36173 kN. **Q = 100.6095 kN.** Table 100.60950.
* **H3 (psi > 1).** D 2, L 60, Su 150, sigma_v' 75. psi = 2, alpha = 0.5 x 2^-0.25 = 0.420448,
  f = 63.0672 kPa, As = 376.991 m2, Qs = 23,775.8 kN. Qp = 1,350 x 3.14159 = 4,241.15 kN.
  **Q = 28,016.9 kN.** Table 28,016.936.
* **H4 (open, lower bound).** D 3, L 10, Su 10, sigma_v' 10. psi = 1, alpha = 0.5, f = 5 kPa,
  Qs = 5 x 94.2478 = 471.239 kN. Plugged tip 90 x 7.06858 = 636.173 kN > Qs, so the tip is
  471.239 kN. **Q = 942.478 kN.** Table 942.47780.
* **H5 (wall t/D 0.01, unplugged).** Same soil and pile, t = 0.03 m. r = Di/D = 0.98,
  annulus 636.172512 x (1 - 0.9604) = 25.192431 kN, internal friction 0.98 x 471.238898 =
  461.814120 kN, unplugged 487.006552 kN < plugged 636.172512 kN.
  **Q = 471.238898 + 487.006552 = 958.245450 kN.** Table 958.24545.
* **H6 (profile).** D 1, L 10, su0 10, k 2, gamma' 8; ten 1 m layers at z = 0.5 to 9.5 m,
  Su = 11, 13, ..., 29 kPa and sigma_v' = 4, 12, ..., 76 kPa. Layer 1: psi 2.75,
  alpha = 0.5 x 2.75^-0.25 = 0.388273, f = 4.27100. Layer 2: psi 1.0833, alpha 0.490094,
  f = 6.37122. Layers 3 to 10 have 0.25 < psi <= 1, so f = 0.5 (Su sigma_v')^0.5 = 8.66025,
  10.90871, 13.07670, 15.19868, 17.29162, 19.36492, 21.42429, 23.47339 kPa. Sum f = 140.040778 kPa,
  Qs = pi x 1 x 1 x 140.040778 = 439.951078 kN. Tip Su 29: Qp = 261 x 0.785398 = 204.988921 kN.
  **Q = 644.939999 kN.** Table 644.94000 (644.9399988).

## Deckhand tool against the table

The Deckhand MCP tool `pile_axial_capacity_clay` (server commit c6f946f9, a JavaScript port of
`alpha_method_capacity` and `tip_resistance`) was called at 12 table nodes: 5 plugged,
3 lower bound and 4 with a wall (1 unplugged). They cover alpha capped (psi 0.02 and 0.24),
psi = 0.25, 0.4, 0.75 and 1 exactly, 2 and 20, and every edge of D, L, Su and sigma_v'. Total,
shaft, tip, alpha and f agree to 1.8e-16, relative, and the tip basis text is identical in all
12 (compared strictly, with no exemption). A closed-tip call at D 0.75, L 80, Su 60, sigma_v'
250 gives the same five numbers as the plugged call there (11,548.298245 kN), but its basis is
"closed", so it is recorded apart, under `equivalences` in the fixture, as evidence that the two
tip conditions give the same numbers, not as a match with the plugged table. The tool shares the
D, L, Su and sigma_v' limits with the table axes; its wall limit is 0.001 to 0.25 m, and the wall
axis gives 0.0015 to 0.24 m.

## Values and sources

| Value | Used | Checked against | Status |
|---|---|---|---|
| alpha = 0.5 psi^-0.5 (psi <= 1), 0.5 psi^-0.25 (psi > 1), alpha <= 1.0 | module | edafos documentation, "Capacity of Single Piles", API method for cohesive soils (open-source software docs). API's own Errata and Supplement 3 to RP 2A-WSD 21st ed. (October 2007) says Sections 6.1 to 6.4.2 are unchanged but does not restate the values. | **assumed** (one public source) |
| End bearing q = 9 Su | module default Nc | [Lehane et al. (2022)](https://repository.tudelft.nl/file/File_d5e12707-e1f7-463c-b1ed-5a1f11c0296f#page=8), J. Geotech. Geoenviron. Eng. 148(9), 04022069, PDF p. 8, "Basis for Formulation for End Bearing", citing API (2011); edafos documentation | confirmed (two sources) |
| Open-ended pile: lesser of plugged tip and annulus end bearing plus internal friction | `piles.tip_resistance` | [FHWA-HRT-20-011, "Open-End Pile Base Resistance"](https://highways.fhwa.dot.gov/sites/fhwa.dot.gov/files/FHWA-HRT-20-011.pdf#page=27), for the complete minimum (reference supplied by the second reader; the server refused an automated fetch, HTTP 403, so the worker did not re-read the page). Lehane et al. (2022), PDF p. 8, supports 9 Su and the comparison with internal friction only; it does not state the full annulus-plus-friction expression there. | **assumed** (one public source for the full expression) |
| D, L, Su and sigma_v' ranges | axes | `piles.validate_pile_inputs` and the Deckhand tool (same four limits); project screening values | not a code value |
| Wall t/D 0.005 to 0.08 (t 0.0015 to 0.24 m) | axis | chosen for the table; inside the tool's 0.001 to 0.25 m. `validate_pile_inputs` has no wall limit | not a code value |

Table 4: Sources. No licensed text is quoted, and no copy of the standard was used. The module
cites API RP 2GEO Sec. 8.1.2 and 8.1.3 from a page proof; the tool says the edition is not
established.

## Rebuild

```
python scripts/lookup/build_pile_clay_table.py
```

Run time is about 5 s to build, plus the timing sample. The numbers in this README come from
`summary.json`; timings vary from run to run.
