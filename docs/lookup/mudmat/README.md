# Mudmat bearing capacity as a lookup table (P14 module 10)

**Answer.** Seven tables hold 888,920 cells (481,896 in the base grids). The invariants break in
1,539 neighbour pairs, and every pair has one of two known causes. (1) In drained mode the capacity
at phi' = 0 is higher than at phi' = 0.1 deg for the same soil and loads: 756 pairs in `cphi_loads`
(120 in its base grid), largest drop 15.1 %, filed as #6300. Since #6300, dc = 1 + 0.4 k on both
sides of phi' = 0, so the drop comes from sc and ic only. (2) In `clay_footprint` the capacity
falls as D rises across D = B': 783 pairs, largest drop 1.27 %, none in the base grid. Since #6073
the module uses Brinch Hansen's k = arctan(D/B') above D/B' = 1, so k falls from 1 to pi/4 there and
stays below 1 up to D/B' = tan 1 = 1.557 (#6027). No other invariant breaks: capacity never falls as
the footprint or the strength rises, never rises with more horizontal load or moment, and
utilisation never falls as the loads rise. Seven hand-calculated cells, at eight points, agree with
the table to within the rounding of the hand figures. Across ten comparable Deckhand
`mudmat_bearing_capacity` nodes, the largest relative difference is 1.94e-15 for the bearing
factor Nγ (`summary.json`, `deckhand.max_rel_diff`). Four nodes are excluded. Two
have D > B', where the tool still holds k at 1 (capacities 2.97 % and 1.26 % apart), and two are
drained with c' > 0 and D > 0, where the tool still uses the dc that #6300 replaced (0.21 % and
0.27 % apart).

The module has no strength gradient (one uniform su per call) and implements one method only:
Brinch Hansen's general bearing-capacity equation, citing DNV-RP-C212. It has no separate API RP
2GEO method. So the tables have no su-gradient axis and no second method.

A lookup is slower than a direct call. In the last build one lookup took about 120 to 490 µs, and one
direct call about 49 to 58 µs (timings vary with the machine and the run). The tables are for review: the invariant sweep, the spread over neighbouring cells, and a
record that a tool or another code can be checked against.

## What is built

* `src/digitalmodel/lookup/mudmat_bearing.py`: the cell function `cell`, `build_table`, the
  invariants, `known_cause` and `lookup_capacity`. Each cell calls
  `geotechnical.mudmat.mudmat_bearing_capacity` once and repeats no formula. `geotechnical/` is
  unchanged.
* `scripts/lookup/build_mudmat_table.py`: builds the tables and writes `summary.json` and the chart
  in this folder. It writes the tables (CSV, Parquet, meta JSON) and the violation list to
  `reports/lookup/mudmat/`, which git ignores (CSV 16 to 61 MB per table).
* `tests/lookup/test_mudmat_bearing_lookup.py`: small grids, the known-cause check, hand cells, the
  Deckhand cells (`tests/lookup/data/mudmat_deckhand_cells.json`), unusual inputs, and a
  consistency check of `summary.json`.
* The sweep tool (`lookup/table.py`, `lookup/invariants.py`) is unchanged.

## The seven tables

Loads are swept as V, h = H/V and e = M/V. Along the V axis all three loads rise in proportion;
along h (or e) at a fixed V only the horizontal load (or the moment) rises. The footprint is swept as
B and L/B >= 1, because the module needs B <= L.

| Table | Soil | Axes | Fixed | Base cells | Refined cells |
|---|---|---|---|---|---|
| `clay_footprint` | undrained, gamma' 6 kN/m3 | su, D, B, L/B | V 1,000 kN, no H or M | 5,940 | 57,834 |
| `clay_loads_B` | undrained, gamma' 6 | su, e, B, h, L/B, V | D 0.5 m, moment across B | 106,920 | 178,200 |
| `clay_loads_L` | undrained, gamma' 6 | as above | D 0.5 m, moment along L | 106,920 | 178,200 |
| `sand_footprint` | drained, c' 0, gamma' 10 | phi', D, B, L/B | V 1,000 kN, no H or M | 7,020 | 58,786 |
| `sand_loads_B` | drained, c' 0, gamma' 10 | phi', e, B, h, L/B, V | D 0.5 m, moment across B | 124,740 | 178,200 |
| `sand_loads_L` | drained, c' 0, gamma' 10 | as above | D 0.5 m, moment along L | 124,740 | 178,200 |
| `cphi_loads` | drained, c' > 0, gamma' 8 | phi' (from 0), h, c', B, V | L/B 2, D 0.5 m, no M | 5,616 | 59,500 |

Table 1: The seven tables. The interface friction angle is the module default (= phi').

| Axis | Range | Base values |
|---|---|---|
| B, m | 0.1 to 100 (load tables 1 to 20) | 0.1, 0.25, 0.5, 1, 2, 5, 10, 20, 50, 100 (load tables: 1, 1.5, 2, 3, 5, 7.5, 10, 15, 20) |
| L/B | 1 to 10 (load tables 1 to 4) | 1, 1.5, 2, 3, 5, 10 (load tables: 1, 2, 4) |
| D (embedment), m | 0 to 20 | 0, 0.1, 0.25, 0.5, 1, 2, 5, 10, 20 |
| su, kPa | 0.1 to 1,000 (load tables 5 to 200) | 0.1, 1, 2, 5, 10, 20, 50, 100, 200, 500, 1000 (load tables: 5, 10, 20, 50, 100, 200) |
| phi', deg | 1 to 45 (load tables 20 to 40; `cphi_loads` 0 to 40) | 1, 5, 10, 15, 20, 25, 30, 32.5, 35, 37.5, 40, 42.5, 45 (load tables: 20, 25, 30, 32.5, 35, 37.5, 40) |
| c', kPa | 1 to 100 | 1, 5, 20, 100 |
| V, kN | 10 to 1,000,000 | 10, 100, 1,000, 10,000, 100,000, 1,000,000 |
| h = H/V | 0 to 1 | 0, 0.02, 0.05, 0.1, 0.15, 0.25, 0.35, 0.5, 0.75, 1 |
| e = M/V, m | 0 to 5 | 0, 0.05, 0.1, 0.25, 0.5, 0.75, 1, 1.5, 2.5, 3.5, 5 |

Table 2: Axes. B, L, D, su and phi' span the Deckhand tool's input limits, and V reaches its maximum
of 1,000,000 kN; a tool minimum of 10 kN is not established. L above 100 m (B x L/B > 100) is inside
the module's input range but outside the tool's. `cphi_loads` has its own nodes: phi' 0, 0.1, 0.5,
1, 2, 5, 10, 15, 20, 25, 30, 35, 40; h 0, 0.02, 0.05, 0.1, 0.2, 0.35, 0.5, 0.75, 1; c' 1, 5, 20, 100;
B 1, 5, 20; V 100 to 100,000 kN (100, 1,000, 10,000, 100,000).

**Refinement.** A midpoint is added where neighbouring log10(capacity) differ by more than 0.15, or
where a flag flips: `bearing_ok` (V <= capacity, the pass/fail boundary), `slides` (H above the
sliding resistance), `overturns` (|e| >= B/2 across B or |e| >= L/2 along L, with the original
dimensions, so that B' = B - 2|e| or L' = L - 2|e| is zero or less; the module refuses these),
`deep_embedment` (D >= B',
where the depth-factor rule changes: k = D/B' up to D/B' = 1, arctan(D/B') above) or `inclination_floor` (a drained inclination factor at its floor
of zero; never reached in these grids). Midpoints are geometric on B, D, su, V, h, e and c'. Every
table stopped at its cell cap (60,000; 180,000 for the four load tables) after one or two passes.
The sweep accepts tied candidates (every flag flip scores infinity) in axis order, so the axes listed
first are refined first. The axis order in Table 1 is chosen for that: strength first, then e and B.

## Invariants

Along every grid line:

1. capacity does not fall as B, L/B or the strength (su, phi', c') rises;
2. sliding resistance does not fall as B, L/B or the strength rises;
3. capacity does not rise as h (more H at the same V) or e (more M at the same V) rises;
4. utilisation V / capacity does not fall as V rises (all loads in proportion);
5. capacity does not fall as the embedment D rises (an extra physical check).

On every cell: capacity, q_ult and sliding resistance are finite and not negative, and utilisation =
V / capacity (infinite where the base slides). A cell that overturns has NaN outputs and the
`overturns` flag.

**Result: 1,539 violations, none without a known cause.** 756 are "capacity non-decreasing in phi"
in `cphi_loads`, all at phi' = 0 next to phi' = 0.1 deg (cause `drained_phi_zero_branch`, #6300).
783 are "capacity non-decreasing in D" in `clay_footprint` (1,566 cells), all with D/B' <= 1 at the
lower depth and 1 < D/B' < 1.557 at the upper one, where arctan(D/B') is below the lower depth's k
(cause `hansen_k_step`, #6027, #6073). They appear only at refined D nodes such as D = sqrt(2) B';
the base grids have none. The largest is 1.27 % (su 1,000 kPa, B 0.25 m, L/B 1, D 0.25 to
0.3536 m): dc = 1.4 at D = B' and 1 + 0.4 arctan(sqrt 2) = 1.38213 above, so q falls from
8,639.38 to 8,529.72 kPa. `sand_footprint` has no such pair in its refined grid. No other table has a violation.

Utilisation along V at a fixed H and M is not an invariant. With a moment, more V moves the load
inside the base (e = M/V falls), and in drained soil more V raises the inclination factors. So the
table sweeps h and e as ratios, and V is a proportional load factor.

### The phi' = 0 break (#6300)

At phi' = 0 the drained branch uses the undrained forms with c' in place of su: sc = 1 + 0.2 B'/L',
dc = 1 + 0.4 k, ic = 0.5 + 0.5 sqrt(1 - m), m = H/(A' c'). Just above 0 it uses the drained forms,
whose limits are sc = 1 + 0.1945 B'/L' and ic = 1 - 0.486 m; dc = 1 + 0.4 k there too (#6300). The
largest drop in the table is 15.1 % (c' 100 kPa, B 5 m, V 10,000 kN, h 0.418). At c' 44.72 kPa,
B 1 m, V 100 kN and H 75 kN the drop is 15.1 %, and the capacity regains its phi' = 0 value only at
phi' = 3.87 deg. The Deckhand tool takes
phi' from 1 deg, so it cannot reach phi' = 0.

![capacity against phi near 0, and utilisation against eccentricity](mudmat_breaks_and_loads.png)

Figure 1: Left, drained capacity for c' 5 kPa near phi' = 0: the diamonds (phi' = 0) lie above the
curves just above phi' = 0, by much when H > 0 and slightly at H = 0 (at H = 0 only up to
about phi' = 0.04 deg; the curve is above the diamond from there) (sc 1.1 against 1.0972; dc is
1.04 on both sides). Right, undrained utilisation against eccentricity: it rises with e and with H. The
H/V = 0.25 line ends where the base slides (e above 1.875 m); the other two leave the plot at
utilisation 2. The H/V = 0 line steps up at e = 2.25 m, where B' = 5 - 2e = 0.5 m = D, so
k changes from D/B' to arctan(D/B').

## How to read the table

```python
from digitalmodel.lookup import mudmat_bearing as mb

table = mb.build_table("clay_loads_B")            # about 10 s; or read_csv(...) of a saved one
r = mb.lookup_capacity(table, ["vcap_kn"], su=60, e=0.3, B=6, h=0.05, L_B=2, V=3000)
r.values      # {"vcap_kn": 23595.4}; a direct call gives 22,571.0 kN (the lookup is 4.5 % high)
r.trusted     # True here; False if a point is outside the grid or the cell spans a flag change
r.flags       # {"bearing_ok": True, "slides": False, "overturns": False, ...}
```

* Columns: `vcap_kn` (vertical capacity while H and M act), `q_ult_kpa`, `sliding_kn`,
  `utilisation`, `sliding_utilisation`, `log10_vcap`, `b_eff_m`, `l_eff_m`, the bearing, shape,
  depth and inclination factors, and the five flags.
* Take the utilisation as V divided by the looked-up `vcap_kn`. The `utilisation` column is
  infinite in cells where the base slides, so interpolating it gives infinity next to such a
  cell, and between the decade-spaced V nodes it is coarse (0.159 against 0.133 at the point
  above).
* `lookup_capacity` and `cell` accept a real number: `int`, `float`, a NumPy integer or float, or
  a 0-d NumPy array holding one. They refuse with TypeError a Boolean (also `np.bool_` and a
  Boolean in a 0-d array), an array with one or more dimensions, an object array, a complex number,
  `np.timedelta64`, `np.datetime64`, a string, `Decimal`, `None` and a NumPy masked array
  (`np.ma.masked`, a masked element, or any 0-d masked array, masked or not), so a missing value
  never gives a capacity.
* `lookup_capacity` refuses a NaN or infinite input, a missing axis, a key that is not an
  input of the table, and a fixed input with another value than the table's (for example `h=0.2`
  in `clay_footprint`, which holds h at 0). A fixed input equal to the table's value is accepted.
* Interpolation is multilinear. Relative error of `vcap_kn` against a direct call, at 1,000 random
  points per table (seed 1410). Left out: points where the direct call has no capacity, and points
  whose cell has a corner, at a weight above zero, that slides (capacity 0) or overturns (NaN).
  The last column covers the remaining points whose cell spans another flag change:

| Table | Trusted points | Median | 99th percentile | Max (trusted) | Max where the cell spans a flag change |
|---|---|---|---|---|---|
| `clay_footprint` | 781 | 2.8 % | 11.9 % | 12.5 % | 7.8 % |
| `clay_loads_B` | 135 | 2.5 % | 7.1 % | 8.6 % | 6.5 % |
| `clay_loads_L` | 189 | 2.0 % | 6.5 % | 7.7 % | 6.2 % |
| `sand_footprint` | 782 | 3.6 % | 14.2 % | 17.1 % | 10.4 % |
| `sand_loads_B` | 81 | 11.0 % | 29.0 % | 29.4 % | 37.7 % |
| `sand_loads_L` | 126 | 8.1 % | 23.2 % | 28.7 % | 54.2 % |
| `cphi_loads` | 272 | 16.5 % | 98.8 % | 171 % | 139 % |

Table 3: Interpolation error. The load tables have six axes, so a few nodes per axis is all a
180,000-cell cap allows, and the sand capacity varies strongly with phi', B' = B - 2e and the
inclination factors. Use the table to review and bound, and call the module for a design number,
always where `trusted` is False.

## Hand checks

Nc(0) = 2 + pi = 5.141593; for phi' > 0, Nq = exp(pi tan phi') tan^2(45 + phi'/2),
Nc = (Nq - 1) cot phi', Ngamma = 1.5 (Nq - 1) tan phi'. B' = B - 2e, A' = B' L', k = D/B'.
Undrained: sc = 1 + 0.2 B'/L', dc = 1 + 0.4 k, ic = 0.5 + 0.5 sqrt(1 - H/(A' su)),
q = su Nc sc dc ic + gamma' D. Drained: sc = 1 + (B'/L') Nq/Nc, sq = 1 + (B'/L') tan phi',
sgamma = 1 - 0.4 B'/L', dq = 1 + 2 tan phi' (1 - sin phi')^2 k, dc = 1 + 0.4 k (#6300),
r = H/(V + A' c' cot phi'), iq = (1 - 0.5 r)^5, igamma = (1 - 0.7 r)^5, ic = iq - (1 - iq)/(Nc tan phi').
These are the module's forms (see "Values and sources"). They were coded again separately for these
checks, without importing the module.

* **H1 (clay, plain).** B 2, L 4, D 1, su 20, V 1,000. k = 0.5, sc = 1.1, dc = 1.2, ic = 1.
  q = 20 x 5.141593 x 1.1 x 1.2 + 6 = 141.7380 kPa. **Capacity = 8 q = 1,133.904 kN**, utilisation
  0.8819. Table 1,133.9044.
* **H2 (clay, H and M across B).** B 5, L 10, D 0.5, su 20, V 1,000, H 250, M 500. e = 0.5, B' = 4,
  A' = 40, k = 0.125, sc = 1.08, dc = 1.05, m = 250/800 = 0.3125, ic = 0.5 + 0.5 x 0.829156 = 0.914578.
  q = 20 x 5.141593 x 1.08 x 1.05 x 0.914578 + 3 = 109.6502 kPa. **Capacity = 4,386.006 kN.** Table
  4,386.0064.
* **H3 (sand, plain).** B 2, L 4, D 1, phi' 30, gamma' 10. Nq = 18.40112, Ngamma = 15.06981,
  sq = 1.288675, sgamma = 0.8, dq = 1 + 2 x 0.577350 x 0.25 x 0.5 = 1.144338. q = 10 x 18.40112 x
  1.288675 x 1.144338 + 0.5 x 10 x 2 x 15.06981 x 0.8 = 271.3576 + 120.5585 = 391.9161 kPa.
  **Capacity = 3,135.329 kN.** Table 3,135.3285.
* **H4 (sand, H and M across B).** B 5, L 10, D 0.5, phi' 35, V 10,000, H 1,000, M 2,500. B' = 4.5,
  A' = 45, k = 0.1111, Nq = 33.29609, Ngamma = 33.92095, sq = 1.315093, sgamma = 0.82, dq = 1.028294,
  r = 0.1, iq = 0.95^5 = 0.773781, igamma = 0.93^5 = 0.695688. q = 5 x 33.29609 x 1.315093 x 1.028294 x
  0.773781 + 0.5 x 10 x 4.5 x 33.92095 x 0.82 x 0.695688 = 174.2028 + 435.3907 = 609.5935 kPa.
  **Capacity = 27,431.71 kN.** Table 27,431.708.
* **H5 (c'-phi soil with H).** B 5, L 10, D 0.5, phi' 20, c' 20, gamma' 8, V 1,000, H 100.
  Nc = 14.83471, Nq = 6.399394, Ngamma = 2.947828, sc = 1.215690, sq = 1.181985, dq = 1.031515,
  k = 0.1, dc = 1.04, r = 100/(1,000 + 50 x 20/tan 20) = 0.026685, iq = 0.935045, igamma = 0.910028,
  ic = 0.923015. q = 346.2374 + 29.1823 + 42.9217 = 418.3414 kPa. **Capacity = 20,917.07 kN.** Table
  20,917.069.
* **H6 (clay, base slides).** B 1, L 1, su 5, V 100, H 10. Sliding resistance su A' = 5 kN < 10 kN,
  so the base slides. **Capacity = 0**, utilisation infinite. Table 0.
* **H7 (the break).** Drained, B 5, L 10, D 0.5, c' 1, gamma' 8, V 100, H 5. At phi' = 0: sc = 1.1,
  dc = 1.04, ic = 0.5 + 0.5 sqrt(1 - 5/50) = 0.974342, q = 5.141593 x 1.1 x 1.04 x 0.974342 + 4 =
  9.731060 kPa, **capacity = 486.553 kN**. At phi' = 0.1: Nc = 5.164731, Nq = 1.009014,
  sc = 1.097683, dc = 1.04, ic = 0.951337, q = 9.648693 kPa, **capacity = 482.435 kN**. Table
  486.5530 and 482.4347.

## Deckhand tool against the table

The Deckhand MCP tool `mudmat_bearing_capacity` (server commit c6f946f9, a JavaScript port of
`mudmat_bearing_capacity`) was called at 14 table nodes, in all seven tables. The calls cover the
smallest and largest footprint and strength, phi' 1 and 45, a base that slides, moment across B and
along L, D > B' (two cells), and c' > 0 with H. At the ten cells with D < B' and no drained c' > 0,
the largest relative difference across capacity, sliding resistance, q_ult and the effective
dimensions is 1.88e-15. Including the bearing factors raises the maximum to 1.94e-15 for Nγ
at the sand footprint with B = L = 0.5 m, D = 0 and phi' = 1 deg. The comparison covers all
eleven factors at seven cells and omits dc at the other three (see below).
One call through the chat connector gave the same numbers as the captured
endpoint response. The tool still holds k at 1 above D/B' = 1, and the module has used
k = arctan(D/B') there since #6073, so the two D > B' cells differ: clay B 1, L/B 3, D 2, su 50 gives
1,187.717 kN from the tool and 1,222.975 kN from the table (2.97 % above the tool), and sand B 10, L/B 5, D 20,
phi' 45 gives 23,580,391 kN and 23,877,931 kN (1.26 %). The test and `summary.json` leave them out
(`deckhand.skipped`, with the reason) until the tool is ported again. The tool was also captured
before #6300, so it gives a drained dc = dq - (1 - dq)/(Nc tan phi') where the module gives
1 + 0.4 k. With c' = 0 the dc term is zero, so the three drained c' = 0 cells with D < B' are compared
without dc: dc is not compared at those three cells. (A fourth drained c' = 0 cell, sand B 10,
L/B 5, D 20, is one of the two D > B' cells skipped above.) The two cells with c' > 0 are skipped: phi' 20, c' 20, B 5 gives 20,872.992 kN from the tool
and 20,917.069 kN from the table (0.21 %), and phi' 1, c' 5, B 1 gives 64.493 kN and 64.664 kN
(0.27 %).

## Values and sources

| Value | Used | Checked against | Status |
|---|---|---|---|
| Nq = exp(pi tan phi) tan^2(45 + phi/2), Nc = (Nq - 1) cot phi | module | Qureshi et al. (2026), Geotech. Eng. J. SEAGS & AGSSEA, doi 10.14456/seagj.2026.4, Eqs. 33-34; Wikipedia, "Bearing capacity" (Nq in the equivalent (1 + sin phi)/(1 - sin phi) form) | confirmed |
| Nc = 2 + pi at phi = 0 | module | Molina and Kellezi (2016), 25th EYGEC, ISSMGE online library, Eq. 2 (2 + pi, additive undrained form); USACE EM 1110-1-1905, Table 4-4, phi = 0 row (cited by the first reader, not read; HTTP 403 here) | confirmed |
| Ngamma = 1.5 (Nq - 1) tan phi (Brinch Hansen 1970) | module | Lyamin, Salgado, Sloan and Prezzi, "Two- and three-dimensional bearing capacity of footings in sand" (author copy, Purdue, 26 Nov 2006), Eq. 5; Qureshi et al., Eq. 35 | confirmed |
| sgamma = 1 - 0.4 B/L | module | Lyamin et al., Table 1; Qureshi et al., Eq. 38 | confirmed |
| sq = 1 + (B/L) tan phi | module | Lyamin et al., Table 1 and Qureshi et al., Eq. 22, both give this as **Vesic's** (1973) form; both give Brinch Hansen's (1970) as 1 + (B/L) sin phi (Eq. 36) | confirmed as Vesic's form; the module attributes it to Vesic (1973) in the `_shape_factors` docstring (#8204) |
| dq = 1 + 2 tan phi (1 - sin phi)^2 k, k = D/B (D/B <= 1), arctan(D/B) above; dgamma = 1 | module (arctan(D/B) above D/B = 1 since #6073; before, k was held at 1) | Lyamin et al., Table 2; Qureshi et al., Eqs. 26-31 | confirmed |
| sc = 1 + (B/L) Nq/Nc | module | Qureshi et al., Eqs. 19 and 37 | **assumed** (one source) |
| Drained dc = 1 + 0.4 k for phi' > 0 (#6300) | module | Brinch Hansen (1970), DGI Bulletin 28, not read here. Lyamin et al., Table 2 gives only dq and dgamma, no dc | **assumed** |
| Undrained sc = 1 + 0.2 B/L, dc = 1 + 0.4 k | module (as a product; the Brinch Hansen form is additive, #5989) | Qureshi et al., Eqs. 18, 27 (additive s'c, d'c); Molina and Kellezi, Eq. 2 (additive form, no values) | **assumed** (values from one source) |
| iq = (1 - 0.5 H/(V + A c cot phi))^5, igamma = (1 - 0.7 H/(...))^5, ic = iq - (1 - iq)/(Nq - 1) | module | Qureshi et al., Eqs. 39-41. Van Baars, "100 year Prandtl's wedge" (University of Luxembourg report), Eq. 12.3, attributes a different inclination form to Brinch Hansen (1970) | **assumed** (one source; another differs) |
| Undrained ic = 0.5 + 0.5 sqrt(1 - H/(A' su)) | module (as a product) | not found in a public source fetched here | **assumed** |
| Effective area B' = B - 2e, L' = L - 2e | module | FHWA GEC 6, Eqs. 6-6 and 6-7; USACE EM 1110-1-1905, Eqs. 4-4a and 4-4b (both cited by the first reader, not read; HTTP 500 and 403 here) | **assumed** until read here |
| Axis ranges | axes | the Deckhand tool limits | not a code value |

Table 4: Sources. No licensed text is quoted, and no copy of a standard was used. The module cites
DNV-RP-C212 without an edition or clause, and the Deckhand tool says the edition is not established.
The USACE EM 1110-1-1905 and FHWA GEC 6 PDFs could not be fetched here (HTTP 403 or 500, 23 and
24 Dec 2026). The second reader downloaded Molina and Kellezi (2016) from the ISSMGE library and
read Eq. 2 on p. 278. Qureshi et al., Eq. 52.1 is no longer cited for Nc(0): its left side is gc,
and the 5.14 there is in a denominator.

## Rebuild

```
python scripts/lookup/build_mudmat_table.py
```

The last build took about 110 s for the refined tables and 29 s for the base grids, plus the
timing sample, and the build peaks at about 0.7 GB of
memory. The numbers in this README come from `summary.json`; timings vary from run to run.
