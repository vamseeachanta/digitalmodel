# Semisubmersible heave lookup tables (P14 module 24)

**Answer.** Four tables, 161,676 cells, built by the lookup sweep tool (unchanged) on
`naval_architecture.semisub_heave.heave_screen`. Every cell keeps every invariant: 0 breaks.
The waterplane area, the added mass and the natural period equal the hand formulas in every cell
(relative 1e-12), and the module uses `T_n = 2 pi sqrt((m + a) / (rho g A_wp))` in every cell.
Testing unusual inputs found three faults in the module, filed and not fixed here: #6436
(booleans accepted as numbers), #6437 (NumPy integer sizes overflow to a negative area) and #6438
(overlapping members counted twice). None of them reaches a table cell. The Deckhand tool
`semisub_heave` matches the table in deep water at 12 cells (largest relative difference
7.2e-15) and over its whole 5-30 s RAO table on a live call (9.1e-15). In finite depth it differs,
as already filed in aceengineer-website #514. Five hand calculations agree to 7 figures.

`summary.json` holds every number below; `scripts/lookup/build_semisub_heave_table.py` rebuilds it
(about 7 minutes, one process per table). The tables themselves go to the git-ignored
`reports/lookup/semisub_heave/`.

## What is tabulated

Each cell calls `heave_screen` and stores what it returns: waterplane area, stiffness, heave added
mass, natural period `T_n`, cancellation period `T_c` (NaN where the module finds none between 3
and 60 s) and the heave RAO at 8, 12, 16, 20 and 25 s and at `T_n`. The hull is built by
`digitalmodel.lookup.semisub_heave.members`:

* two rectangular pontoons, `b_p` wide, `h_p` high and 120 m long, centred at y = +/-30 m, keel at
  z = -T;
* `n` circular columns of diameter `D_c`, `n / 2` on each pontoon at 60, 40 or 30 m pitch, from the
  pontoon top to 20 m above still water;
* mass = displacement, `rho (n pi D_c^2 / 4 (T - h_p) + 2 L_p b_p h_p)`: the hull floats freely;
* added mass from the module's pontoon coefficient path, `C_a rho (pi / 4) b_p^2 L_p` per pontoon;
* damping `B = 2 zeta sqrt(C (M + A))`, with C and M + A as the module returns them;
* deep water, heading 0 deg, seawater 1.025 t/m3, g = 9.80665 m/s2 (the module defaults).

A column can be wider than its pontoon (`column_overhangs`, 14,700 cells per table). The module
sums face pressures member by member, so the overhanging part of the column bottom is loaded
correctly.

| Table | Axes | Base cells | Refined cells | Breaks |
|---|---|---|---|---|
| `columns_4` | D_c 6-24 m, T 13-40 m, b_p 6-30 m, h_p 4-12 m, Ca 0.5-2.5, zeta 0.005-0.5 | 36,750 | 9 x 7 x 5 x 5 x 5 x 6 = 47,250 (cap) | 0 |
| `columns_6` | same | 36,750 | 47,250 (cap) | 0 |
| `columns_8` | same | 36,750 | 47,250 (cap) | 0 |
| `rao_curve` | wave period 5-30 s, zeta 0.005-0.5; the 4-column hull H1 below | 156 | 246 x 81 = 19,926 (cap) | 0 |

The column count is not an axis: the sweep tool refines every axis by midpoints, and a count has
no midpoint. The module states no limits beyond positivity, so the ranges cover usual
semisubmersible proportions; the Deckhand tool allows sizes to 200 m and damping to
100,000 kN s/m. `T_n` runs from 7.07 to 135.2 s (4 columns), 5.89 to 110.6 s (6) and 5.20 to
95.9 s (8). The module finds no cancellation period in 6,972, 4,956 and 4,368 cells.

Refinement adds midpoints where neighbouring `T_n` differ by more than 0.25 s or neighbouring
log10 resonant RAOs by more than 0.1. In the 6-axis tables one pass reaches the 50,000-cell cap
and adds two `D_c` nodes. In `rao_curve` five passes add 220 period nodes and 75 damping nodes; 32
period nodes lie within 1 s of `T_c` = 23.47 s.

## Invariants on every cell

1. no NaN or infinite value in the always-defined outputs;
2. the module's waterplane area equals `n pi D_c^2 / 4`, and its added mass equals
   `2 C_a rho (pi / 4) b_p^2 L_p` (relative 1e-12);
3. `T_n = 2 pi sqrt((m + a) / (rho g A_wp))` with those hand values (relative 1e-12);
4. more waterplane area never lengthens `T_n`: in each cell a paired call with `D_c` 0.1 % larger
   and the same mass and added mass; and along `D_c` with mass = displacement, since
   `(m + a) / (rho g A_wp) = (T - h_p) / g + (rho V_p + a) / (rho g A_wp)` falls as `A_wp` rises;
5. more mass never shortens `T_n`: a paired call with mass 0.1 % larger, and along `T` (more
   displacement, the same waterplane);
6. more added mass never shortens `T_n`: a paired call with `C_a` 0.1 % larger, and along `Ca` and
   `b_p`;
7. damping does not change `T_n` (along `zeta`, and the damped call returns the same `T_n`);
8. more damping never raises the RAO at any tabulated period (along `zeta`, every table).

`T_n` is not monotone in `h_p`: a taller pontoon at the same draught adds `2 L_p b_p dh` of volume
and removes `A_wp dh`, so the sign depends on the hull. That is not declared as an invariant.

## How to read the table

```python
from digitalmodel.lookup import semisub_heave as sh, spread
t = sh.build_table("columns_4")          # about 2 minutes; or read_csv() of a saved build
r = sh.lookup_heave(t, D_c=14.0, T=22.0, b_p=13.0, h_p=7.5, Ca=1.4, zeta=0.04)
r.values["Tn_s"], r.trusted              # trusted is False when a point is clamped to an edge
spread(t, {"D_c": 14.0, "T": 22.0, "b_p": 13.0, "h_p": 7.5, "Ca": 1.4, "zeta": 0.04}, "Tn_s")
sh.heave_cell(D_c=14.0, T=22.0, b_p=13.0, h_p=7.5, Ca=1.4, zeta=0.04, n_columns=4)  # direct
```

Against direct calls at 300 random points per table:

| Output | Median relative error | 90th percentile | Largest |
|---|---|---|---|
| `Tn_s` | 0.37-0.40 % | 0.91-0.95 % | 1.6 % |
| `Tc_s` | 0.28-0.29 % | 0.75-0.86 % | 4.5 % |
| `rao_res_m_m` via `rao_res_log10` | 6.1-7.1 % | 22-23 % | 38 % to 7.8 times |
| `rao_T20_m_m` | 3.7-6.2 % | 134-144 % | 31 to 138 times |

Use the 6-axis tables for `T_n` and `T_c`. Their RAO columns are review values: between nodes the
RAO passes through cancellation dips and the resonance peak, which a 6-axis grid of 47,250 cells
cannot follow. For the RAO of one hull use `rao_curve` (or call `heave_cell` directly):

| `rao_curve`, 1,000 random points | Median | 90th percentile | Largest |
|---|---|---|---|
| relative error | 0.019 % | 0.16 % | 22 times |
| absolute error | 5.3e-5 m/m | 3.8e-4 m/m | 0.022 m/m |

The largest errors are in a narrow dip near 8.8 s, between period nodes 8.5 and 9.0 s whose RAOs
are close to each other. Midpoint refinement compares neighbouring nodes only, so it does not see
a dip that lies wholly between two similar values. 36 of the 1,000 points are off by more than 1 %.
A lookup takes about 0.2-0.3 ms; a direct call about 9-13 ms.

## Hand checks

`L_p` = 120 m, rho = 1.025 t/m3, g = 9.80665 m/s2, `C = rho g A_wp`,
`V = A_wp (T - h_p) + 2 L_p b_p h_p`, `m = rho V`, `a = 2 C_a rho (pi / 4) b_p^2 L_p`.

| Cell | n, D_c, T, b_p, h_p, Ca | A_wp (m2) | m (t) | a (t) | C (kN/m) | (m + a) / C (s2) | T_n hand (s) | Table (s) |
|---|---|---|---|---|---|---|---|---|
| H1 | 4, 12, 20, 12, 8, 1.5 | 452.3893 | 29,180.389 | 41,732.917 | 4,547.3345 | 15.594477 | 24.81220 | 24.81220045 |
| H2 | 4, 6, 13, 6, 4, 0.5 | 113.0973 | 6,947.323 | 3,477.743 | 1,136.8336 | 9.170265 | 19.02702 | 19.02702187 |
| H3 | 6, 15, 25, 18, 10, 1.0 | 1,060.2875 | 60,581.921 | 62,599.375 | 10,657.8153 | 11.557837 | 21.36083 | 21.36083165 |
| H4 | 8, 24, 40, 30, 12, 2.5 | 3,619.1147 | 192,428.593 | 434,717.883 | 36,378.6763 | 17.239398 | 26.08801 | 26.08800778 |
| H5 | 8, 24, 13, 6, 4, 0.5 | 3,619.1147 | 39,290.333 | 3,477.743 | 36,378.6763 | 1.175636 | 6.812653 | 6.812653193 |

H1 in full: `A_wp = 4 pi 12^2 / 4 = 452.3893 m2`; `V = 452.3893 x 12 + 2 x 120 x 12 x 8 =
28,468.672 m3`, `m = 29,180.389 t`; `a = 2 x 1.5 x 1.025 x pi / 4 x 144 x 120 = 41,732.917 t`;
`C = 1.025 x 9.80665 x 452.3893 = 4,547.3345 kN/m`; `T_n = 2 pi sqrt(70,913.306 / 4,547.3345) =
2 pi x 3.948997 = 24.81220 s`.

## Deckhand tool check

`tests/lookup/data/semisub_heave_deckhand_cells.json` holds the tool's answers for 12 table nodes
(4 to 8 columns, every axis end and middle), run through `mcp-server/local.js` at the live service
commit `c6f946f`, and one live call on H1 at zeta 0.05 with its full 5-30 s RAO table. The local
and live answers for H1 agree exactly. The tool takes the total added mass, not the coefficient,
so each call passes the table's `added_mass_t`; it shares it by plan area, which gives each
identical pontoon the same half. The damping range of the tool ends at 100,000 kN s/m; the cell
first chosen for the largest 4-column hull at zeta 0.5 needs 102,287 kN s/m, so that cell is
checked at zeta 0.2.

* Waterplane area, added mass, `T_n`, `T_c` and the RAO at 8, 12, 16, 20 and 25 s: largest relative
  difference 7.2e-15.
* Live call, all 26 RAO values against `rao_curve` at zeta 0.05: 9.1e-15.
* At 100 m water depth (H1) the tool gives the same `T_n` but a different RAO: 0.448 against
  the module's 0.343 at 20 s, and `T_c` 23.06 s against 22.31 s. The tool's added-mass term uses `cosh` where the module uses `sinh` since
  #5498. That is aceengineer-website #514, already open.

## Unusual inputs

* The table cells refuse NaN, infinity, zero, negative values and booleans on every axis, and an
  unknown column count; NumPy integer and float scalars give the same row as floats.
  `lookup_heave` refuses NaN and infinity and accepts NumPy scalars.
* The module: NaN, infinity and zero in mass, depth, heading, damping and periods are refused.
  Booleans are taken as 1 and 0 (#6436). `Member` multiplies NumPy integer sizes in their own type:
  an `np.int16` 200 m x 200 m plate has area -25,536 m2 and `heave_screen` stops with a KeyError
  (#6437). Overlapping members are summed (#6438). A float size of 1e200 m raises OverflowError,
  not ValueError (not filed: no finite wrong answer). `damping_kn_s_m = 0` is treated as no damping,
  as the docstring says.

The tests (`tests/lookup/test_semisub_heave_lookup.py`) pin the expected outcome of each module
probe and name the issue for any other outcome, so they stay green after the fixes.

## Sources

* `T_n = 2 pi sqrt((M + A) / C)`, `C = rho g A_wp` and the Froude-Krylov method: the module cites
  Faltinsen, *Sea Loads on Ships and Offshore Structures* (Cambridge University Press, 1990),
  Ch. 3 and 4; the book's publication is confirmed from the publisher's page and library records.
  The table checks the module against its own stated form; no value is taken from the book.
* g = 9.80665 m/s2: NIST CODATA value of `g_n` (exact) and BIPM, 3rd CGPM (1901), Declaration 2
  (980.665 cm/s2). Confirmed.
* Seawater 1.025 t/m3: the module default. DNV-RP-C205 (October 2010) Table F-1 gives 1025.9 kg/m3
  at 15 deg C and 1024.7 kg/m3 at 20 deg C (salinity 35 per mille). One source: **assumed**.
* Pontoon coefficient range 0.5-2.5: DNV-RP-C205 (October 2010) Table D-1 gives 2D vertical
  added-mass coefficients of a rectangle from 1.14 (a/b = 10) to 2.23 (a/b = 0.1) on the reference
  area `pi a^2`, the module's `(pi / 4) b^2`. No second public source was found: **assumed**. The
  swept range is wider than those values on purpose.

Values only; no standard text is reproduced.
