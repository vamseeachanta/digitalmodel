# Tank sloshing natural periods as lookup tables (P14 module 12)

**Answer.** Three tables, 57,143 cells. The rectangular tank (20,000 cells) and the upright
cylinder (19,939 cells) keep every invariant in every cell. The horizontal cylinder
(17,204 cells) breaks one: the periods of modes 3 and 4 rise as the fill rises from 0.02 to
half fill, and the mode 2 period rises from 0.02 to fill 0.4875, one grid interval short of half
fill, at every diameter (7,276 neighbour pairs in 2,516 cells); mode 1 keeps it. That is
issue #6295; whether the exact theory does the same is not settled here. Testing unusual inputs
found three input-checking faults, #6296, #6297 and #6298; none of them reaches a table cell.
The Deckhand tool `tank_sloshing_period` matches the table at all 14 nodes checked (largest
relative difference 0). Seven hand calculations agree with the table to 7 figures.

## What is built

* `src/digitalmodel/lookup/sloshing.py`: three tables. Each cell calls the module code and
  repeats no formula for the tabulated periods:
  * `rectangular`: `hydrodynamics.sloshing.rectangular_tank_periods`, and for mode 1 also
    `naval_architecture.tank_sloshing.tank_natural_frequency_hz` (the second path to the same
    relation);
  * `upright_cylinder`: `hydrodynamics.sloshing.cylindrical_tank_periods`, with
    `api650_convective_period` (the function the Deckhand tool ports) in the same cell;
  * `horizontal_cylinder`: `hydrodynamics.sloshing.horizontal_cylinder_periods`
    (equivalent-rectangle method).
* `scripts/lookup/build_sloshing_table.py`: builds the tables and writes `summary.json` in this
  folder; the tables (CSV, Parquet, meta JSON) and the full violation list go to
  `reports/lookup/sloshing/`, which git ignores.
* `tests/lookup/test_sloshing_lookup.py`: small grids, the hand checks, the Deckhand cells,
  unusual inputs and a rebuild against `summary.json`.

The sweep tool (`digitalmodel.lookup.table`, `digitalmodel.lookup.invariants`) is unchanged.

## Grid

| Table | Axes | Base grid | Refined |
|---|---|---|---|
| `rectangular` | tank length L 1-200 m; fill depth h 0.1-100 m | 15 x 19 = 285 | 125 x 160 = 20,000 (4 passes, stopped at the 20,000 cap) |
| `upright_cylinder` | diameter D 1-200 m; fill depth h 0.1-100 m | 15 x 19 = 285 | 127 x 157 = 19,939 (4 passes, stopped at the cap) |
| `horizontal_cylinder` | diameter D 1-200 m; fill = depth / D, 0.02-0.98 | 68 x 15 = 1,020 | 68 x 253 = 17,204 (6 passes) |

Table 1: Sweep definition. Building all three takes a few seconds (1.4 s and 3.2 s measured; it depends on the machine).

* **Ranges.** The module states no limits for these functions. L, D and h use the input limits
  of the Deckhand tool (D 1-200 m, H 0.1-100 m) for every table, so the tables can be compared.
  The fill range is the module's `OVAL_FILL_LIMITS` (0.02-0.98).
* **Mode number.** Not an axis: the sweep refines every axis by midpoints, and a mode number has
  no midpoint. Every cell holds modes 1 to 4 as `T1_s` .. `T4_s`. Four is the number of roots of
  J1' the upright-cylinder function holds; the rectangle gives modes n = 1, 3, 5, 7 (the
  antisymmetric modes) and the horizontal cylinder its first four antisymmetric modes.
* **Refinement.** A midpoint is added where the result bends: where neighbouring
  `depth_factor` = sqrt(tanh(k1 h)) differ by more than 0.01 (rectangle, upright cylinder), or
  neighbouring `lambda1` = omega1^2 R / g differ by more than 0.02 (horizontal cylinder). Sizes
  and depths refine geometrically, the fill linearly. The horizontal-cylinder shape factor does
  not depend on D, so that table starts with 24 diameters per decade instead.
* **Gravity.** 9.80665 m/s2, the module default. The API 650 period has its own constants and
  no gravity input.

## Invariants (every cell)

1. No NaN or infinite output.
2. Every mode period does not rise as the fill depth (or fill fraction) rises.
3. Every mode period does not fall as the tank length (or diameter) rises, at the same fill.
4. A higher mode has a shorter period: T1 > T2 > T3 > T4.
5. Rectangle and upright cylinder: every mode period is not below its deep-water limit
   2 pi / sqrt(g k) or its shallow-water limit 2 pi / (k sqrt(g h)), with k = n pi / L or
   eps / R. Because tanh x <= 1 and tanh x <= x, linear theory never goes below either, so with
   invariant 2 the period falls toward the deep-water limit as the depth rises.
6. Rectangle: the naval-architecture first-mode period equals `T1_s` (relative 1e-12).
7. Upright cylinder: the API 650 period over the linear first-mode period lies in [0.99, 1.0].

| Table | Breaks | Where |
|---|---|---|
| `rectangular` | 0 | |
| `upright_cylinder` | 0 | Tc / T1 is 0.99505 to 0.99537 in every cell |
| `horizontal_cylinder` | 7,276 pairs in 2,516 cells: T2 2,380, T3 2,448, T4 2,448 | T2 rises over 35 of the 36 fill intervals from 0.02 to 0.4875 and falls from 0.4875 to 0.5; T3 and T4 rise over all 36 from 0.02 to 0.5; every D; mode 1 keeps every invariant |

Table 2: Invariant breaks. The base grid gives 476 breaks of each of T2, T3 and T4 in the
horizontal cylinder and none elsewhere.

**Why the horizontal cylinder breaks (#6295).** The equivalent-rectangle method uses a
rectangle of free-surface width b_s and depth h_eq; the period of antisymmetric mode n is
2 pi / sqrt(g k tanh(k h_eq)) with k = n pi / b_s. The width b_s grows with the fill up to half
fill, which lengthens the period; the growing depth raises tanh(k h_eq), which shortens it.
Near half fill tanh(k h_eq) is close to 1 for the higher modes (n = 3, 5, 7 at fill 0.5: 0.9988,
1.0000, 1.0000), so the width governs and the period rises. At low fill it is not close to 1
(fill 0.02: 0.4224, 0.6358, 0.7824), and there the period still rises because the width grows
faster than tanh(k h_eq). In the last interval below half fill, 0.4875 to 0.5, the width grows
very little (d b_s / d fill is 0 at half fill) and for mode 2 (n = 3) the depth term governs:
T2 falls from 0.924836227605 s to 0.924834120710 s at D 2 m, and the same at every D because
the period scales with sqrt(D). Modes 3 and 4 rise up to 0.5 on this grid. A
shallow-water estimate for a nearly empty circular tank suggests the exact higher modes may also
rise with fill; that estimate is **assumed** (not confirmed from two sources), so the issue
asks for a check against an exact solution. The test treats breaks in modes 2-4 at fill <= 0.5
as known and fails on any other break.

## Hand checks

g = 9.80665 m/s2. Values to 7 figures; the table matches each to better than 3 parts in 10^7.

* **H1, rectangle, mode 1, L 10 m, h 5 m.** k = pi/10 = 0.3141593; kh = 1.570796;
  tanh = 0.9171523; omega^2 = g k tanh = 2.825609; omega = 1.680955; T = 2 pi / omega =
  **3.737867 s**.
* **H2, rectangle, mode 3 (n = 5), L 10 m, h 5 m.** k = 5 pi/10 = 1.570796; kh = 7.853982;
  tanh = 0.9999997; omega^2 = 15.40425; omega = 3.924824; T = **1.600883 s**.
* **H3, rectangle, shallow, L 200 m, h 0.1 m.** k = 0.01570796; kh = 0.001570796;
  tanh = 0.001570795; omega^2 = 2.419692e-4; omega = 0.01555536; T = **403.9242 s**. The
  shallow-water limit 2L / sqrt(g h) = 403.9240 s.
* **H4, upright cylinder, mode 1, D 30 m, h 15 m.** R = 15 m; eps = 1.84118378;
  k = eps/R = 0.1227456; kh = 1.841184; tanh = 0.9509086; omega^2 = 1.144631;
  omega = 1.069874; T = **5.872827 s**.
* **H5, upright cylinder, mode 4, D 30 m, h 15 m.** eps = 11.7060049; k = 0.7804003;
  kh = 11.706; tanh = 1.0000000; omega^2 = 7.653113; omega = 2.766426; T = **2.271228 s**.
* **H6, API 650, D 20 m, H 10 m.** 3.68 H / D = 1.84; tanh = 0.9507951;
  Ks = 0.578 / sqrt(0.9507951) = 0.5927675; sqrt(D) = 4.472136; Tc = 1.8 Ks sqrt(D) =
  **4.771686 s**.
* **H7, horizontal cylinder, half fill, D 2 m.** R = 1 m; b_s = 2 m; h_eq = pi/4 m;
  k = pi/2 = 1.570796; k h_eq = 1.233701; tanh = 0.8436494; omega^2 R / g = 1.325201;
  T = **1.742925 s**. In Dodge's parameter omega_1 sqrt(a/g), with a = R, this is
  sqrt(1.325201) = 1.151174. Dodge (2000), Eq. (1.42), prints [pi tanh(pi^2/16)]^0.5 = 1.3
  (1.313209 unrounded) for the same equivalent rectangle; the module's value is 12.3 % lower,
  so (1.42) does not confirm it. Dodge's own Eq. (1.19a) with width 2a and depth pi a/4 gives
  omega^2 a / g = (pi/2) tanh(pi^2/8), the module's value; Dodge reads 1.2 from his Figure 1.9.

## Deckhand tool check

The Deckhand MCP tool `tank_sloshing_period` ports `api650_convective_period` (server commit
c6f946f, called on 23 Dec 2026). It was called at 14 nodes of the upright-cylinder grid, from
D 1 m, H 0.1 m to D 200 m, H 100 m (`tests/lookup/data/sloshing_deckhand_cells.json`). At every
node its period equals `Tc_api650_s` and a direct module call (relative difference 0), and
1.8 Ks sqrt(D) from its own Ks gives its period. The tool gives only the API 650 period; at the
same nodes the linear first-mode period `T1_s` is 0.47 % to 0.50 % longer.

## How to read the table

```python
from digitalmodel.lookup import sloshing as sl, spread

t = sl.build_table("rectangular")            # under 1 s; or read_csv() a saved table
r = sl.lookup_period(t, L=12.0, h=3.0)       # multilinear between nodes
r.values["T1_s"], r.values["T2_s"]           # periods, s
r.trusted                                    # False if a point was clamped to the grid
spread(t, {"L": 12.0, "h": 3.0}, "T1_s")     # range over the neighbouring cells
```

`lookup_period` takes exactly the table's axes (L, h; D, h; or D, fill) as finite real scalars.
The tables hold g = 9.80665 m/s^2 and no other input, so any other key, `g` included, raises
`ValueError`; call the cell function directly for another gravity.

* Columns: the axes; `T1_s` .. `T4_s`; for the rectangle and upright cylinder the bound columns
  `Tn_deep_s`, `Tn_shallow_s` and `depth_factor`; `T1_naval_s` (rectangle); `Tc_api650_s` and
  `api650_over_T1` (upright cylinder); `h_m` and `lambda1` (horizontal cylinder).
* Interpolation error against a direct call, 2,000 random points per table: the largest
  relative error in T1 is 0.038 % (rectangle), 0.039 % (upright cylinder) and 0.030 %
  (horizontal cylinder). One lookup takes about 16 us; a direct call 3 to 15 us. The table is
  for the invariant sweep and the spread band, not for speed.
* `lookup_period` refuses a NaN or infinite input and names a missing axis. A point outside the
  grid is clamped to the edge and listed in `outside_grid`.
* The horizontal-cylinder periods of modes 2 to 4 below half fill carry #6295.

## Sources

Each value was checked against the source named; "confirmed" means two sources agree.

| Value | Sources | Status |
|---|---|---|
| Rectangle: omega_n^2 = g (n pi / L) tanh(n pi h / L), antisymmetric modes n = 1, 3, 5 ... | F. T. Dodge, *The New "Dynamic Behavior of Liquids in Moving Containers"*, Southwest Research Institute, 2000 (update of NASA SP-106), Eq. (1.19a), written with (2n - 1); B. Bauerlein and K. Avila, J. Fluid Mech. 2021, doi 10.1017/jfm.2021.576 (arXiv 2011.02726 PDF, p. 5), section 2.1, Eq. (2.2), the general relation for any n, written with the tank width w; Dodge (1.19a) gives the odd-mode selection | confirmed |
| Upright cylinder: omega_n^2 = (g xi_n / R) tanh(xi_n h / R) | Dodge (2000), Eq. (1.40); P. A. Marques et al., Applied Thermal Engineering 2023 (arXiv 2212.12246), Eq. (5) with no surface tension | confirmed |
| Roots of J1'(x) = 0: 1.841, 5.331, 8.536 | Dodge (2000), Eq. (1.41); Wolfram MathWorld, "Bessel Function Zeros" (1.8412, 5.3314, 8.5363) | confirmed |
| Fourth root 11.7060 | MathWorld; SciPy `jnp_zeros(1, 4)` gives 11.7060049, as the module holds | **assumed** (one source plus a computation) |
| API 650 Annex E: Tc = 1.8 Ks sqrt(D), Ks = 0.578 / sqrt(tanh(3.68 H / D)) | E. N. Wami et al., J. Sci. Eng. Res. 2017, 4(8):318-329, section 2.2.2.1 (citing API 650, 2007). API's own 12th-edition Addendum 2 was searched and does not state it | **assumed** (one source) |
| Horizontal cylinder, half fill, equivalent rectangle: (1.19a) with width 2a, depth pi a/4 gives omega_1 sqrt(a/g) = 1.151; (1.42) prints 1.3 and Figure 1.9 reads 1.2 | Dodge (2000), Eq. (1.19a), Eq. (1.42) and Figure 1.9, p. 17 | one source; (1.42) does not agree with the substitution (12.3 %); used as a hand check only |

Dodge's Table 3.2 prints xi_2 = 5.329 and xi_3 = 8.531, which differ from his Eq. (1.41) and
from MathWorld; the module uses 5.33144277 and 8.53631637. No standard text is reproduced here.
