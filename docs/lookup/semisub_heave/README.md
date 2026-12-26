# Semisubmersible heave lookup tables (P14 module 24)

Use the three hull tables to screen natural periods. Check the cancellation period only
when the lookup has a finite value and no flag boundary. Use a direct calculation for
response near a peak or dip. Screening result. Verify with a qualified engineer before use.

The four tables contain 161,676 cells with zero invariant violations. The hand formulas
for waterplane area, added mass and natural period agree within a relative tolerance of
1e-12 at every hull node. Five worked periods agree to seven significant figures.
The deep-water checks use recorded tool responses. The finite-depth difference is
outside the scope of these tables.

Run `python scripts/lookup/build_semisub_heave_table.py` to rebuild `summary.json`.
The builder writes the tables and violation records to the git-ignored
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

A separate table for each count avoids fractional columns during midpoint refinement.
The synthetic geometry requires submerged pontoon tops and no member overlap.
`T_n` runs from 7.07 to 135.2 s (4 columns), 5.89 to 110.6 s (6) and 5.20 to
95.9 s (8). The module finds no cancellation period in 6,972, 4,956 and 4,368 cells.

Refinement adds midpoints where neighbouring `T_n` differ by more than 0.25 s or neighbouring
log10 resonant RAOs by more than 0.1. In the 6-axis tables one pass reaches the 50,000-cell cap
and adds `D_c` nodes at 7.5 and 10.5 m. In `rao_curve` five passes add 220 period nodes and 75 damping nodes; 32
period nodes lie within 1 s of `T_c` = 23.47 s.

## Invariants on every cell

1. no NaN or infinite value in the always-defined outputs;
2. the module's waterplane area equals `n pi D_c^2 / 4`, and its added mass equals
   `2 C_a rho (pi / 4) b_p^2 L_p` (relative 1e-12);
3. `T_n = 2 pi sqrt((m + a) / (rho g A_wp))` with those hand values (relative 1e-12);
4. more waterplane area never lengthens `T_n`: in each cell a paired call with `D_c` 0.1 % larger
   and the same mass and added mass. At a custom grid limit where widening would cause overlap,
   the comparison uses a diameter 0.1 % smaller. The period also falls along `D_c` with mass = displacement, since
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
t = sh.build_table("columns_4")          # or load the saved CSV with read_csv()
r = sh.lookup_heave(t, D_c=14.0, T=22.0, b_p=13.0, h_p=7.5, Ca=1.4, zeta=0.04)
r.values["Tn_s"], r.trusted, r.flag_boundary  # 22.647 s, False, ["column_overhangs"]
spread(t, {"D_c": 14.0, "T": 22.0, "b_p": 13.0, "h_p": 7.5, "Ca": 1.4, "zeta": 0.04}, "Tn_s")
sh.heave_cell(D_c=14.0, T=22.0, b_p=13.0, h_p=7.5, Ca=1.4, zeta=0.04, n_columns=4)  # direct
```

In this example the corners disagree on column overhang. Use the direct period of
22.426 s. The interpolated value is 0.98 % higher.

A clamped coordinate, a change of flag across contributing corners or a missing
requested value sets `trusted` to false. Check `outside_grid`, `flag_boundary` and
`nan_outputs` before using a result. A trusted lookup gives no bound on interpolation error.

The comparison uses 300 random points per hull table (seed 241). Error percentiles use
linear interpolation between order statistics. The `Tc_s` sample includes only finite pairs,
245 of 300 for 4 columns, 247 for 6 and 245 for 8.

| Output | Median relative error | 90th percentile | Largest |
|---|---|---|---|
| `Tn_s` | 0.37-0.39 % | 0.91-0.95 % | 1.6 % |
| `Tc_s` | 0.28-0.29 % | 0.76-0.86 % | 4.5 % |
| `rao_res_m_m` via `rao_res_log10` | 6.1-7.1 % | 22-23 % | 38 % to 7.8 times |
| `rao_T20_m_m` | 3.6-5.9 % | 134-145 % | 31 to 138 times |

Use the 6-axis tables for `T_n` and `T_c`. Their RAO columns are review values: between nodes the
RAO passes through cancellation dips and the resonance peak, which a 6-axis grid of 47,250 cells
cannot follow. For the RAO of one hull use `rao_curve` (or call `heave_cell` directly):

| `rao_curve`, 1,000 random points | Median | 90th percentile | Largest |
|---|---|---|---|
| relative error | 0.019 % | 0.16 % | 22 times |
| absolute error | 5.3e-5 m/m | 3.8e-4 m/m | 0.022 m/m |

The largest relative error occurs at 8.779 s and damping ratio 0.01255. The 8.5 and
9.0 s nodes have similar values, so the refinement misses the dip between them.
The largest absolute error occurs near resonance at 24.948 s and damping ratio
0.00538. In the 1,000 samples (seed 242), 36 relative errors exceed 1 %.
The summary records measured run times for this build.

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
(4 to 8 columns, every axis end and middle), run through `mcp-server/local.js` at the recorded service
commit `c6f946f`, and one live call on H1 at zeta 0.05 with its full 5-30 s RAO table. The local
and live answers for H1 agree exactly. Each call passes the total `added_mass_t`. The tool shares
it by plan area, giving each identical pontoon half. The largest 4-column hull at zeta 0.5 needs 102,287 kN s/m.
The recorded comparison uses zeta 0.2 to stay below 100,000 kN s/m.

* Waterplane area, added mass, `T_n`, `T_c` and the RAO at 8, 12, 16, 20 and 25 s: largest relative
  difference 7.2e-15.
* Live call, all 26 RAO values against `rao_curve` at zeta 0.05: 9.1e-15.
* At 100 m water depth (H1) the tool gives the same `T_n` but a different RAO: 0.448 against
  the module's 0.343 at 20 s, and `T_c` 23.06 s against 22.31 s. The recorded response
  follows the pressure factor
  (`cosh`) in the added-mass term. The solver uses the vertical acceleration factor
  (`sinh`) from the depth derivative of pressure (#5498). See aceengineer-website #514.

## Unusual inputs

The cell functions, grid and lookup require positive finite numeric coordinates.
They reject text, booleans (including NumPy wrappers), complex and masked inputs.
NumPy integer and floating-point scalars are supported. Fixed hull inputs must agree
with the table. A cell with a zero or non-finite response cannot supply a finite logarithm.

The solver now rejects boolean inputs (#6436) and overlapping members (#6438).
A 200 m by 200 m plate with NumPy int16 dimensions has area 40,000 m2 (#6437).
The solver allows zero heading and treats zero damping as undamped. The tables
require positive damping to evaluate resonance.

## Sources and limits

* The solver cites Faltinsen, *Sea Loads on Ships and Offshore Structures* (1990),
  chapters 3 and 4. The precise attribution is **not established** without the book.
  Capytaine 2.3 gives independent published implementations of
  [heave stiffness](https://github.com/capytaine/capytaine/blob/v2.3/capytaine/bodies/bodies.py#L456-L498),
  [wave pressure and Froude-Krylov integration](https://github.com/capytaine/capytaine/blob/v2.3/capytaine/bem/airy_waves.py#L31-L91)
  and [the response equation](https://github.com/capytaine/capytaine/blob/v2.3/capytaine/post_pro/impedance.py#L44-L52).
  Setting the undamped dynamic stiffness to zero gives `T_n`.
  Matching the coefficient of velocity to the
  [second-order denominator](https://github.com/python-control/python-control/blob/0.10.2/control/lti.py#L708-L709)
  gives `B = 2 zeta sqrt(C (M + A))`.
* The [SciPy 1.15.2 CODATA data](https://github.com/scipy/scipy/blob/v1.15.2/scipy/constants/_codata.py#L1949)
  give g = 9.80665 m/s2. The original CGPM declaration was not checked directly.
* Seawater density is assumed to be 1.025 t/m3. At salinity 35 and atmospheric pressure,
  [EOS-80](https://github.com/pyoceans/python-seawater/blob/main/seawater/eos80.py#L432-L444)
  gives 1025.97 kg/m3 at 15 deg C and 1024.76 kg/m3 at 20 deg C.
* The pontoon coefficient range 0.5 to 2.5 is a sensitivity assumption. The reference
  volume per pontoon is `(pi / 4) b_p^2 L_p`. The reported rectangle coefficients
  1.14 to 2.23 and density references in DNV-RP-C205 (October 2010), Tables D-1
  and F-1, are **not established** here because the edition was unavailable.
  The strip approximation and the swept coefficients require project-specific verification.
