# Galvanic anode design (DNV-RP-B401) lookup tables

**Answer.** 297,600 cells in three tables (stand-off, flush-mounted, bracelet
anode). Every cell was checked against 57 invariants (16,428,000 comparisons)
and none was broken, so no issue was opened. Six hand calculations and 12
outputs of the Deckhand tool `cathodic_protection_anode_design` agree with the
table, except one tool count that is one anode too many at a whole-number
ratio (see "Other checks").

| Table | Anode (fixed) | Cells | Area x life x depth x temperature nodes | Breaks |
|---|---|---:|---|---:|
| `stand_off` | 200 kg, L 2.0 m, r 0.10759 m (cylinder of the net mass), u 0.90 | 99,968 | 22 x 71 x 8 x 8 | 0 |
| `flush_mount` | 25 kg, L 1.0 m, width 0.2 m, thickness 0.05 m, u 0.85 | 98,368 | 29 x 53 x 8 x 8 | 0 |
| `bracelet` | 45 kg, L 0.5 m, outer r 0.20 m, inner r 0.17 m, u 0.80 | 99,264 | 33 x 47 x 8 x 8 | 0 |

Run `python scripts/lookup/build_b401_table.py` to rebuild the tables.
`summary.json` records the results and build times.

## What each cell is

`digitalmodel.lookup.b401.b401_cell(area_m2, design_life_years, depth_m,
temperature_c, anode=...)` calls the module and re-implements nothing:

1. climate from the surface water temperature and the depth band
   (`b401_tables.climate_from_temperature`, `b401_tables.depth_band`);
2. bare-steel initial, mean and final design current densities
   (`b401_tables.design_current_density`, Tables 10-1 and 10-2);
3. for each coating column (bare, paint categories I, II, III and IV) the
   breakdown factors `f_ci = a`, `f_cm = a + b t/2`, `f_cf = a + b t`, each
   capped at 1 (`coating.coating_breakdown_factors`, Table 10-4; category IV
   from `b401_tables.coating_breakdown_constants`, because `CoatingCategory`
   has no member for it);
4. `anode_sizing.design_cp_system`: demand `I = A i f` for each phase, net mass
   `M = I_cm t 8760 / (u epsilon)`, the counts by mass, by initial current
   (fresh anode) and by final current (anode consumed to its utilisation
   factor), and the governing count `N = max(N_mass, N_initial, N_final)`.
   The utilisation factor comes from Table 10-8 for the anode shape.

Fixed: seawater resistivity 0.30 ohm m, Al-Zn-In anode in seawater at ambient
temperature (2,000 Ah/kg, 0.25 V), alloy density 2,750 kg/m3. Bare steel and
categories I to III use the 2010 edition. Category IV uses **assumed** 2021
breakdown constants.

## Axes

| Axis | Range | Base nodes | Notes |
|---|---|---|---|
| `area_m2` | 10 to 100,000 | 5, one per decade | log midpoints when refined |
| `design_life_years` | 1 to 100 | 13, plus probes | probes at each life where a category's `f_cf` or `f_cm` reaches 1 (9, 18, 36, 38, 63.3, 76, 81.7 years) and one part in 1e9 below each |
| `depth_m` | 0 to 1,000 | 8 | the band edges 30, 100 and 300 m and 5e-7 m past each |
| `temperature_c` | -2 to 30 | 8 | the climate edges 7, 12 and 20 °C and 1e-8 °C to the other side of each |

Depth and temperature act only through their bands, so between two probes the
outputs do not change. Refinement inserts midpoints where a breakdown cap or
the governing case flips between neighbours. It stopped at the 100,000-cell cap
of each table after three passes: the anode counts are integers, so at small
areas the governing case flips back and forth and never settles.

## Invariants (57 per table)

Per cell, for every coating column:

- no NaN or infinite mass, count, mean or final demand;
- `f_ci <= f_cm <= f_cf <= 1`;
- final current demand at least the mean, `I_cf >= I_cm` (every cell of Tables
  10-1 and 10-2 has `i_cf > i_cm`, and `f_cf >= f_cm`);
- the count meets every case, `N >= max(1, N_mass, N_initial, N_final)`, and its
  installed mass covers the requirement;
- the mass equals Eq. 2 recomputed from the unrounded demand (within the
  module's rounding to 3 decimals).

Across the coating columns of a cell: more coating breakdown never needs less,
that is bare >= I >= II >= III >= IV for `f_cm`, `f_cf`, mass, count, initial
count and final count.

Along the axes, for mass and count of every column: non-decreasing in area and
in design life, and non-increasing in temperature (every density column of
Tables 10-1 and 10-2 falls or holds from Arctic to Tropical). Depth has no
declared direction: the tables are not monotone in depth.

## Other checks

- **Editions.** Every base cell (8,640 per table) was rerun under the 2005,
  2017 and 2021 editions: bare and categories I to III give the same demands,
  masses and counts as 2010 (77,760 reruns, no difference).
- **Deckhand.** `tests/lookup/data/b401_deckhand_cells.json` holds 12 calls of
  the tool (7 stand-off, 5 flush-mounted; all five coating columns), each given
  the cell's densities, breakdown factors and utilisation. Governing cases,
  demands, resistances and 47 of the 48 counts equal the table; the masses
  differ by at most 0.003 kg because the tool rounds to 2 decimals and the
  module to 3. The one count that differs is the tool's, and it is one too
  many: flush-mounted, category III, (10,000 m2, 30 years, 100 m, 20 °C) has
  `I_ci = 10000 x 0.14 x 0.02 = 28 A` at `I_a = 0.25 / 0.25 = 1 A`, so 28
  anodes; the tool reports 29 initial (the governing count, 606 by mass, is
  unchanged). The tool has no bracelet option, so the bracelet table was not
  compared.
- **Whole-number counts.** The counts use `_kernels._ceil_count`: a ratio
  within 1e-12 relative of a whole number is that number. `math.ceil` gave 512
  for `102,200 kg / 200 kg = 511`, because binary arithmetic gives
  511.00000000000006. A ratio more than 1e-12 above still rounds up.
- **Inputs.** The cell, grid and lookup require finite real numbers. Area,
  life and resistivity are positive and depth is nonnegative. Boolean and
  text inputs raise `ValueError`. NumPy numeric scalars are supported.
  A missing coordinate or an unknown output raises `KeyError`.

## Hand checks

Common values: 8,760 h/yr, epsilon 2,000 Ah/kg, driving voltage 0.25 V,
rho 0.30 ohm m, alloy 2,750 kg/m3.

Stand-off anode: `r = sqrt(200 / (pi x 2.0 x 2750)) = 0.107587 m`; L = 2.0 m >=
4r, so the long formula `R = rho / (2 pi L) (ln(4L/r) - 1) = 0.0238732 x
(4.308899 - 1) = 0.078994 ohm`, `I_a = 0.25 / 0.078994 = 3.16479 A`. Depleted:
remaining volume `200 x 0.10 / 2750 = 0.0072727 m3`, length `0.9 x 2.0 = 1.8 m`,
`r_f = sqrt(0.0072727 / (pi x 1.8)) = 0.035862 m`, `R_f = 0.0265258 x
(ln(7.2/0.035862) - 1) = 0.114118 ohm`, `I_af = 2.19071 A`.

**H1** stand-off, bare, 1,000 m2, 25 years, 100 m (">30-100"), 7 °C
(temperate): densities 0.17 / 0.08 / 0.11 A/m2, f = 1.
`I_cm = 1000 x 0.08 = 80 A`; `M = 80 x 25 x 8760 / (2000 x 0.90) = 9,733.333 kg`;
`N_mass = ceil(48.67) = 49`; `N_initial = ceil(170 / 3.16479) = ceil(53.72) = 54`;
`N_final = ceil(110 / 2.19071) = ceil(50.21) = 51`. **N = 54, initial governs.**

**H2** the same cell, category I (a = 0.10, b = 0.05 below 30 m):
`f_cm = 0.10 + 0.05 x 12.5 = 0.725`, `f_cf = min(1.35, 1) = 1`.
`I_cm = 58 A`, `M = 58 x 25 x 8760 / 1800 = 7,056.667 kg`, `N_mass = ceil(35.28) = 36`;
`I_ci = 1000 x 0.17 x 0.10 = 17 A`, `N_initial = ceil(5.37) = 6`; `I_cf = 110 A`,
`N_final = 51`. **N = 51, final governs.**

**H3** stand-off, category III, 10,000 m2, 20 years, 0 m ("0-30"), 30 °C
(tropical): densities 0.15 / 0.07 / 0.10, a = 0.02, b = 0.012.
`f_cm = 0.02 + 0.012 x 10 = 0.14`, `f_cf = 0.26`. `I_cm = 10000 x 0.07 x 0.14 = 98 A`,
`M = 98 x 20 x 8760 / 1800 = 9,538.667 kg`, `N_mass = ceil(47.69) = 48`;
`I_ci = 30 A`, `N_initial = ceil(9.48) = 10`; `I_cf = 260 A`,
`N_final = ceil(118.68) = 119`. **N = 119, final governs.**

**H4** flush-mounted, category II, 100 m2, 40 years, 1,000 m (">300"), -2 °C
(arctic): densities 0.22 / 0.11 / 0.17, a = 0.05, b = 0.015.
`f_cm = 0.05 + 0.015 x 20 = 0.35`, `f_cf = 0.65`. L = 1.0 >= 4 x 0.2 and 4 x 0.05,
so long flush, u = 0.85. `I_cm = 3.85 A`, `M = 3.85 x 40 x 8760 / (2000 x 0.85) =
793.553 kg`, `N_mass = ceil(31.74) = 32`. Fresh `R = rho / (L + w) = 0.3 / 1.2 =
0.25 ohm`, `I_a = 1.0 A`; `I_ci = 1.1 A`, `N_initial = 2`. Depleted semi-cylinder:
`V = 25 x 0.15 / 2750 = 0.00136364 m3`, `r_f = sqrt(2V / (pi x 0.9)) = 0.0310576 m`,
width `0.0621152 m`, `R_f = 0.3 / (0.9 + 0.0621152) = 0.311813 ohm`,
`I_af = 0.801763 A`; `I_cf = 11.05 A`, `N_final = ceil(13.78) = 14`.
**N = 32, mass governs.**

**H5** bracelet, bare, 1,000 m2, 10 years, 30 m ("0-30"), 12 °C (sub-tropical):
densities 0.17 / 0.08 / 0.11, u = 0.80. `M = 80 x 10 x 8760 / 1600 = 4,380 kg`,
`N_mass = ceil(97.33) = 98`. Fresh area `2 pi x 0.20 x 0.5 = 0.628319 m2`,
`R = 0.315 x 0.3 / sqrt(0.628319) = 0.119218 ohm`, `I_a = 2.09700 A`,
`N_initial = ceil(81.07) = 82`. Final area (inner face) `2 pi x 0.17 x 0.5 =
0.534071 m2`, `R_f = 0.129310 ohm`, `I_af = 1.93334 A`, `N_final = ceil(56.90) = 57`.
**N = 98, mass governs.**

**H6** stand-off, category IV (2021), 100,000 m2, 50 years, 300 m
(">100-300"), 20 °C (sub-tropical): densities 0.16 / 0.08 / 0.11,
**assumed** a = 0.02 and b = 0.005 per year. `f_cm = 0.02 + 0.005 x 25 = 0.145`, `f_cf = 0.27`. `I_cm = 1,160 A`,
`M = 1160 x 50 x 8760 / 1800 = 282,266.667 kg`, `N_mass = ceil(1411.33) = 1412`;
`I_ci = 320 A`, `N_initial = ceil(101.11) = 102`; `I_cf = 2,970 A`,
`N_final = ceil(1355.72) = 1356`. **N = 1412, mass governs.**

The module gives every value above (`test_hand_calculations`).

## How to read the table

Run the build script; it writes `reports/lookup/b401/<anode>.csv`, `.parquet`
and `.meta.json` (71 to 73 MB of CSV per table, so they are not committed).

```python
from digitalmodel.lookup import b401, read_csv

t = read_csv("reports/lookup/b401/stand_off.csv")     # or b401.build_table("stand_off")
r = b401.lookup_anodes(t, ["mass_III", "n_III", "governing_III"], area_m2=2500,
                       design_life_years=27, depth_m=80, temperature_c=9)
r.values, r.trusted, r.flag_boundary
b401.b401_cell(2500, 27, 80, 9)["n_III"]                # the count: call the cell
```

The bare column's governing case changes over this cell, so the refined
stand-off table returns `trusted=False` and
`flag_boundary = ["gov_initial_bare", "governing_bare"]`. The interpolated `mass_III`
is 3,365.300 kg against 3,363.840 kg direct, and the interpolated `n_III` is
30.2565 against a direct count of 30: rounding it up would give 31.

Columns per coating `c` in bare, I, II, III, IV: `f_ci_c`, `f_cm_c`, `f_cf_c`,
`I_ci_c`, `I_cm_c`, `I_cf_c` (A), `mass_c` (kg), `u_c`, `n_c`, `n_mass_c`,
`n_initial_c`, `n_final_c`, `governing_c`; per cell `climate`, `depth_band`,
`i_ci_A_m2`, `i_cm_A_m2`, `i_cf_A_m2` and the one-anode `R_initial_ohm`,
`R_final_ohm`, `I_anode_initial_A`, `I_anode_final_A`.

- **Mass** interpolates closely: in a sample of 1,000 random points per table
  (seed 401), 811, 933 and 953 were trusted (stand-off, flush-mounted,
  bracelet); the largest relative error of a trusted lookup in this sample was
  about 1.12 % (median 0.07 to 0.43 %), because the mass is quadratic in life
  through `f_cm`. This is a sample statistic, not a bound.
- **Counts** are integers. An interpolated count is not a design count, even
  when trusted and rounded up; for the count call `b401_cell` at the point.
- **Bands.** Depth and temperature are stepwise, and a band edge changes the
  densities without changing any cap or governing flag. `lookup_anodes`
  therefore compares the `climate` and `depth_band` of every corner with a
  nonzero weight (and of the point itself); when they differ it adds
  `climate` or `depth_band` to `r.flag_boundary` and `trusted` is False. A point
  on a grid node takes only that node. `trusted` is also False outside the grid
  and where a cap or governing flag differs over the cell.
- **Labels and flags.** `climate`, `depth_band`, `governing_c` and requested
  boolean flags retain their shared value or return `None` where corners differ.
- **Flags** `cf_capped_c`, `cm_capped_c` (breakdown factor at 1),
  `gov_initial_c`, `gov_final_c` (which case governs) mark regime changes.

## Sources

The original calculation cites DNV-RP-B401 January 2005
(amended April 2008) and October 2010 (amended April 2011), Tables 10-1, 10-2,
10-4, 10-6, 10-7 and 10-8 and Sec. 6.4, 7.7 to 7.9. It also cites
DNV-RP-F103 October 2010 for mean breakdown and the mass equation.
The independent check used the edition datasets in
`tests/fixtures/test_vectors/cathodic_protection/datasets/dnv-rp-b401/`.
The 2005, 2017 and 2021 datasets agree on the densities and category I to III
coefficients. [DNV identifies the May 2021 edition](https://www.dnv.com/energy/standards-guidelines/dnv-rp-b401-cathodic-protection-design/)
but its public page does not show the coating table. The repository dataset
labels it Table 8-4. That attribution and the category IV values are **assumed**.

For category IV, the lookup assumes `a = 0.02` and annual `b = 0.008` through
30 m and `0.005` deeper. At one year, `(a, a + b/2, a + b)` gives
`(0.02, 0.024, 0.028)` at 30 m and `(0.02, 0.0225, 0.025)` immediately
below that depth. `test_assumed_category_iv_breakdown_at_30_m` checks both.

Assumed (not confirmed from two public sources):

- other 2021 values,
- the alloy density 2,750 kg/m3, which B401 does not tabulate.

The 2010 Sec. 6.4.5 allows a lower `f_cm` when the design life exceeds the
coating life. The module does not offer it; its `min(a + b t/2, 1)` is never
lower than that average, so its masses are never below the Sec. 6.4.5 masses. This is not an
invariant break.
