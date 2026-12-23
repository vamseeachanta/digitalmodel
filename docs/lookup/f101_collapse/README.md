# DNV-ST-F101 external pressure as lookup tables (pilot P14)

**Answer.** The two tables hold 25,410 cells. The collapse and propagation table has 19,635 cells
and the combined-loading table 5,775. Collapse and propagation break no invariant in any cell:

* collapse falls as D/t or ovality rises, and rises with SMYS and alpha_fab;
* propagation falls as D/t rises;
* propagation stays below collapse;
* collapse stays below both the elastic and the plastic limit;
* the two implementations in the repository agree to within 2e-6 MPa in every cell (largest
  difference 4.93e-7 MPa), and no collapse decision changes between them.

The combined-loading check of the wall-thickness strategy breaks two invariants. They come from
two differences against the repository comparator `code_checks.dnv_os_f101.local_buckling_lcc`:

* **Pressure term, #5984.** The strategy's external-pressure term carries no gamma_m gamma_SC.
  With no moment, its utilisation is 0.7628 (= 1/(1.15 x 1.14)) of the system collapse check, in
  all 19,635 cells of the first table and all 500 zero-moment cells with a non-zero pressure in the
  second.
* **Moment term.** The strategy multiplies the moment by gamma_m `DesignFactors.gamma_sc` =
  1.15 x 1.138 = 1.3087. `DesignFactors.gamma_sc` documents 1.138 as the pressure-containment
  factor; the other-limit-states factor, `gamma_sc_other`, is 1.14. The comparator, as called
  here, uses 1.15 x 1.14 = 1.311, so it is 1.0018 times stricter on the moment.

In 348 cells of the second table the strategy passes where `local_buckling_lcc` fails, by up to
1.31 times; the worst of those cells has a comparator utilisation of 1.308. Giving the strategy's
pressure term the factor 1.311 clears 345 of them. The other 3 remain because the moment
multipliers differ too (Table 3a).

Five cells were checked by hand, plus one combined cell (Table 4). The two solvers have different
precision:

* `code_checks` (smallest root of the cubic) matches 80 bisections to 1.9e-15 relative or better;
* the strategy (bisection stopped at a 1 Pa bracket) is 2.90e-9 to 5.43e-8 relative from them on
  the five cells, and at most 4.93e-7 MPa (1.90e-7 relative) from `code_checks` over the 19,635
  cells. No collapse decision at 10 MPa changes.

The module code is unchanged. Ovality cannot be given to the strategy. That is already #4277
item 20, so this table passes it in a way described below.

## What this adds

* `src/digitalmodel/lookup/f101_collapse.py`: both tables, their cells and their invariants. Each
  cell calls the repository code and repeats no formula. The sweep tool from #5801 (`sweep`,
  `lookup`, `spread`, `check`, `save`) is used unchanged.
* `scripts/lookup/build_f101_collapse_table.py`: builds both tables and writes `summary.json` to
  this folder. The tables (CSV, Parquet when `pyarrow` imports, meta JSON) and the full violation
  lists go to `reports/lookup/f101_collapse/`, which git ignores. There is no chart: matplotlib
  was not available where the table was built.
* `tests/lookup/test_f101_collapse_lookup.py`: small grids (under 1 s), the hand-checked cells,
  and a check that only the two known combined-loading invariants break.

## The two implementations each cell calls

| | `code_checks.dnv_os_f101` | `wall_thickness_codes.dnv_st_f101.DnvStF101Strategy` |
|---|---|---|
| Collapse | `collapse_pressure`: cubic, smallest positive real root; ovality is an input, floored at 0.005 | `run_checks` collapse: the same cubic, solved by bisection in (0, min(p_el, p_p)) to 1 Pa; f0 fixed at 0.005 |
| Propagation | `propagation_pressure`: 35 f_y alpha_fab (t/D)^2.5 | `run_checks` propagation, on t2 |
| Design check | `local_buckling_lcc` (external overpressure; the module calls it the Eq. 5.28 form) | collapse p_e <= p_c / (gamma_m gamma_SC); combined loading |

Table 1: Code under test. The comparator module, `code_checks/dnv_os_f101.py`, labels
`local_buckling_lcc` as DNV-OS-F101 (October 2013) Sec. 5 D605, Eq. 5.28 (module docstring and
the comments above the function), and states there that its clause and equation numbers await
verification against the licensed 2013 text. The strategy records only the edition its factors were
checked against, October 2013 (#1588); it gives no clause or equation number for its combined check
and no such disclaimer. The label "Eq. 5.28 form" in the invariant key is this lookup's choice,
taken from the comparator's comment, and is kept so that the key matches the earlier reports and
`summary.json`. The number and full form of Eq. 5.28, the ovality floor, the factor tables and the
D/t limits are not established from the October 2013 text: that text was not available for this
work, so none of these was checked against it.

To put both on one grid, each cell does three things:

1. It gives the strategy a copy of its factor set with f0 = max(ovality, 0.005), the floor the
   other module applies. This stands in for the missing input of #4277 item 20.
2. It gives the strategy a material record whose `alpha_fab` is the axis value. Otherwise the
   factor comes only from the fabrication-type enum: 1.00, 0.93 or 0.85.
3. It sets no fabrication tolerance and no corrosion allowance, so t1 = t2 = t. Read D/t as D/t1
   for collapse and D/t2 for propagation.

The strategy's code is not changed.

## Grids and fixed inputs

| Item | Collapse and propagation | Combined loading |
|---|---|---|
| Axes, base | D/t 10, 12, 15, 18, 20, 25, 30, 35, 40, 45, 50, 60; f0 0, 0.0025, 0.005, 0.01, 0.015, 0.02, 0.03; SMYS 245, 360, 450, 555 MPa; alpha_fab 0.85, 0.93, 1.00 | D/t 15 to 45 in steps of 5; p_e 0 to 30 MPa in steps of 5; M/M_p 0 to 1 in steps of 0.2 |
| Base cells | 1,008 | 294 |
| Refined axes | 33 x 17 x 7 x 5 = 19,635 (2 passes, cap 20,000 reached) | 25 x 21 x 11 = 5,775 (2 passes, cap 6,000 reached) |
| Refined where | neighbouring p_c/p_p or p_pr/p_c differ by more than 0.02, or the collapse or propagation pass flag at p_e = 10 MPa flips; D/t midpoints geometric | neighbouring utilisation differs by more than 0.05, or the module or reference pass flag flips |
| Fixed | D 0.3239 m (results depend on D/t only), E 207 GPa, nu 0.3, f_y = 0.96 SMYS, gamma_m 1.15, gamma_SC 1.14 (medium, other limit states) | the same, with SMYS 450 MPa, alpha_fab 1.00, f0 0.005, no tension, no internal pressure |

Table 2: Sweep definition. The 10 MPa design pressure (about 1,000 m of sea water) sets only the
pass flags of the first table. The capacities in it do not depend on that pressure.

## Invariants, checked on every cell

| Invariant | Breaks |
|---|---|
| no NaN in p_c and p_pr, from both modules | 0 |
| p_c non-increasing in D/t and in ovality; non-decreasing in SMYS and alpha_fab, from both modules | 0 |
| p_pr non-increasing in D/t; non-decreasing in SMYS and alpha_fab, from both modules | 0 |
| propagation below collapse, from both modules | 0 |
| p_c not above p_el and not above p_p | 0 |
| collapse and propagation agree between the modules (2e-6 MPa or 1e-6 relative) | 0 |
| **combined check with no moment not below collapse check** | **19,635 of 19,635** (#5984) |
| combined table: module and `local_buckling_lcc` utilisations non-decreasing in D/t, p_e and moment | 0 |
| **combined table: module passes only where the Eq. 5.28 form passes** (`local_buckling_lcc`) | **348 of 5,775** (345 #5984, 3 also the moment multiplier, Table 3a) |
| **combined table: combined with no moment not below collapse** | **500 of 5,775** (#5984) |

Table 3: Invariants and breaks on main (b19f094b, 23 Dec 2026). On the base grids the counts are
1,008 of 1,008, 14 of 294 and 42 of 294. The full lists of cells are in the git-ignored
`violations_*.json`, and the ranges are in `summary.json` under `regions`.

The 348 cells span M/M_p 0 to 0.7 and p_e 2.5 to 30 MPa across the whole D/t range. In
`local_buckling_lcc` at zero tension, sqrt(UF) = gamma sqrt(m^2 + (p_e/p_c)^2), with
gamma = 1.15 x 1.14 = 1.311. The strategy computes sqrt((gamma' m)^2 + (p_e/p_c)^2) instead, with
gamma' = 1.15 x 1.138 = 1.3087. The two therefore nearly agree at zero pressure (ratio
1.311/1.3087 = 1.0018), and they differ by the factor 1.311 at zero moment.

Recomputing each of the 348 cells as sqrt((gamma' m)^2 + (gamma p_e/p_c)^2), that is with the
pressure term fixed and the strategy's own moment multiplier kept, 345 fail and 3 still pass:

| D/t | p_e (MPa) | M/M_p | p_c (MPa) | strategy, pressure term fixed | `local_buckling_lcc` |
|---|---|---|---|---|---|
| 16.25 | 15.00 | 0.7 | 49.285881 | 0.999210 (pass) | 1.000686 (fail) |
| 17.5 | 13.75 | 0.7 | 44.989249 | 0.999882 (pass) | 1.001358 (fail) |
| 18.75 | 12.5 | 0.7 | 41.055834 | 0.999271 (pass) | 1.000747 (fail) |

Table 3a: The three disagreements that the pressure factor alone does not clear. All three are on
refined nodes; on the base grid all 14 disagreements are cleared by the pressure factor. The split
is `fc.split_disagreements(table)` and is in `summary.json` under `combined_disagreement_split`.
A row that lacks either pass flag, or carries one that is not a boolean, is not counted as a
disagreement; it is counted under `not_evaluated`. Both published grids have both flags on every
row (`not_evaluated` 0).

## Hand checks

Method, written out without the repository code:

1. f_y = 0.96 SMYS.
2. p_el = 2E/(1 - nu^2) / (D/t)^3.
3. p_p = 2 f_y alpha_fab / (D/t).
4. k = p_el p_p f0 D/t, with f0 not below 0.005.
5. p_c is the root of g(p) = (p - p_el)(p^2 - p_p^2) - k p in (0, min(p_el, p_p)). g(0) > 0
   and g(min) < 0; 80 bisections were used.
6. p_pr = 35 f_y alpha_fab (D/t)^-2.5.
7. The utilisations at p_e = 10 MPa are 10 x 1.311 / p.

| D/t | f0 (used) | SMYS | alpha_fab | f_y | p_el | p_p | k | p_c (g(p_c)) | p_pr | collapse util | propagation util | table p_c / p_pr |
|---|---|---|---|---|---|---|---|---|---|---|---|---|
| 20 | 0.005 | 450 | 1.00 | 432.0 | 56.8681 | 43.2000 | 245.670 | 37.3599 (-2e-12) | 8.4523 | 0.3509 | 1.5511 | 37.3599 / 8.4523 |
| 30 | 0.01 | 360 | 0.93 | 345.6 | 16.8498 | 21.4272 | 108.313 | 12.4301 (-2e-13) | 2.2820 | 1.0547 | 5.7449 | 12.4301 / 2.2820 |
| 45 | 0.02 | 450 | 0.85 | 432.0 | 4.9925 | 16.3200 | 73.330 | 3.8651 (6e-14) | 0.9461 | 3.3919 | 13.8568 | 3.8651 / 0.9461 |
| 12 | 0.03 | 555 | 1.00 | 532.8 | 263.2784 | 88.8000 | 8416.48 | 69.6844 (0) | 37.3834 | 0.1881 | 0.3507 | 69.6844 / 37.3834 |
| 60 | 0.0025 (0.005) | 245 | 0.93 | 235.2 | 2.1062 | 7.2912 | 4.607 | 1.9267 (5e-15) | 0.2745 | 6.8043 | 47.7521 | 1.9267 / 0.2745 |

Table 4: Hand calculation against the table, pressures in MPa. `code_checks` matches the 80
bisections to 1.9e-15 relative or better. The strategy stops its bisection at a 1 Pa bracket, so it
is 2.90e-9 to 5.43e-8 relative from them; in the fifth cell 80 bisections give 1.926719306314600 MPa
and the strategy 1.926719410952195 MPa. The fifth cell also shows the ovality floor: f0 = 0.0025
gives the same p_c as 0.005.

Combined cell: D/t 30, p_e 10 MPa, M = 0.4 M_p, X65, seamless.

* p_c = 15.0359 MPa (the same steps on t2).
* Module: sqrt((1.138 x 1.15 x 0.4)^2 + (10/15.0359)^2) = sqrt(0.27403 + 0.44233) = 0.8464,
  so it passes.
* `local_buckling_lcc`: sqrt((1.311 x 0.4)^2 + (1.311 x 10/15.0359)^2) = sqrt(0.27500 + 0.76024)
  = 1.0175, so it fails. Giving the strategy's pressure term 1.311 alone gives
  sqrt(0.27403 + 0.76024) = 1.0170, which also fails.

The table gives 0.8464 and 1.0175.

## How to read the table

The table is a grid of direct calls, so any node can be reproduced with one call. To read it:

* `lookup(table, point)` interpolates between the nodes.
* `spread(table, point, column)` gives the range over the neighbouring cells. That range is the
  amount a result moves for a one-step change in any input.
* `lookup` lists `outside_grid` when the point is outside the swept range, and `flag_boundary`
  when the corners of the cell disagree on pass or fail. In either case, make a direct call
  instead.

```python
from digitalmodel.lookup import lookup, read_csv, spread
from digitalmodel.lookup import f101_collapse as fc

table = fc.build_collapse_table()          # 19,635 cells, about 1.5 s; or read_csv(...) a saved one
point = {"D_t": 27.0, "ovality": 0.012, "smys_mpa": 450.0, "alpha_fab": 1.0}
lookup(table, point, ["p_c_mpa"]).values   # {'p_c_mpa': 17.39}
spread(table, point, "p_c_mpa", hold=("smys_mpa", "alpha_fab"))
# min 14.54 at D/t 28.66, f0 0.01375; max 21.63 at D/t 25, f0 0.01
fc.collapse_cell(**point)                  # the direct call, all columns
```

For X65 seamless at D/t 27 and f0 0.012, p_c is 17.4 MPa. One grid step either side in D/t and
ovality moves it between 14.5 and 21.6 MPa. That range is the variation to see before relying on a
single number.

Columns of the collapse table:

* inputs: `D_t`, `ovality`, `smys_mpa`, `alpha_fab`;
* code_checks values: `p_c_mpa`, `p_el_mpa`, `p_p_mpa`, `p_pr_mpa`, and the ratios `pc_over_pp`
  and `ppr_over_pc`;
* strategy values: `p_c_st_mpa`, `p_pr_st_mpa`, `p_c_design_mpa`, `p_pr_design_mpa`, and at
  10 MPa `collapse_util`, `propagation_util` and `combined_util_no_moment`;
* the flags `collapse_pass` and `propagation_pass`, and `f_0_used`.

Combined table: `module_util`, `reference_util` (sqrt of the `local_buckling_lcc` UF), `reference_uf`,
`p_c_mpa`, `pe_over_pc`, `collapse_util`, and the flags `module_pass` and `reference_pass`.

Base-grid slice of p_c (MPa), X65 seamless:

| D/t | f0 0 to 0.005 | 0.01 | 0.015 | 0.02 | 0.03 |
|---|---|---|---|---|---|
| 10 | 83.79 | 81.30 | 78.92 | 76.63 | 72.35 |
| 15 | 54.10 | 51.06 | 48.37 | 45.96 | 41.80 |
| 20 | 37.36 | 33.83 | 31.18 | 29.02 | 25.63 |
| 25 | 24.15 | 21.63 | 19.80 | 18.35 | 16.11 |
| 30 | 15.04 | 13.73 | 12.70 | 11.85 | 10.49 |
| 45 | 4.70 | 4.44 | 4.22 | 4.01 | 3.66 |
| 60 | 2.02 | 1.93 | 1.86 | 1.79 | 1.66 |

Table 5: The largest ovality knock-down is in the D/t 20 to 30 band, where the collapse mode
passes from plastic to elastic. At f0 0.03 it is 33 % for D/t 25, against 14 % at D/t 10 and 18 %
at D/t 60.

Interpolation is accurate enough for screening. At 2,000 random points against direct calls, the
error in p_c is 0.08 % median and 1.2 % worst, and in p_pr it is 0.23 % median and 0.9 % worst.
A lookup takes about 60 µs and a direct call about 43 µs, so the table is for showing spread and
running the invariant check, not for speed.

## Limits

* One wall basis. With the strategy's defaults (12.5 % fabrication tolerance), collapse is on
  t1 = 0.875 t and propagation on t2 = t. Convert D/t before reading the table.
* Only the medium safety class, and no temperature de-rating of f_y.
* The strategy applies no D/t range to the propagation formula, so neither does the table.
* Combined loading is tabulated without tension or internal pressure. The interaction form itself
  is still open (#4277 U4).

## Reproduce

```text
python scripts/lookup/build_f101_collapse_table.py      # about 2 s per table, then the timing run
python -m pytest tests/lookup/test_f101_collapse_lookup.py
```
