# Propagating buckle and buckle arrestor need as a lookup table (pilot P14)

**Answer.** The table has 148,473 cells. Two invariants break, and both break only below D/t 15,
outside the range that DNV states for its propagation formula. Each has its own issue:

* **DNV propagation below collapse: 15,795 cells, all at D/t 6.48 or below (#6356).**
  p_pr = 35 f_y alpha_fab (t/D)^2.5 is evaluated for any D/t above 2. Below D/t 6.82 it exceeds
  the collapse pressure p_c of the same pipe. DNV gives the formula for 15 < D/t2 < 45 and states
  p_c > p_init > p_pr.
* **API propagation below API collapse: 9,477 cells, all at D/t 5.48 or below (#6357).**
  `api_propagating_buckle_pressure` (24 SMYS (t/D)^2.4) exceeds `api_collapse_pressure` below
  D/t 5.90 to 5.92.

Inside 15 < D/t < 45 (60,021 cells) no invariant breaks, and the largest p_pr/p_c is about
0.296. Every other invariant holds in every cell:

* a thicker wall never lowers the propagation pressure;
* deeper water never lowers the utilisation;
* the two DNV implementations with a fabrication input agree to 1e-12 relative,
  as does the third for seamless pipe;
* the arrestor flags match the arrestor depths.

There are six hand-checked cells (Table 4). All of them match the table to 10 significant figures
or better.

The Deckhand `propagating_buckle` tool ports the API RP 1111 functions, not the DNV ones. Over 37
cases, 218 of 219 compared values agree. All 183 numbers match exactly (largest relative
difference 0); 35 of the 36 arrestor verdicts match. The one mismatch is the verdict at exactly the
arrestor depth, 648.1102 m (ratio 1): the tool passes and the module fails (aceengineer-website
#515).

Screening result. Verify with a qualified engineer before use.

The modules now warn about extrapolation (#6435). A uniform flag only describes the
grid corners. Check `in_dnv_dt_range` and the two propagation-to-collapse ratios before
using any arrestor verdict. A ratio at or above 1 invalidates the pressure ordering.

## What this adds

* `src/digitalmodel/lookup/f101_propagation.py`: the cell, the grid, the invariants, the
  crossing search (`dt_below_crossing`) and the Deckhand comparison (`tool_check`). Each cell
  calls the repository code and repeats no formula. The sweep tool from #5801 (`sweep`, `lookup`,
  `spread`, `check`, `save`) is used unchanged. `lookup/__init__.py` is not edited, so import the
  submodule directly.
* `scripts/lookup/build_f101_propagation_table.py`: builds the table and writes `summary.json`
  to this folder. The table goes to `reports/lookup/f101_propagation/`, which git ignores: CSV
  62 MB, Parquet 5.1 MB and the meta JSON, with the full violation list beside them.
* `docs/lookup/f101_propagation/deckhand_capture.json`: 37 `propagating_buckle` results. They
  were captured from `mcp-server/local.js` at website commit c6f946f, the commit the live service
  reported. Two of the cases were also called on the live service, with identical numbers.
* `tests/lookup/test_f101_propagation_lookup.py`: a small grid (under 1 s), the hand cells,
  unusual inputs, and checks that every break and every tool mismatch has its known cause.

## What each cell calls

| Implementation | Function | Fabrication factor | Water depth |
|---|---|---|---|
| DNV, `code_checks.dnv_os_f101` | `propagation_pressure`, `propagation_check` at gamma_SC 1.04, 1.14 and 1.26; `collapse_pressure` for p_c | input | via p_e |
| DNV, wall-thickness strategy | `DnvStF101Strategy._check_propagation_buckling` (its own copy of the formula, on t2) | material record with the axis value | via p_e |
| DNV, `subsea.pipeline.pipeline_pressure_dnv` | `dnv_propagating_buckle_check` | none: always 1.0 (seamless) | input |
| API RP 1111, `subsea.pipeline.pipeline_pressure` | `api_propagating_buckle_check`, `api_arrestor_limit`, `api_transition_water_depth`, `api_collapse_pressure` | none | input |

Table 1: Code under test. The Deckhand tool ports the last row.

## Grid and fixed inputs

| Item | Value |
|---|---|
| Axes, base | D/t 5, 6, 7, 8, 10, 12, 15, 20, 25, 30, 35, 40, 45, 50, 60, 80; SMYS 245, 360, 450, 555 MPa; alpha_fab 0.85, 0.93, 1.00; depth 0, 250, 500, 1,000, 1,500, 2,000, 3,000, 4,000 m (1,536 cells) |
| Axes, refined | 47 x 13 x 9 x 27 = 148,473 cells (2 passes; the 150,000-cell cap was reached) |
| Refined where | neighbouring p_pr/p_c or API p_p/p_c differ by more than 0.02, or a DNV or API arrestor flag flips. D/t midpoints are geometric. |
| Fixed | D 0.3239 m (results depend on D/t only); t1 = t2 = t (no fabrication tolerance or corrosion allowance); empty pipe, p_min = 0; seawater 1,025 kg/m3; g 9.81 m/s2; E 207 GPa; nu 0.3; f0 0.005 for p_c |
| DNV factors | f_y = 0.96 SMYS; gamma_m 1.15; gamma_SC (other limit states) 1.14 for the flags, with 1.04 and 1.26 as extra columns |
| API factor | arrestor limit 0.80 p_p |

Table 2: Sweep definition. The supported ranges were read from the modules and the Deckhand tool.
The modules accept any D/t above 2, so the grid starts below the DNV range at 5 and runs past it
to 80. The tool accepts depths from 0 to 4,000 m.

## Invariants, checked on every cell

| Invariant | Breaks |
|---|---|
| all 20 numeric outputs finite | 0 |
| DNV range flag true only inside 15 < D/t < 45 and false elsewhere | 0 |
| p_pr non-increasing in D/t (a thicker wall never lowers it), and non-decreasing in SMYS and alpha_fab, from each of the four implementations | 0 |
| utilisation non-decreasing in depth and D/t, and non-increasing in SMYS and alpha_fab, for six utilisation columns | 0 |
| **DNV propagation below collapse** (p_pr < p_c) | **15,795 cells, D/t 5 to 6.48** (#6356) |
| **API propagation below API collapse** (p_p < p_c) | **9,477 cells, D/t 5 to 5.48** (#6357) |
| p_pr and utilisation agree: code_checks and strategy (1e-12 relative) | 0 |
| p_pr, utilisation and arrestor flag agree: code_checks and `pipeline_pressure_dnv`, seamless cells | 0 |
| utilisation low <= medium <= high safety class | 0 |
| DNV flags depths above the limit, API flags depths at or above it (1e-9 relative rounding tolerance) | 0 |

Table 3 lists the 48 invariants and their violations. On the base grid the
counts are 192 and 96 cells, at D/t 5 and 6 and at D/t 5. The cells are in the git-ignored
`violations.json`, and their ranges are in `summary.json` under `regions`.

The D/t where propagation equals collapse comes from bisection (`summary.json`, `crossings`):

* DNV: 6.821 to 6.827, rising slightly with f_y alpha_fab.
* API: 5.903 at SMYS 245 MPa to 5.915 at 555 MPa. It does not depend on alpha_fab.

Both are well below 15, so the breaks are extrapolation of the formulas into thick walls. They are
not an error inside the stated range. The warnings added in #6435 leave the calculated values unchanged.

The DNV and API arrestor flags differ in 1,532 cells. Those cells lie near the two arrestor depths,
which are not equal. For seamless pipe (alpha_fab 1.00) the DNV depth is shallower than the API depth
for D/t 20 and above, and deeper for D/t 15 and below (Table 5). The fabrication factor lowers only
the DNV depth, so for fabricated pipe at D/t 15 and below the order can reverse: the DNV depth is
shallower in 35,802 of the 69,498 cells there, in every cell at alpha_fab 0.85 and 0.87 and in none
at 0.9825 or 1.00. For example, at D/t 15, SMYS 245 MPa and alpha_fab 0.85 the DNV depth is
716.6079958 x 0.85 = 609.116796 m and the API depth 703.809976 m, so at 625 m DNV calls for
arrestors and API does not. At D/t 20 and above the DNV depth is the shallower one in every cell.

## Hand checks

The method, written out without the repository code:

1. f_y = 0.96 SMYS.
2. p_pr = 35 f_y alpha_fab (D/t)^-2.5, and the DNV resistance is p_pr / (1.15 x 1.14).
3. p_e = 1,025 x 9.81 x h / 10^6 MPa. The DNV utilisation is p_e / resistance, and the arrestor
   depth is resistance x 10^6 / (1,025 x 9.81).
4. p_c is the root of (p - p_el)(p^2 - p_p^2) = p p_el p_p f0 D/t in (0, min(p_el, p_p)), with
   f0 = 0.005, p_el = 2E/(1 - nu^2) (D/t)^-3 and p_p = 2 f_y alpha_fab / (D/t). It was found by
   200 bisections.
5. API: p_p = 24 SMYS (D/t)^-2.4, utilisation = p_e / (0.80 p_p), and the arrestor depth is
   0.80 p_p x 10^6 / (1,025 x 9.81).

| D/t | SMYS | alpha_fab | depth (m) | p_pr | DNV util | DNV arrestor depth (m) | p_c | API p_p | API util | API arrestor depth (m) | arrestors (DNV / API) |
|---|---|---|---|---|---|---|---|---|---|---|---|
| 20 | 450 | 1.00 | 1,000 | 8.452337 | 1.559620 | 641.18 | 37.35989 | 8.146138 | 1.542947 | 648.11 | yes / yes |
| 30 | 360 | 0.93 | 150 | 2.282031 | 0.866493 | 173.11 | 13.97904 | 2.462764 | 0.765546 | 195.94 | no / no |
| 45 | 555 | 0.85 | 500 | 1.166863 | 5.648663 | 88.52 | 4.714176 | 1.434809 | 4.380046 | 114.15 | yes / yes |
| 15 | 245 | 1.00 | 2,000 | 9.446637 | 2.790926 | 716.61 | 29.88539 | 8.846232 | 2.841676 | 703.81 | yes / yes |
| 12 | 450 | 0.85 | 4,000 | 25.76426 | 2.046623 | 1,954.44 | 58.88078 | 27.75804 | 1.811232 | 2,208.44 | yes / yes |
| 6 | 450 | 1.00 | 0 | **171.4643** | 0 | 13,007.03 | **141.7028** | 146.5078 | 0 | 11,656.22 | no / no |

Table 4: Hand calculation, pressures in MPa. The table gives the same values to 10 significant
figures or better (the test uses 2e-9 relative). The last row is a break: at D/t 6, p_pr is above
p_c. The API values in that row are still in order (146.5078 < 149.6210).

## Deckhand MCP tool

The `propagating_buckle` tool (website commit c6f946f) ports `api_propagating_buckle_pressure`,
`api_transition_water_depth`, `api_arrestor_limit` and `api_water_pressure`. The capture covers 37
cases:

* 30 base-grid nodes: 10 D/t values from 5 to 80, each at three SMYS and depth pairs;
* 5 off-node points;
* 1 case without a depth;
* 1 case at exactly the arrestor depth.

`tool_check` compares six fields with direct cells: p_p, arrestor depth, transition depth, p_e, the
arrestor ratio and the arrestor flag. The 36 cases with a depth give 5 x 36 = 180 numbers and 36
flags; the case without a depth gives 3 numbers (no p_e or ratio). Of the 219 values, 218 agree:
all 183 numbers, with a largest relative difference of 0, and 35 of the 36 flags. A missing field,
an error result, a non-numeric or non-finite value on either side, and a missing or non-boolean
flag where a depth is given each count as a mismatch. The one mismatch is the flag at a ratio of
exactly 1 (case at 648.1102352968627 m): the capture and the live tool return
`depth_exceeds_arrestor_limit: false`, while `api_propagating_buckle_check` returns
`arrestors_required: True` (aceengineer-website #515). The tool gives no warning at D/t 5 or 6,
where its p_p is above API collapse at D/t 5 (#6357).

The tool has no fabrication factor and no DNV option. The DNV columns of the table therefore have
no Deckhand counterpart.

## How to read the table

The table is a grid of direct calls, so any node can be reproduced with one call.

* `lookup(table, point)` interpolates between the nodes.
* `spread(table, point, column)` gives the range over the neighbouring cells.
* `lookup` lists `outside_grid` when the point is outside the swept range, and `flag_boundary`
  when the corners of the cell disagree on a flag: whether arrestors are needed (DNV, API or
  `pipeline_pressure_dnv`) or whether D/t is inside the DNV range. In either case, make a direct
  call. Flags are never averaged; where uniform over the cell they are in `LookupResult.flags`.

```python
from digitalmodel.lookup.table import lookup, read_csv, spread
from digitalmodel.lookup import f101_propagation as fp

table = fp.build_table()     # 148,473 cells
point = {"D_t": 27.0, "smys_mpa": 450.0, "alpha_fab": 1.0, "depth_m": 700.0}
lookup(table, point, ["util", "dnv_arrestor_depth_m"]).values
# {'util': 2.314, 'dnv_arrestor_depth_m': 303.4}; flags uniform: arrestors needed
spread(table, point, "util", hold=("smys_mpa", "alpha_fab"))
# min 1.362 at D/t 25, 500 m; max 3.356 at D/t 28.66, 875 m
fp.cell(**point)             # direct call: util 2.312, arrestor depth 302.8 m
```

For X65 seamless at D/t 27 in 700 m of water, the DNV utilisation is 2.31. Arrestors are needed
in water deeper than about 303 m. One grid step either side in D/t and depth moves the utilisation between 1.36
and 3.36. At 300 m the same pipe is within 1 % of the limit: `lookup` returns 0.992 and lists the DNV, API
and `pipeline_pressure_dnv` arrestor flags under `flag_boundary`, so make the direct call there.

Columns:

* inputs: `D_t`, `smys_mpa`, `alpha_fab`, `depth_m`;
* code_checks (DNV): `p_pr_mpa`, `p_pr_design_mpa`, `util`, `util_low`, `util_high`,
  `dnv_arrestor_depth_m`, `p_c_mpa`, `ppr_over_pc` and the flag `in_dnv_dt_range`;
* strategy: `p_pr_st_mpa`, `util_st`;
* `pipeline_pressure_dnv`: `p_pr_sub_mpa`, `util_sub` and the flag `sub_arrestors_required`
  (seamless for every alpha_fab);
* API RP 1111: `api_p_p_mpa`, `api_util`, `api_arrestor_depth_m`, `api_transition_depth_m`,
  `api_p_c_mpa`, `api_pp_over_pc`;
* other: `t_m`, `p_e_mpa`, and the flags `dnv_arrestor_needed` and `api_arrestor_needed`.

Refinement uses the two arrestor flags `dnv_arrestor_needed` and `api_arrestor_needed` (`FLAGS`).
`sub_arrestors_required` and `in_dnv_dt_range` (`LOOKUP_FLAGS`) are registered as flags after the
sweep, so they mark boundaries for `lookup` without changing the grid. A custom axis spanning
both DNV limits needs at least one node strictly between 15 and 45. Otherwise both endpoints
could report an out-of-range flag for a point inside the interval.

| D/t | DNV 245 | API 245 | DNV 360 | API 360 | DNV 450 | API 450 | DNV 555 | API 555 |
|---|---|---|---|---|---|---|---|---|
| 10 | 1,974.7 | 1,862.4 | 2,901.7 | 2,736.6 | 3,627.1 | 3,420.7 | 4,473.4 | 4,218.9 |
| 15 | 716.6 | 703.8 | 1,053.0 | 1,034.2 | 1,316.2 | 1,292.7 | 1,623.3 | 1,594.3 |
| 20 | 349.1 | 352.9 | 512.9 | 518.5 | 641.2 | 648.1 | 790.8 | 799.3 |
| 25 | 199.8 | 206.5 | 293.6 | 303.5 | 367.0 | 379.4 | 452.7 | 467.9 |
| 30 | 126.7 | 133.3 | 186.1 | 195.9 | 232.7 | 244.9 | 287.0 | 302.1 |
| 35 | 86.2 | 92.1 | 126.6 | 135.3 | 158.3 | 169.2 | 195.2 | 208.7 |
| 40 | 61.7 | 66.9 | 90.7 | 98.2 | 113.3 | 122.8 | 139.8 | 151.4 |
| 45 | 46.0 | 50.4 | 67.5 | 74.0 | 84.4 | 92.6 | 104.1 | 114.2 |

Table 5: Water depth (m) from which buckle arrestors are needed, for an empty seamless pipe, by
SMYS (MPa). DNV uses medium safety class. API uses 0.80 p_p. The full slice from D/t 5 to 80 is in
`summary.json`.

Interpolation is accurate enough for screening. At 2,000 random points against direct calls:

* p_pr: 0.26 % median error and 2.3 % worst;
* DNV utilisation: 0.21 % median and 1.2 % worst.

The recorded build took 38 s for the refined sweep. A lookup took 122 µs and a direct call
231 µs on that run. Timings depend on hardware and warning handling.

## Sources

The confirmation entries below record the original source review. The independent calculation
reproduced the [published collapse case](../f101_collapse/README.md) at D/t 20 and the
[propagation formulas and factors](../../domains/pipeline/code-spread.md). Independent
confirmation against the cited editions is **not established** because the official DNV PDFs
and the API edition text were unavailable for this review.

| Value | Source | Status |
|---|---|---|
| p_pr = 35 f_y alpha_fab (t2/D)^2.5 | DNV-OS-F101 Oct 2010, Aug 2012 and Oct 2013 (Sec. 5 D500; Eq. 5.16 in 2013), official PDFs on rules.dnv.com | confirmed in three editions |
| 15 < D/t2 < 45 | DNV-OS-F101 Oct 2013 beside Eq. 5.16; the Oct 2010 and Aug 2012 scope tables (Sec. 1) | confirmed |
| p_e - p_min <= p_pr / (gamma_m gamma_SC), with buckle arrestors where it is exceeded | DNV-OS-F101 Oct 2010, Oct 2013 (Eq. 5.15) | confirmed |
| p_c > p_init > p_pr | DNV-OS-F101 2005 Sec. 5 D510, Oct 2010 and Oct 2013 D500 guidance notes | confirmed |
| gamma_m 1.15; gamma_SC other 1.04 / 1.14 / 1.26; alpha_U 0.96; alpha_fab 1.00 / 0.93 / 0.85 | DNV-OS-F101 Aug 2012 and Oct 2013, Tables 5-2 to 5-5 | confirmed |
| DNV collapse cubic | DNV-OS-F101 Oct 2013 Sec. 5 D401 as cited in `dnv_os_f101` | clause not established |
| API collapse pressure | API RP 1111 4th edition Eq. 10 as cited in `api_collapse_pressure` | **assumed** |
| API p_p = 24 SMYS (t/D)^2.4 and the 0.80 arrestor factor | API RP 1111 (2009) Sec. 4.3.2.3.2 Eq. 18 as cited in `pipeline_pressure` | **assumed** |
| seawater 1,025 kg/m3, g 9.81 m/s2, E 207 GPa, nu 0.3 | inputs of the modules, not code values | — |

Table 6: Sources. Values only. No licensed text is reproduced. DNV-ST-F101 (2017, 2021) is not
public and was not checked.

## Limits

* One wall basis: t1 = t2 = t. If wall bases differ, use the applicable wall for each
  calculation. A single D/t2 cannot also represent a different collapse or nominal wall.
* Empty pipe (p_min = 0) and no temperature de-rating of f_y.
* `pipeline_pressure_dnv.dnv_propagating_buckle_check` has no fabrication-factor input and always
  uses 1.0, as its docstring says. For a UOE pipe (0.85) its p_pr is 1/0.85 = 1.18 times the
  code_checks value, and its utilisation 0.85 times. This is documented behaviour, so no issue
  was opened.
* Direct calls require finite real numbers, D/t above 2, positive SMYS, a fabrication factor
  above 0 and at most 1, and non-negative depth. Zero depth gives zero utilisation.
  The cell and custom axes reject booleans and numeric strings. NumPy integers are supported.

## Reproduce

```text
python scripts/lookup/build_f101_propagation_table.py
python -m pytest tests/lookup/test_f101_propagation_lookup.py
```
