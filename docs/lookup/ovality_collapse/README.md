# Collapse of an out-of-round pipe as a lookup table (pilot P14)

**Answer.** The table holds 198,000 cells (D/t 5 to 100, initial ovality 0 to 0.05, SMYS 245 to
555 MPa, fabrication factor 0.85 to 1.00, with the three safety classes and two API routes as
columns of each cell). All 47 invariants hold in every cell. The whitelist of known causes is
empty, so a return of either fault below fails the tests.

The pass flags compare hydrostatic demand with resistance at 1,000 m. They do not
establish code compliance. Above 3% ovality, a separate assessment is needed (Table 4).

* more ovality never raises the collapse pressure, in any of the eight capacity columns;
* a thicker wall (lower D/t) never lowers it, and a higher SMYS or alpha_fab never lowers it;
* at zero ovality the characteristic p_c equals min(p_el, p_p) of the round-pipe table #6009 to
  2.2e-16. With f0 floored at 0.005, it equals #6009's p_c in every cell to 5.6e-14. The design
  check's p_c, at the cell's alpha_fab, equals the characteristic p_c at max(f0, 0.005) exactly
  in all 198,000 cells, and #6009's p_c in the 4,400 zero-ovality cells to 4.1e-14 (3.2e-14 at alpha_fab 1);
* p_c never exceeds p_el, p_p and the round-pipe value. The safety classes and API routes are in
  order.

History. Two module faults that this table found were fixed on main:

* **#6383, fixed by #6541.** `dnv_external_collapse_check` had no fabrication-factor input and
  took alpha_fab = 1.0. On the original grid (0eac7fef), its p_c exceeded the pressure at
  max(f0, 0.005) with the cell's fabrication factor in all 158,400 cells with alpha_fab < 1, by up to 1.1764 times (D/t 5, f0 0, SMYS 245 MPa, alpha_fab
  0.85), and 1,877 cells passed the normal class at 1,000 m that fail at the cell's alpha_fab.
  Pass flags drive refinement, so changing the check also changes the grid nodes.
  The check now takes `alpha_fab` and the table passes it. The build re-counts both figures:
  ratio 1.0 and 0 such cells (`summary.json`, `design_check_fabrication_factor`).
* **#6384, fixed by #6548.** `dnv_collapse_pressure` and the check accepted booleans (`f_0=True`
  read as 100 % ovality) and a Poisson's ratio above 0.5. They now refuse bool, None and text
  and hold -1 < nu <= 0.5, so nu = 0.5 is still accepted.

Both `cell` and `build_table` accept finite real scalars as defined by
`digitalmodel.common.validate`, including Decimal, Fraction, NumPy numbers and zero-dimensional
numeric arrays. They reject booleans, text, dates, durations, complex values and arrays with
one or more dimensions as nodes. Each node requires D/t > 2, SMYS > 0, 0 <= f0 < 2 - 4/(D/t) and
0 < alpha_fab <= 1. The minor bore must stay open, so Dmin = D (1 - f0/2) > 2t.
Supply axis values as numeric sequences. Mappings and byte strings are rejected.
The published ovality range remains 0 to 0.05. The cell raises ValueError if arithmetic
fails or either #6009 solver differs by more than 1% from the floored pressure. This is a
numerical check. The table retains its tighter invariant tolerances.

The Deckhand `ovality_collapse` tool (website commit c6f946f9) matches the module bit for bit in
all 50 like-for-like cases. In those cases `smys_mpa` is entered as 0.96 SMYS alpha_fab, the
module's f_y alpha_fab. Entering SMYS itself gives up to 1.2248 times the module's p_c in the 50
other cases. The tool applies no alpha_U (aceengineer-website #510, already open) and, as it
states, no fabrication factor.

Five cells were checked by hand (Table 3). An independent cubic solver (`numpy.roots`) agrees with
the table to 9e-16 relative.

The pipeline modules are unchanged by this PR.

## What this adds

* `src/digitalmodel/lookup/ovality_collapse.py`: the table, its cell and its invariants. Each cell
  calls the repository code and repeats no formula. The sweep tool from #5801 (`sweep`, `lookup`,
  `spread`, `check`, `save`) is used unchanged.
* `scripts/lookup/build_ovality_collapse_table.py`: builds the table and writes `summary.json` to
  this folder. The table (CSV 98.8 MB, Parquet 23.5 MB, meta JSON) and the full violation list go
  to `reports/lookup/ovality_collapse/`, which git ignores. The refined grid took 83 s to build before export.
* `scripts/lookup/capture_ovality_collapse_deckhand.py` and
  `tests/lookup/data/ovality_collapse_deckhand_cells.json`: 100 Deckhand answers, captured from
  `mcp-server/local.js` at the website commit that the public service reported. One case was also
  called live, and the answer was identical.
* `tests/lookup/test_ovality_collapse_lookup.py`: small grids (under 1 s), the hand cells, the
  zero-ovality comparison, the input checks, the input probes and the tool check. The tests ask
  that no invariant breaks and that every input probe is refused.

## What each cell calls

| Column group | Function | Notes |
|---|---|---|
| `p_c_mpa`, `p_c_round_mpa`, `p_c_floor_mpa`, `knockdown` | `subsea.pipeline.pipeline_pressure_dnv.dnv_collapse_pressure` | characteristic p_c at f0 as given, at f0 = 0, and at max(f0, 0.005); `knockdown` = p_c / p_c(f0 = 0). f_y = 0.96 SMYS, alpha_fab from the axis |
| `p_c_check_mpa`, `f_0_used`, `p_allow_<class>_mpa`, `util_<class>`, `pass_<class>` | `dnv_external_collapse_check`, once per class (low, normal, high) | floors f0 at 0.005; p_allowable = p_c / (1.15 gamma_SC), gamma_SC 1.04, 1.14, 1.26; the cell's alpha_fab (keyword since #6541) |
| `api_p_c_mpa`, `api_g`, `api_p_allow_<route>_mpa`, `api_pass_<route>` | `subsea.pipeline.pipeline_pressure.api_external_collapse_check` | API RP 1111 shell formula times g(delta) = 1/(1 + 20 delta), delta = f0/2; collapse factor 0.7 (seamless/ERW) and 0.6 (DSAW) |
| `p_el_mpa`, `p_p_mpa`, `p_c_6009_mpa`, `p_c_6009_st_mpa` | `lookup.f101_collapse.collapse_cell` | the cell of the round-pipe table #6009 at the same inputs (`code_checks` cubic and the wall-thickness strategy, both with f0 floored at 0.005) |

Table 1: Code under test.

Fixed inputs: D = 0.3239 m (results depend on D/t only), E = 207 GPa, nu = 0.3, no temperature
de-rating, seawater 1025 kg/m3. The pass flags are set at 1,000 m (10.055 MPa). The allowable
pressures do not depend on depth.

The API ovality is delta = (Dmax - Dmin)/(Dmax + Dmin). With D the mean of Dmax and Dmin, delta =
f0/2. The module multiplies the pure collapse check by g(delta), which gives a lower allowable
than the same check without g(delta). Whether API RP 1111 puts an ovality term in the pure
collapse check is not established here. BSEE TAP 321, Report 4 (Bea and Xu, 2000), states the pure
collapse check in Sec. 4.1.1 (Eqs. 4-4 to 4-6, p. 23) without g(delta). In that report g(delta)
appears only in Eq. 4.23, the combined bending and external pressure check (Sec. 4.3.1, p. 48).
It is the edition question already open in #4277 (item U5), so no new issue was opened for it.

## How to read the table

Load `reports/lookup/ovality_collapse/ovality_collapse_table.csv` with `digitalmodel.lookup.read_csv`
(or the Parquet file), then:

```python
from digitalmodel.lookup import read_csv, lookup, spread
t = read_csv("reports/lookup/ovality_collapse/ovality_collapse_table.csv")
p = {"D_t": 27.0, "ovality": 0.012, "smys_mpa": 450.0, "alpha_fab": 1.0}
r = lookup(t, p, ["p_c_mpa", "knockdown", "p_allow_normal_mpa"])
r.values, r.trusted, r.flag_boundary
spread(t, p, "p_c_mpa", hold=("smys_mpa", "alpha_fab"))
```

* `lookup` interpolates multilinearly. Over 2,000 random points the committed build took 106
  microseconds per lookup and 347 for a direct cell. Timings depend on the machine and its load.
  The relative errors for p_c were 0.26 % at the median, 2.65 % at the 99th percentile
  and 3.05 % at the maximum. The knock-down `knockdown`
  interpolates better (median 0.015 %, 99th percentile 0.84 %, maximum 2.2 %). Where 3 % matters, call the cell directly.
* `r.trusted` is False when the point is outside the grid or when a pass flag differs across the
  cell. At the example point the DSAW flag changes inside the cell (`flag_boundary`
  `api_pass_dsaw`); call the function directly there.
* `spread` gives the range over the neighbouring cells: p_c 17.39 MPa at the example point, with
  14.54 to 21.63 MPa over the 16 neighbouring cells at fixed SMYS and alpha_fab.
* The axes hold the base nodes and the refinement midpoints. The alpha_fab axis has 0.85, 0.89,
  0.93, 0.965 and 1.00, and the SMYS axis has the nine API 5L grades plus midpoints. Only 0.85, 0.93
  and 1.00 are DNV table values.
* Ovality has two nodes either side of the 0.005 floor of the design check (0.0049995 and 0.005).

The knock-down p_c(f0)/p_c(0) for X65, seamless, on the base nodes (from `summary.json`):

| D/t | 0.0025 | 0.005 | 0.01 | 0.02 | 0.03 | 0.05 |
|---|---|---|---|---|---|---|
| 10 | 0.9847 | 0.9698 | 0.9410 | 0.8869 | 0.8374 | 0.7501 |
| 20 | 0.9203 | 0.8648 | 0.7832 | 0.6718 | 0.5933 | 0.4841 |
| 25 | 0.8921 | 0.8293 | 0.7428 | 0.6303 | 0.5533 | 0.4487 |
| 45 | 0.9697 | 0.9414 | 0.8900 | 0.8034 | 0.7330 | 0.6246 |
| 100 | 0.9870 | 0.9743 | 0.9499 | 0.9045 | 0.8633 | 0.7913 |

Table 2: Ovality knock-down. Of the base nodes, ovality lowers collapse most at D/t 25 for X65,
near where p_el and p_p cross.

## Hand checks

f_y = 0.96 SMYS; p_el = 2E/(1 - nu^2) (t/D)^3; p_p = 2 f_y alpha_fab t/D; p_c is the root of
(p - p_el)(p^2 - p_p^2) = p p_el p_p f0 D/t below min(p_el, p_p), found with `numpy.roots`. The
check floors f0 at 0.005 and uses the cell's alpha_fab; allowable normal = p_c/(1.15 x 1.14).
API: p_y = 2 SMYS t/D, p_c = p_y p_el / sqrt(p_y^2 + p_el^2), allowable 0.7 p_c/(1 + 20 f0/2).

| D/t | f0 | SMYS | alpha_fab | p_el | p_p | p_c | round | check p_c | allow normal | API p_c | API g | API allow |
|---|---|---|---|---|---|---|---|---|---|---|---|---|
| 20 | 0.01 | 450 | 1.00 | 56.8681 | 43.2000 | 33.8322 | 43.2000 | 33.8322 | 25.8064 | 35.2883 | 0.9091 | 22.4562 |
| 30 | 0.02 | 360 | 0.93 | 16.8498 | 21.4272 | 10.4153 | 16.8498 | 10.4153 | 7.9446 | 13.7904 | 0.8333 | 8.0444 |
| 45 | 0.005 | 485 | 0.85 | 4.9925 | 17.5893 | 4.6716 | 4.9925 | 4.6716 | 3.5634 | 4.8638 | 0.9524 | 3.2425 |
| 12 | 0.03 | 555 | 1.00 | 263.2784 | 88.8000 | 69.6844 | 88.8000 | 69.6844 | 53.1536 | 87.2704 | 0.7692 | 46.9918 |
| 60 | 0 | 245 | 0.93 | 2.1062 | 7.2912 | 2.1062 | 2.1062 | 1.9267 | 1.4697 | 2.0395 | 1.0000 | 1.4276 |

Table 3: Hand-checked cells (pressures in MPa). The unrounded p_c values match the independent cubic roots to 9e-16 relative.
In rows 2 and 3 (f0 at or above 0.005) the check's p_c equals the characteristic p_c. In row 5
it is below, because the check floors f0 = 0 at 0.005. Before #6541 the check used alpha_fab = 1
and gave 10.7874, 4.7221 and 1.9397 MPa (allowable normal 8.2284, 3.6019 and 1.4796 MPa). The D/t 12 row
equals the #6009 hand cell (69.6844 MPa).

## Sources of the values

Only values are quoted; no licensed text is kept. The DNV rows were checked against the
rules.dnv.com PDFs; the Deckhand tool's own references (EPRG 2022, TU Delft 2016) were not checked.

| Value | Source 1 | Source 2 | Status |
|---|---|---|---|
| Criterion and collapse cubic (Eqs. 5.10-5.14), f0 = (Dmax - Dmin)/D, f0 not below 0.005 | DNV-OS-F101 (Oct 2013), Sec. 5 D401-D402, p. 74, rules.dnv.com public PDF | DNV-OS-F101 (2000), Sec. 5 D503, p. 37, rules.dnv.com public PDF | confirmed |
| Ovality above 3 % assessed in line with D900 | DNV-OS-F101 (Oct 2013) Sec. 5 C202, p. 68 | - | one source, checked by the second reader |
| alpha_fab 1.00 / 0.93 / 0.85 | DNV-OS-F101 (Oct 2013) Table 5-5 | DNV-OS-F101 (Aug 2012) Table 5-5, rules.dnv.com public PDF | confirmed by two DNV editions |
| alpha_U 0.96, gamma_m 1.15, gamma_SC (other) 1.04 / 1.14 / 1.26 | DNV-OS-F101 (Oct 2013) Tables 5-2, 5-3, 5-4 | DNV-OS-F101 (2000) Tables 5-1, 5-4, 5-5 | confirmed |
| API collapse factor 0.7 (seamless, ERW) and 0.6 (DSAW); shell formula; delta = (Dmax - Dmin)/(Dmax + Dmin) | BSEE TAP 321, Report 4 (Bea and Xu, 2000), Sec. 4.1.1, Eqs. 4-4 to 4-6, p. 23; the delta ratio on p. 22 and with Eq. 4.23 on p. 48 | - | confirmed |
| API g(delta) = 1/(1 + 20 delta) in the pure collapse check | module docstring (API RP 1111 Eq. 13) | - | not found in a public source, assumed |
| API 5L SMYS 245, 290, 320, 360, 390, 415, 450, 485, 555 MPa | API 5L / ISO 3183 grade designations L245 to L555 (the number is the SMYS in MPa) | - | by designation; the paid standard was not opened |
| E 207 GPa, nu 0.3 | module defaults | - | assumed |

Table 4: Sources. DNV-ST-F101 (2021) was not checked: the address tried returned a landing page,
not the PDF.
