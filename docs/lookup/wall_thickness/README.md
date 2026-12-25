# Pipeline wall thickness for pressure containment as a lookup table (P14, module 5)

**Answer.** Five tables hold 191,151 cells, and none breaks an invariant. The B31.4 table
(38,016 cells) and the B31.8 table (39,375 cells) were clean from the start. The three DNV tables
(safety class low 38,880, normal 37,440, high 37,440) broke one invariant in 15,408 cells:
`dnv_wall_thickness` returned a wall at or above D/2 that the module's own `dnv_maop` then refused
(#6172). Since #6209 on main, `dnv_wall_thickness` refuses those walls. The table now records the
15,408 cells (4,812 + 5,200 + 5,396) as refusals (`half_D` True, NaN wall), as it records B31
cells refused at D/6, and the refusal never switches off as a case gets more severe. In 124 of
the refused cells the corrosion allowance is zero. Most of these need the 12.5 % fabrication
tolerance as well: set to zero tolerance, 108 of the 124 fall below D/2 and 16 are still refused
(all in safety class high, all with derating). The round trip ran in the other 98,352 DNV cells
(34,068 + 32,240 + 32,044) and passed in every one: the module's MAOP and containment check at
the sized wall give back the design pressure. A stricter safety class never needs less wall
(72,000 cell pairs checked, with a refusal counted as an infinite wall). Unusual inputs gave two
more issues: `dnv_wall_thickness` accepted NaN and negative pressure and diameter (#6173, also
fixed by #6209; zero pressure stays allowed), and the B31 engine refused NumPy integer and
`float32` inputs (#6174, closed). This change touches no engine module.

Six wall spot-checks (S1 to S6) agree with the float hand expressions to within 2.3e-16
relative error (3e-16 against exact arithmetic). In the other two (S7 and S8) the hand wall
reaches D/2 or D/6, and the table refuses the cell. The two
Deckhand tools that call these modules agree with the table (see "Deckhand check" below).

## What it builds

* `src/digitalmodel/lookup/wall_thickness.py`: the cells and the invariants. Each cell calls the
  code function and repeats no formula. The sweep tool (`digitalmodel.lookup`) is unchanged.
* `scripts/lookup/build_wall_thickness_table.py`: builds the five tables and writes
  `summary.json` here. The tables (CSV, Parquet, meta JSON) and the full violation list go to
  `reports/lookup/wall_thickness/`, which git ignores. A build takes about 15 to 95 s, depending
  on machine load.
* `tests/lookup/test_wall_thickness_lookup.py`: small grids (2,754 cells: 324 B31.4, 486 B31.8 and 648 per DNV class), the spot-checks
  and unusual inputs.

| Table | Function called | Swept inputs (base values) |
|---|---|---|
| `b31_4` | `process_piping.b31_wall_thickness.compare_b31_wall_thickness`, B31.4 block | p 0.1 to 100 MPa (9); D 10 to 2,500 mm (6); SMYS 100 to 1,000 MPa (5); F 0.54, 0.60, 0.72; E 0.60, 0.80, 1.00; CA 0, 3, 25 mm |
| `b31_8` | the same, B31.8 block, E = 1 | p, D, SMYS as above; F 0.40, 0.50, 0.60, 0.72, 0.80; T 0.867, 0.900, 0.933, 0.967, 1.000; CA 0, 3, 25 mm |
| `dnv_low`, `dnv_normal`, `dnv_high` | `subsea.pipeline.pipeline_pressure.dnv_wall_thickness`; round trip `dnv_maop`, `dnv_pressure_containment_check` | p 0.5 to 200 MPa (9); D 10 to 2,500 mm (5); SMYS 245, 415, 555, 690 MPa; SMTS/SMYS 1.0, 1.15, 1.25, 1.5; derating 0, 30, 90 MPa; CA 0, 3, 25 mm; fabrication tolerance 0, 12.5 % |

Table 1: Sweep definition. The ranges are those the Deckhand tools accept (B31: 0 < p <= 100 MPa,
D 10 to 2,500 mm, SMYS 100 to 1,000 MPa, CA 0 to 25 mm; DNV: p up to 200 MPa). For B31.4 and
B31.8 the mill tolerance is 0, because that function does not deduct it for these codes. For DNV
the external pressure is 0 (no credit, as in the Deckhand tool). `dnv_wall_thickness` has no
temperature input, so the derating is passed as a material with SMYS and SMTS both lowered by it.
The module's burst strength min((SMYS - f) a_U, (SMTS - f) a_U / 1.15) is the same either way.
The round trip then calls `dnv_maop` with `temp_derating` on the original material.
SMTS/SMYS = 1.15 is a probe value. The two terms are equal where SMTS/SMYS = 1.15 - 0.15 f / SMYS,
so 1.15 is the switch only at zero derating. With derating the switch is lower: for SMYS 245 MPa
and f = 90 MPa it is 1.15 - 0.15 x 90 / 245 = 1.094898, and at the 1.15 probe the yield term
(148.8 MPa) already governs over the tensile term (160.069565 MPa).

**Refinement.** The sweep tool inserts a midpoint where neighbouring cells differ in wall/D by more
than 0.01, or where the refusal flag flips. Midpoints in pressure and diameter are geometric.
Every table reached the 40,000-cell cap after one or two passes (`refine_capped` in
`summary.json`): B31.4 has 16 x 11 x 8 x 3 x 3 x 3 cells, B31.8 15 x 7 x 5 x 5 x 5 x 3, and the
DNV tables have 12 or 13 pressures and 8 or 9 diameters.

## Invariants (checked on every cell)

| # | Invariant | B31.4 | B31.8 | DNV (3 tables) |
|---|---|---|---|---|
| 1 | Wall rises with p and with D | 0 | 0 | 0 |
| 2 | Wall falls with SMYS, and with E (B31.4) and T (B31.8) | 0 | 0 | 0 |
| 3 | A stricter class never needs less wall: wall falls with F; DNV low <= normal <= high | 0 | 0 | 0 |
| 4 | The corrosion allowance adds exactly its value. DNV: exactly t_corr / (1 - tol), because the module applies the fabrication tolerance to the whole nominal wall. The pressure wall does not change with CA. | 0 | 0 | 0 |
| 5 | DNV: wall falls with SMTS/SMYS and rises with derating and fabrication tolerance | - | - | 0 |
| 6 | B31: a refusal (thin-wall screen, nominal >= D/6) does not switch off as the case gets more severe, and every accepted wall is below D/6 | 0 | 0 | - |
| 7 | DNV: no wall at or above D/2 is returned (the engine refuses it), and a refusal does not switch off as the case gets more severe | - | - | 0 (15,408 before #6209) |
| 8 | DNV: at the sized wall, MAOP / p_d = 1 and utilisation = 1, both within 1e-9. Checked only where a wall was returned (98,352 round trips run; 15,408 refused cells skipped) | - | - | 0 |
| 9 | No NaN wall, except in refused cells | 0 | 0 | 0 |

Table 2: Violations by invariant. "Exactly" means within 4 ulps of the wall. The B31 engine
refused 11,127 B31.4 cells and 12,917 B31.8 cells. These are cells outside its thin-wall screen,
not breaks. The DNV engine refused 4,812 low, 5,200 normal and 5,396 high cells at D/2. The round
trip (invariant 8) does not run in those cells, because there is no wall to check. They are skips,
recorded as `round_trips_skipped` in `summary.json`, and are not counted as passes. A missing
(NaN) allowance residual fails invariant 4; only a cell the engine refused is exempt. In the DNV
class ordering a refused cell counts as an infinite wall, so a refusal in a milder class next to
a wall in a stricter class would be a break. The base grids alone (no refinement) also give 0
breaks. Before #6209 they had 1,907, 1,915 and 1,974 DNV cells above D/2.

**Where DNV refuses at D/2.** The refusals cover every swept pressure, all diameters up to 2,500 mm
and all three derating values. Most of the cells (13,680 of 15,408) have a 25 mm allowance on a
pipe of 50 mm or less, 508 have a 25 mm allowance on a larger pipe, and 1,096 have a 3 mm
allowance. The 124 cells without an allowance all
have a pressure of 100 MPa or more and a derating of 90 MPa (116 cells) or 30 MPa (8 cells); none
has zero derating. 116 of the 124 have a 12.5 % fabrication tolerance, and the tolerance is what
takes 108 of them over D/2: re-sized with zero tolerance, 108 (36 low, 32 normal, 40 high) fall
below D/2. For example, p 200 MPa, D 50 mm, SMYS = SMTS = 245 MPa, f 90 MPa, CA 0, class low gives
23.852 mm at zero tolerance (below 25 mm) and 23.852 / 0.875 = 27.259 mm at 12.5 %, which is
refused. The other 16 (all class high) are refused without allowance or tolerance; 8 of them are
table cells with zero tolerance. Before #6209 the largest wall returned was 3.46 times the
diameter.

## Spot-checks (hand calculations)

The B31 rows use t = p D / (2 SMYS F E T) and nominal = t + CA. The DNV rows use f_cb =
min((SMYS - f) 0.96, (SMTS - f) 0.96 / 1.15), p_req = 1.1 x 1.15 x k x p_d with k = 1.046 x 1.03
(low), 1.138 (normal) or 1.308 (high), t1 = p_req D / (4/sqrt(3) f_cb + p_req), and
t = (t1 + CA) / (1 - tol).

| # | Cell | Hand calculation | Hand, mm | Table, mm |
|---|---|---|---|---|
| S1 | B31.8: p 10, D 508, SMYS 448, F 0.72, T 0.967, CA 3 | 10 x 508 / (2 x 448 x 0.72 x 0.967) + 3 = 8.14323 + 3 | 11.143231 | 11.143231 |
| S2 | B31.4: p 10, D 168.3, SMYS 241, F 0.72, E 0.8, CA 3 | 10 x 168.3 / (2 x 0.72 x 0.8 x 241) + 3 = 6.06198 + 3 | 9.061981 | 9.061981 |
| S3 | B31.8 class 4: p 5, D 1016, SMYS 552, F 0.40, T 0.867, CA 0 | 5 x 1016 / (2 x 552 x 0.40 x 0.867) | 13.268308 | 13.268308 |
| S4 | DNV normal: p 20, D 273.1, SMYS 415, SMTS 518.75, f 0, CA 3, tol 12.5 % | f_cb = min(398.4, 433.04) = 398.4; p_req = 28.7914; t1 = 8.28674; (8.28674 + 3) / 0.875 | 12.899134 | 12.899134 |
| S5 | DNV low, tensile term governs: p 10, D 1016, SMYS = SMTS = 555, f 30, CA 0, tol 0 | f_cb = min(504, 438.261) = 438.261; p_req = 13.6289; t1 = 13.49932 | 13.499325 | 13.499325 |
| S6 | DNV high, derated: p 50, D 50, SMYS 245, SMTS 367.5, f 90, CA 0, tol 12.5 % | f_cb = min(148.8, 231.652) = 148.8; p_req = 82.731; t1 = 9.70179; / 0.875 | 11.087757 | 11.087757 |
| S7 | DNV high, refused at D/2: p 200, D 50, SMYS = SMTS = 245, f 90, CA 0, tol 12.5 % | f_cb = 129.391; p_req = 330.924; t1 = 26.27464 (> D/2 already); / 0.875 = 30.028155 >= D/2 = 25 | 30.028155 | refused, `half_D` True |
| S8 | B31.8 refusal: p 100, D 10, SMYS 100, F 0.40, T 1, CA 0 | t = 100 x 10 / (2 x 100 x 0.40) = 12.5 >= D/6 = 1.667 | refused | refused |

Table 3: Spot-checks (p in MPa, lengths in mm, strengths and derating f in MPa). The relative
difference from the float hand expressions is at most 2.3e-16 (3e-16 from exact arithmetic). In S4 to S6, MAOP / p_d and the utilisation are 1 within
3.4e-16. The tests repeat these cells.

## Deckhand check

| Tool | Cell | Tool result | Table |
|---|---|---|---|
| `pipe_wall_thickness` (B31.8 block) | S1 | nominal 11.143230577305035 mm | 11.143230577305035 mm |
| `pipe_wall_thickness` (B31.4 block) | S2 | nominal 9.06198132780083 mm; pressure wall 6.061981327800829 mm | 9.06198132780083; 6.06198132780083 mm |
| `pipe_wall_thickness` (B31.8 block) | S3 | nominal 13.268308175785233 mm | 13.268308175785233 mm |
| `pipe_wall_thickness` (B31.8 block) | S8 | refused: ordered wall 12.5 mm reaches D/6 | refused |
| `pipe_pressure_containment_dnv` at the table wall | S4 | MAOP 20.000000000000004 MPa | p_d 20 MPa |
| `pipe_pressure_containment_dnv` at the table wall | S5 | MAOP 9.999999999999998 MPa, system test governs | p_d 10 MPa |
| `pipe_pressure_containment_dnv` at the table wall | S6 | MAOP 50.00000000000001 MPa | p_d 50 MPa |
| `pipe_pressure_containment_dnv` at the table wall | S7 | refused: D must exceed twice the wall | refused, `half_D` True |

Table 4: The Deckhand tools (server 1.0.0, ported from these functions) against the table. The B31
walls agree to the last digit, except for one ulp in the S2 pressure wall. The DNV tool
returns MAOP = p_d at the table's wall, as the round trip does. In S7 the tool was given the
30.028155 mm wall that `dnv_wall_thickness` returned before #6209 and refused it (#6172). The
engine now refuses that wall itself, so the table and the tool agree.

## How to read the table

* Load a table with `digitalmodel.lookup.read_csv("reports/lookup/wall_thickness/b31_8_table.csv")`.
  Each row holds the swept inputs, the fixed inputs (`code` or `safety_class`) and the outputs.
* B31 columns: `t_mm` is the pressure design wall and `nominal_mm` is `t_mm` + CA, both in mm.
  `t_over_D` is nominal / D. `ca_residual_m` is (nominal - t) - CA, which is 0 up to rounding.
  `refused` is True where the engine refused the case at D/6, and the walls are then NaN.
* DNV columns: `t_mm` is the minimum nominal wall. `maop_ratio` is MAOP / p_d and
  `check_utilisation` is the utilisation at that wall. `half_D` is True where
  `dnv_wall_thickness` refused the wall at D/2; the wall and the round trip are then NaN.
* `lookup(table, point)` interpolates multilinearly. Do not use the value if `outside_grid` or
  `flag_boundary` is set, or if `lr.flags["half_D"]` (DNV) or `lr.flags["refused"]` (B31) is True.
  The boundary flag warns only where neighbouring cells disagree. Where every neighbouring cell is
  flagged, the cell is uniformly invalid; since #6527 `lookup` also lists the output in
  `nan_outputs` and sets `trusted` False when a weighted corner is refused (at S7: NaN wall,
  `nan_outputs` `["t_mm"]`, `trusted` False, `half_D` True). Still reject `flags["half_D"]` /
  `flags["refused"]`. `spread(table, point, "nominal_mm")` gives the range over the
  neighbouring cells.
* The table is coarse. Over 1,000 random points per table, at points away from a refusal or D/2
  boundary and not inside a flagged region, the median relative error of the interpolated wall is 0.5 % (B31.4), 0.8 % (B31.8)
  and 0.9 % (DNV), and the largest is 8.1 %, 19.8 % and 7.9 %. For a design value, call the
  function or the Deckhand tool. Use the table to see trends and to check invariants.
* The table is not faster. In this build one lookup took 181 to 398 us and one direct call 17 to
  35 us (`summary.json`, `accuracy`: mean per table over 1,000 calls). The times vary with machine load.

## Sources of the swept code values

| Value | Sources checked | Status |
|---|---|---|
| F 0.72, 0.60, 0.50, 0.40 by class location 1 to 4 | 49 CFR 192.111(a): eCFR (current) and the GPO annual edition (2024) | confirmed |
| F 0.80, Class 1 | 49 CFR 192.620(a)(1) alternative design factor: eCFR and GPO 2024. The B31.8 Class 1 Division 1 value was not checked. | confirmed as the CFR alternative; the B31.8 value is assumed |
| T 1.000, 0.967, 0.933, 0.900, 0.867 at 250 to 450 deg F | 49 CFR 192.115: eCFR and GPO 2024 | confirmed |
| E 1.00, 0.80, 0.60 | 49 CFR 192.113(a) (gas) and 195.106(e)(1) (liquid): eCFR and GPO 2024. The sweep feeds E to the B31.4 (liquid) block only, so 195.106(e)(1) is the governing citation; the pipe categories that carry each factor differ between the two parts. | confirmed |
| B31.4 F 0.72, 0.60, 0.54 | 49 CFR 195.106(a): eCFR and GPO 2024 | confirmed |
| DNV gamma_SC 1.046, 1.138, 1.308; 1.03 low-class test; gamma_m 1.15; gamma_inc 1.10; alpha_U 0.96 | DNV-OS-F101 October 2013 (official PDF, rules.dnv.com): Table 3-1 (gamma_inc), 5-2 (gamma_m), 5-3 and its note 2 (gamma_SC, low class effectively 3 % higher), 5-4 (alpha_U). Read by the second reader; the worker did not reread the PDF. | confirmed (DNV-OS-F101 2013-10) |

Table 5: The CFR values are the US regulator's. ASME B31.4 and B31.8 themselves were not read,
and no ASME edition is claimed. The swept SMYS, pressure, diameter, allowance and derating values
are inputs, not code values.
