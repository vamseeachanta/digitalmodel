# Static kick tolerance as lookup tables (P14 module 26)

**Answer.** Two tables, 465,984 cells. Neither breaks an invariant in any cell. The `kick`
table has 393,984 cells over mud weight, influx density, shoe fracture EMW, kick intensity,
shoe depth and open-hole length. The `geometry` table has 72,000 cells and adds TD, hole and
pipe diameter as axes.

- A stronger shoe never lowers the kick tolerance.
- Heavier mud never raises it.
- Zero margin gives zero tolerance.
- The ten other invariants below also hold.

Unusual inputs found three module faults: booleans read as numbers (#6385), overflowing squared
diameters (#6386) and exact limit comparisons (#6387). Main has fixed all three (c2668caf7,
dc5473bfb, fa94a4f10), and all 58 probes now behave as expected. The table functions refuse
booleans, text, time values, arrays with dimensions and non-finite capacities as the module does.

The Deckhand tool `casing_kick_tolerance` matches the table exactly at all 18 cells checked:
volume, height, shoe margin, KI0, capacity and verdict. At 7 probes at a limit, the module and
the tool now give the same verdict. The tool's output contradicts itself at one such limit
(aceengineer-website#516). Seven hand calculations agree with the table to 1e-12.

## What is built

* `src/digitalmodel/lookup/kick_tolerance.py`: the two tables. Each cell calls
  `well.drilling.casing_seats.kick_tolerance`, the function the Deckhand tool ports, on a
  `CasingSection` built from the cell inputs. The cell repeats no formula of the module to
  produce a tabulated value.
* `scripts/lookup/build_kick_tolerance_table.py`: builds the tables and writes `summary.json`
  in this folder. The tables (CSV, Parquet, meta JSON) and the violation list go to
  `reports/lookup/kick_tolerance/`, which git ignores. The recorded build took 51 s for the tables
(12 s base, 39 s refined) and about 90 s with the accuracy checks; timings vary by machine.
* `tests/lookup/test_kick_tolerance_lookup.py`: small grids, the hand checks, the Deckhand
  cells and probes, unusual inputs, and a rebuild against `summary.json` (marked slow).
* `tests/lookup/data/kick_tolerance_deckhand_cells.json`: the recorded tool outputs.

The sweep tool (`digitalmodel.lookup.table`, `digitalmodel.lookup.invariants`) is unchanged.

## Grid

| Table | Axes (grid order) | Fixed | Base grid | Refined |
|---|---|---|---|---|
| `kick` | MW 9-20 ppg; influx 0.2-8.3 ppg; FG at shoe 9-22 ppg; KI 0-3 ppg; shoe 200-30,000 ft; open hole 50-10,000 ft | hole 8.5 in, pipe 5 in | 11 x 6 x 12 x 6 x 8 x 6 = 228,096 | 19 x 6 x 12 x 6 x 8 x 6 = 393,984 (1 pass, stopped at the 400,000 cap) |
| `geometry` | MW 9-18; influx 0.2-6; FG 9-22; KI 0-2; shoe 1,000-20,000 ft; TD 2,000-40,000 ft; hole 6-26 in; pipe 2.875-9.5 in | - | 4 x 3 x 5 x 3 x 4 x 5 x 5 x 4 = 72,000 | not refined |

Table 1: Sweep definition. Minimum acceptable volume 0 in every cell.

* **Ranges.** The module states no limits beyond positive, finite inputs. The ranges follow the
  Deckhand tool's ordinary ranges (shoe and bottom 200-40,000 ft, FG 5-22 ppg, influx
  0.2-11 ppg, KI 0.1-3 ppg), cut where the module refuses a cell. Influx stops at 8.3 ppg
  (about fresh water) because the module refuses an influx at or above the mud weight, and the
  lightest mud is 9 ppg. A brine influx in heavy mud is therefore not tabulated. TD reaches the
  tool's 40,000 ft limit (shoe 30,000 + open 10,000). The hole and pipe sizes are common bit and
  drill-string sizes, chosen as examples (assumed, not sourced).
* **TD as open-hole length.** In the `kick` table the depth axes are the shoe and the open
  length, so every cell has a shoe above TD. `lookup_kick(..., td_ft=...)` and `kick_volume`
  take TD and convert it. The `geometry` table uses TD directly, so it can check "a deeper shoe
  at the same TD never lowers the tolerance"; its 29,160 cells with the shoe at or below TD, or
  the pipe not inside the hole, are kept as NaN with `invalid` True.
* **Refinement.** Midpoints are added where a flag flips between neighbours (`no_tolerance`,
  `refused`) or the height as a fraction of the open hole changes by more than 0.1. Flag flips
  score highest, and ties are taken in grid order, so the first pass added 8 mud weights
  (9.5 to 16.5 ppg) and reached the cap. Mud weight and influx density come first in the grid
  because the result bends only in them, through 1/(MW - rho). The height is linear in FG, KI,
  shoe and open length separately.
* **Regimes.** In the `kick` table, 231,390 cells have no tolerance (FG at or below
  MW + KI TD / shoe), 107,833 are refused because the influx would reach the shoe, and 54,761
  give a volume (231,390 + 107,833 + 54,761 = 393,984). One cell (MW 9, influx 0.2, FG 20, KI 0,
  shoe 200 ft, open 250 ft) has H = 200 x 11 / 8.8 = 250 ft, the open hole exactly; in floating
  point H = 249.99999999999997, which the module refuses since #6387 was fixed.

## How to read the table

Each cell holds these columns:

* `volume_bbl`: the module's kick tolerance.
* `influx_height_ft`: the module's influx height.
* `shoe_margin_psi`: the module's shoe margin.
* `ki0_ppg`: the zero-volume kick intensity.
* `capacity_bbl_ft`: the annular capacity.
* `status`: the module's status: "no tolerance", "meets minimum volume" (the minimum is 0) or
  "refused: influx reaches shoe".
* The flags `no_tolerance`, `refused` and `invalid`.
* `signed_height_ft` and `available_ft_ppg` (see below).

A refused cell keeps the refusal's `formula_height_ft` and `margin_filled_psi`; its volume is
NaN. The module refuses such a case because, once the influx fills the open hole, the static
shoe pressure stops rising, so this method has no volume limit to report. `margin_filled_psi`
is NaN in every other cell, so `lookup_kick` leaves it out of its default outputs; asked for by
name, it marks a result untrusted unless every weighted corner is refused.

**Use `kick_volume`, not interpolation of `volume_bbl`.** The volume has two regime boundaries
(no tolerance, refused). They cut through most cells that hold a tolerance: of 2,000 random
points with a tolerance, only 46 lie in a cell whose corners all share one regime. That is
why each cell also holds two smooth columns:

* `available_ft_ppg` = (KI0 - KI) TD: the shoe margin left after the kick intensity, taken from
  the module's `zero_volume_kick_intensity_ppg`. In a refused cell it is the formula height
  times (MW - rho).
* `signed_height_ft` = `available_ft_ppg` / (MW - rho): the height before the module clips it
  at 0. Invariant 13 checks it against the module's height in every cell.

`available_ft_ppg` = shoe (FG - MW) - TD KI is linear in each of shoe, open length, FG, MW and KI
separately, so multilinear interpolation reproduces it to rounding. `kick_volume(table, mw_ppg=,
rho_ppg=, fg_ppg=, ki_ppg=, shoe_ft=, td_ft=, hole_in=, pipe_in=)` does four things:

1. interpolates `available_ft_ppg`;
2. divides it by (MW - rho) at the point;
3. decides the regime with the module's own tests on the point's inputs, not on the
   interpolated value: "no tolerance" where the margin shoe (FG - MW) is within the demand
   TD KI, and "refused" where the open hole is within the height (margin - demand) / (MW - rho),
   each by `within_limit` (1e-9 relative), so a rounding residue cannot change the regime;
4. multiplies the height by (D_h^2 - D_p^2) / 1029.4 for any hole and pipe, and raises
   ValueError when the capacity or volume is not finite, as the module does.

Accepted inputs: finite real numbers, Python or NumPy (int32, int64, float32, float64) or a
0-d numeric array, not booleans, text, `timedelta64`, `datetime64` or arrays with dimensions, with 0 < pipe < hole and 0 <= influx density < MW. A point beyond the grid is clamped
and returned with `trusted` False and the axis named in `outside_grid`. `lookup_kick` passes any
key other than the swept inputs on to `lookup`, so `hole_in=12.0` against the `kick` table's
fixed 8.5 in is refused, not ignored.

| Check (4,000 random points inside the `kick` ranges, random hole 6-26 in and pipe) | Result |
|---|---|
| same regime as a direct call | 4,000 of 4,000 |
| volume, relative error (693 points with a tolerance) | median 2e-16, largest 2e-14 |
| time per call, `kick_volume` / direct `kick_tolerance` | 0.44 ms / 0.031 ms in the recorded build |

Table 2: Accuracy of `kick_volume`. Interpolating `volume_bbl` itself is accurate only where
all corners have a tolerance: median 0.4 %, largest 2.4 %, at the 46 such points. Separate tests
check the regime at the thresholds: zero margin off the grid, KI 1e-10 below KI0, an open hole
1e-10 relative above the height, a height equal to the open hole, and KI equal to KI0.

The lookup is exact because the method is a closed form. The table is a record and an
invariant check of the module over its range, not a speed-up: in pure Python a direct call was
about 12 to 14 times faster than a lookup in the recorded build (`lookup_kick` 507 us against
42 us, `kick_volume` 438 us against 31 us). The ratio varies by machine; an earlier build gave
about 30 to 50.

## Invariants (every cell)

1. A valid, non-refused cell has finite outputs.
2. A stronger shoe (higher FG) never lowers the volume.
3. Heavier mud never raises the volume, at the same kick intensity over the mud. This is how
   the module defines KI. At a fixed formation pressure, heavier mud would raise the tolerance,
   so that is not an invariant.
4. Zero margin (FG = MW) gives zero volume and "no tolerance".
5. A higher kick intensity never raises the volume.
6. A denser influx never lowers the volume (a gas kick is the worst case).
7. A longer open hole (deeper TD at the same shoe) never raises the volume. In `geometry`, a
   deeper shoe at the same TD never lowers it.
8. "No tolerance" holds exactly where the volume is 0, and exactly where KI >= KI0, judged as
   the module does: shoe (FG - MW) within TD KI by `within_limit` (1e-9 relative).
9. Volume = height x capacity, capacity = (D_h^2 - D_p^2) / 1029.4, and a reported height is
   below the open hole.
10. A refusal happens exactly where the formula height reaches the open hole (`within_limit`).
11. KI0 = shoe (FG - MW) / TD, and the shoe margin = 0.052 shoe (FG - MW).
12. (`geometry`) The height does not change with hole or pipe diameter. The volume does not
    fall with hole diameter or rise with pipe diameter.
13. `signed_height_ft` equals the module height where there is a tolerance. Where there is
    none, it is not above 0 (to the module's 1e-9 relative tolerance). Where refused, it equals
    the refusal's formula height and is at, within rounding of, or above the open hole.

Every invariant held in every cell and pair of neighbours checked, in both tables
(`summary.json`, `checked`). A refused or invalid cell has NaN volume and is skipped by the
monotone checks. A step from refused to a finite volume is a step from "no limit" to a limit,
so it is consistent with every direction above.

## Hand checks

Annular capacity at 8.5 in x 5 in = (72.25 - 25) / 1029.4 = 0.0459005 bbl/ft.
"Available" = shoe (FG - MW) - TD KI, in ft ppg; height H = available / (MW - rho).

| Cell | Arithmetic | Hand | Table |
|---|---|---|---|
| H1 shoe 10,000 ft, TD 12,500 ft, FG 16, MW 15, KI 0.5, influx 2 | 10,000 x 1 - 12,500 x 0.5 = 3,750; H = 3,750 / 13 = 288.46 ft; x 0.0459005 | 13.2405 bbl | 13.24053593579531 |
| H2 shoe 20,000, TD 25,000, FG 18, MW 16, KI 1, influx 0.2 | 40,000 - 25,000 = 15,000; H = 15,000 / 15.8 = 949.37 ft; x 0.0459005 | 43.5764 bbl | 43.576447383630125 |
| H3 FG = MW = 15, KI 0 | available 0 | 0, no tolerance | 0, no tolerance |
| H4 shoe 10,000, TD 20,000, FG 12, MW 11, KI 0.5 | KI0 = 10,000 x 1 / 20,000 = 0.5 = KI; available 0 | 0, no tolerance | 0, no tolerance |
| H5 shoe 6,000, open 250 ft, FG 14, MW 12, KI 0, influx 2 | H = 6,000 x 2 / 10 = 1,200 ft >= 250 ft | refused | refused, formula height 1,200 ft |
| H6 shoe 5,000, TD 12,000, FG 15, MW 12, KI 0.5, influx 2, 17.5 in x 5 in | 15,000 - 6,000 = 9,000; H = 900 ft; x (306.25 - 25) / 1029.4 | 245.8957 bbl | 245.8956673790557 |
| H7 shoe margin of H1 | 0.052 x 10,000 x (16 - 15) | 520 psi | 520.0 |

Table 3: Hand calculations. H1, H2 and H6 are also Deckhand cells K1, K2 and G1, with the
same values.

## Deckhand tool check

`casing_kick_tolerance` ports `kick_tolerance`, and the mud-weight step of
`select_casing_seats` (MW = pore + trip margin). Each cell was sent with pore EMW = the cell MW
and the trip and kick margins at 0, so the tool's mud weight is the cell's. The calls were
JSON-RPC `tools/call` requests to the public endpoint (website commit c6f946f, 23 Dec 2026),
recorded in `tests/lookup/data/kick_tolerance_deckhand_cells.json`. One cell (K2) was repeated
through the MCP connector and returned the same 43.576447383630125 bbl.

* **18 table cells.** 14 come from the `kick` table and 4 from `geometry`. Between them they
  cover tolerance, below minimum, zero margin, FG below MW, KI = KI0, refused, KI 0 and 3, and
  hole sizes 6 to 26 in. All 18 match the table exactly in kick tolerance, height, shoe margin,
  KI0 and capacity. The verdict and the refusal match too.
* **7 probes at a limit to rounding.** The module and the tool give the same verdict at all 7.
  * P4, a height exactly equal to the open hole: both refuse. P6, a minimum volume equal to the
    tolerance: both pass.
  * P3b, a height 1e-10 relative below the open hole: both refuse. P5, influx density 1e-12
    below the mud weight: both refuse the input. Before fa94a4f10 (#6387) the module compared
    these limits exactly and gave 45.90 bbl and no tolerance.
  * P1 and P2, KI 1e-10 below KI0: both say no tolerance, and the module gives 0 bbl. The tool
    reports `no_tolerance: true` beside a nonzero 1.67e-9 bbl, issue aceengineer-website#516;
    this is the only remaining difference.
  * P3, a height 1e-9 relative below the open hole, falls just outside the 1e-9 band, and both
    report 45.90 bbl.

## Unusual inputs

`kick_tolerance` was called directly on 58 probes (`run_probes`): NaN, infinite, negative and
zero values of every input; shoe at the datum; zero influx density and KI; influx equal to the
mud weight; pipe equal to the hole; shoe at TD; NumPy integer and float32 inputs; booleans;
and huge diameters. All 58 behave as expected on the current module. A probe counts as
refused on ValueError or TypeError.

| Former fault | Probes | Issue | Fixed on main | Behaviour now |
|---|---|---|---|---|
| Booleans read as numbers (`hole_in=True` gave 0.0756 bbl, `ki_ppg=False` 14.96 bbl, `numpy.True_` accepted) | 7 | #6385 | c2668caf7 (#6551) | TypeError |
| Squared diameters overflow (1e160 in raised `OverflowError`, `numpy.float64(1e200)` gave an infinite volume that passed, `numpy.int64(4e9)` wrapped to a negative volume) | 3 | #6386 | dc5473bfb (#6565) | 1e160 and 1e200: ValueError; int64 4e9: a finite 1.61e18 bbl |
| Exact limit comparisons (Deckhand probes P1, P2, P3b, P5) | - | #6387 | fa94a4f10 (#6605) | `within_limit`, 1e-9 relative |

Table 4: Module faults found by the probes, all fixed on main. NumPy integer and float32 inputs
of ordinary size are accepted. `kick_cell`, `geometry_cell`, `lookup_kick` and `kick_volume`
refuse booleans, text, NumPy time values (`timedelta64`, `datetime64`), arrays with dimensions,
masked values and complex numbers with TypeError, through the module's own check
(`digitalmodel.common.validate.real`), and convert other inputs to plain floats; `kick_volume` refuses a
non-finite capacity or volume with ValueError.

## Sources

| Value or relation | Source 1 | Source 2 | Status |
|---|---|---|---|
| 0.052 psi/ft per ppg | IADC WellSharp Formula Sheet, Field Units, rev. 4 (26 Mar 2025), items 13-14 | IWCF EX-0039 Well Intervention API Formula Sheet, v3.0 (Nov 2023), "constant factor pressure" | confirmed |
| 1029.4 in^2 ft/bbl, annular capacity (D^2 - d^2) / 1029.4 | IADC sheet, item 11 | IWCF EX-0039, "constant factor capacity" | confirmed |
| Shoe margin 0.052 shoe (FG - MW) | IADC sheet, item 25 (MAASP from the maximum allowable mud weight) | BSEE TAP 008 (below), the (rho_ff - rho_m) Dff term of Eq. (1) | confirmed |
| Static shut-in kick tolerance, influx at bottom, shoe as weakest point | BSEE TAP project 008, *Improved Kick Tolerance Analysis* (LSU/MMS, Ohara and Flores-Avila, ed. J. R. Smith), Eq. (1): KT = (rho_ff - rho_m) Dff/D - (rho_m - rho_k) Lk/D; solved for Lk at KT = KI this is the module's H | Santos, Catak and Valluri, "Concepts, misconceptions about kick tolerance", *Drilling Contractor* (IADC), Nov 2010: maximum influx height at the shoe from FG, MW, influx density and pore pressure, turned into a volume with the annular capacity (method steps only, no closed form) | confirmed (closed form from one source, steps from both) |
| Hole and pipe sizes, axis ranges | - | - | assumed (example sizes; the tool's ordinary ranges) |

Table 5: Sources. Values are quoted; no text is copied. The second source describes the
current practice of a Boyle's-law expansion of the influx from the shoe to the bottom, taking
the smaller volume, and argues that this step is flawed. The module
leaves that out ("no gas expansion", its screening basis), so the table gives the module's
static number, not a full kick tolerance.

Links: [IADC formula sheet](https://iadc.org/wp-content/uploads/2025/04/WSP-FormulaSheet_FieldUnits_rev4.pdf),
[IWCF EX-0039](https://www.iwcf.org/wp-content/uploads/2025/11/EX-0039-Well-Intervention-English-API-Formula-Sheet.pdf),
[BSEE TAP 008](https://www.bsee.gov/sites/bsee.gov/files/tap-technical-assessment-program/008dm.pdf),
[Drilling Contractor, Nov 2010](https://drillingcontractor.org/concepts-misconceptions-about-kick-tolerance-7453).

## Limits of this table

These are the module's limits, and they apply to every cell:

* vertical well, static shut-in, one undispersed bubble at the bit;
* no gas expansion, migration, temperature, circulation or choke friction;
* the shoe is the weakest point of the open hole;
* one hole and one pipe diameter along the influx.

Screening only: not a casing programme or a well-control approval.
