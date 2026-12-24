# Towline load and required bollard pull as lookup tables (P14 module 23)

**Answer.** Seven tables hold 694,042 cells in all. No cell breaks any of the 109 declared
invariants. More tow speed, wind, current, area, drag coefficient, Hs, R or beam never lowers the
towline load. The required bollard pull is never below the towline load divided by the stated
efficiency, and it equals that value in every cell. All 63 unusual-input probes behave as
expected. This work filed three issues, none from a table cell. Two are fixed on main, and one is
open:

* #6399 (fixed on main by #6555): booleans were read as 1 by `required_bollard_pull`,
  `towline_load`, `check_bollard_pull`, `check_towing_gear` and `drift_force.Flow`. Nine probes
  found it, and all nine now see a refusal.
* #6400 (fixed on main by #6556): `required_bollard_pull` raised `OverflowError`, or returned an
  infinite pull, for finite inputs that overflow. Five probes found it, and all five now see a
  `ValueError`.
* #6401 (open): the module's air density of 1.22 kg/m3 is below the 1.222 kg/m3 in the
  DNV-OS-C301 clause it cites, and below the same value in 46 CFR 174.055. Every wind force is
  0.16 % low (1 - 1.22 / 1.222 = 0.164 %).

The Deckhand tool `bollard_pull_required` matches the module at all 16 cells checked, with a
largest relative difference of 1.6e-16. The tool `towline_load` matches `check_towing_gear` at all
16 cells, and its pass/fail verdict agrees at all 12 cells where it gives one. At the other 2 it
withholds the verdict because a unit check warns, which is how the tool is designed. The tool's
gravity fault, aceengineer-website #511, is closed as fixed. Seven hand calculations
(26 values) agree with the module to 3e-10 relative or better.

## How to read the tables

* **Towline load** is the static tow force that the towline carries: head wind on the exposed
  frontal area, plus head current on the submerged frontal (bow) area, plus the zero-speed wave
  drift. **Required bollard pull** is that load divided by the tug efficiency (DNV-RP-H103 2011,
  7.2.6.3). All forces are in tonnes-force (9.80665 kN).
* **Tow speed.** The module's transit case (`tug.jackup_wet_tow._pull`) adds the tow speed to
  the head wind speed and to the head current speed. The wave drift stays at its zero-speed
  value. DNV-RP-H103 7.2.6.5 says the drift rises linearly with tow speed, so under way the drift
  column is a lower value.
* **For an accurate value, use the unit tables.** The load is exactly linear in the wind area A,
  Cs, Ch, the bow area, Cd and the beam B, so

      towline load = w(V_tow, V_wind) A Cs Ch + c(V_tow, V_current) A_bow Cd + d(Hs, R) B
      required BP  = towline load / efficiency

  where `w` and `c` come from `speed_unit` and `d` from `drift_unit`. Look them up with
  `digitalmodel.lookup.towline.lookup_towline(table, tow_speed_m_s=..., ...)`.
  `scripts/lookup/build_towline_table.py:compose` does exactly that. Over 2,000 random points
  (seed 223), this gives the required pull to a median error of 0.048 %, a 99th percentile of
  0.26 % and a largest error of 1.3 %. The ranges were tow 0-3 m/s, wind 0-40 m/s, current
  0-2 m/s, Hs 0-8 m, efficiency 0.4-1, R 0.4-1, and areas, coefficients and beam in their
  ordinary ranges. In the last rebuild, on a shared machine under load, one composed lookup took
  about 65 µs, against about 53 µs for a direct call. Both times depend on the machine and its load.
* **The 11-axis `pull` table** holds every input at once, so it carries the invariants over the
  joint range. It is a review table, not an interpolation table. Its speed, Hs and efficiency axes
  have only 3 to 6 nodes, and its quadratic terms then interpolate to a median error of 14 % (99th
  percentile 59 %) over the same points. A lookup in it is also slow (about 11 ms in the last
  rebuild), because one point has 2,048 cell corners. Along the linear axes, and at the nonlinear nodes, it is exact.
* **Towline strength.** `gear` gives the DNV-ST-N001 minimum towline MBL and bridle-leg ULC
  (benign and other areas), and the class rules' required MBL (DNV 2020, DNV 2010, ABS 2014) with
  the module's dynamic factor, against the tug's continuous bollard pull. `gear_check` holds the
  pass/fail verdicts of one certified capacity against that pull.
* **Lateral area.** `required_bollard_pull` is a head-on screen and has no lateral area. The vector
  function `marine_operations.towing.drift_force` takes one area normal to the flow, so
  `drift_beam` gives beam wind and beam current on lateral areas while under way. Its towline load
  is the force against the direction of tow, and its side force is the beam load. The module keeps
  the given area for any relative-flow direction.

## What is built

* `src/digitalmodel/lookup/towline.py` builds the tables, declares the invariants and holds the
  unusual-input probes (`run_probes`, `KNOWN_CAUSES`). Each cell calls the module code and repeats
  no formula for the tabulated values:
  * `pull`: `tug.jackup_wet_tow._pull`, which calls `tug.bollard_pull.required_bollard_pull`, and
    `marine_operations.towing.check_bollard_pull` as a second route to the required pull;
  * `speed_unit`, `drift_unit`: the same calls with unit areas, coefficients and beam;
  * `gear`, `gear_check`: `marine_operations.towing.check_towing_gear` and `tug.towline.towline_load`;
  * `drift_head`, `drift_beam`: `marine_operations.towing.drift_force`. `drift_head` also calls
    `required_bollard_pull` at the same relative speeds as a cross-check.
* `scripts/lookup/build_towline_table.py` builds the tables and writes `summary.json` in this
  folder. The tables (CSV 94.6 MB in all, of which `pull` is 71.9 MB; Parquet 1.8 MB) go to
  `reports/lookup/towline/`, which git ignores, together with the violation list.
* `tests/lookup/test_towline_lookup.py` covers the small grids, the hand checks, the Deckhand cells,
  the probes, a check that the invariants can fail, and a rebuild of the six smaller tables against
  `summary.json`.
* `tests/lookup/data/towline_deckhand_cells.json` holds 32 tool outputs from the local MCP server at
  the live commit c6f946f. One case of each tool was also called on the public endpoint, and it
  gave the same values.

The sweep tool (`digitalmodel.lookup.table`, `digitalmodel.lookup.invariants`) is unchanged.

## Grid

| Table | Axes and ranges | Base grid | Refined |
|---|---|---|---|
| `pull` | tow speed 0-5 m/s; wind 0-100 m/s; current 0-10 m/s; Hs 0-30 m; efficiency 0.05-1; R 0-1; wind area 0-50,000 m2; Cs 0-5; bow area 0-20,000 m2; Cd 0-5; beam 0.1-500 m | 5 x 6 x 6 x 5 x 4 x 3 x 2^5 = 345,600 | Hs 6 nodes: 414,720 (1 pass, capped at 480,000) |
| `speed_unit` | tow speed 0-5; wind 0-100; current 0-10 m/s | 11 x 15 x 14 = 2,310 | 41 x 53 x 55 = 119,515 (3 passes, capped at 120,000) |
| `drift_unit` | Hs 0-30 m; R 0-1 | 17 x 11 = 187 | 145 x 137 = 19,865 (4 passes, capped at 20,000) |
| `gear` | bollard pull 0.1-1,000 t; dynamic factor 1-5 | 167 x 6 = 1,002 | 467 x 6 = 2,802 (5 passes, not capped) |
| `gear_check` | bollard pull 0.1-1,000 t; capacity 0.1-10,000 t | 8 x 6 = 48 | 268 x 223 = 59,764 (6 passes, capped at 60,000) |
| `drift_head` | tow speed 0-5; current 0-10; wind 0-100 m/s; water and air areas and Cd | 6 x 6 x 6 x 2^4 = 3,456 | 13 x 14 x 13 x 2^4 = 37,856 (2 passes, capped) |
| `drift_beam` | as `drift_head`, flows from the beam | 3,456 | 10 x 13 x 19 x 2^4 = 39,520 (3 passes, capped) |

Table 1: Sweep definition. In the last rebuild, on a shared machine under load, the refined
tables took about 97 s to build and the base grids about 26 s.

* **Ranges.** The module requires only non-negative speeds, areas, coefficients and Hs, an
  efficiency in (0, 1], R in [0, 1] and a positive beam. The cell functions and `lookup_towline`
  accept Python and NumPy integers and floats (for example `numpy.int32`) and 0-d arrays. They
  refuse Python and NumPy booleans, `None`, text, complex numbers, NaN and infinity with a
  `ValueError` that names the input (`digitalmodel.tug._inputs._finite`). The axes run to the input limits of the
  Deckhand tool, so the two can be compared. Tow speed has no stated limit: 5 m/s (9.7 kn) is
  assumed.
* **Linear axes.** Areas, Cs, Cd and beam have only their end nodes, because multilinear
  interpolation is exact along them. The height coefficient Ch of the single wind part is held at
  1.0, since it enters only as the product A Cs Ch.
* **Refinement.** Midpoints are added where a per-unit column changes by more than its tolerance:
  0.005 tf/m2 for unit wind, 0.05 tf/m2 for unit current, 0.5 tf/m for unit drift and 0.1 for
  1/efficiency in `pull`. In `speed_unit` the tolerances are 0.0005 and 0.005 tf/m2, and in
  `drift_unit` 0.05 tf/m. These columns do not depend on the linear axes, so no node is spent on
  those. In `gear` a midpoint (geometric) is added where a rule factor changes by more than 0.005,
  and in `gear_check` where a pass/fail flag flips. In the drift tables it is added where the
  per-unit drag changes by more than 2 % of its largest value. In `pull`, the first pass reaches the
  cap. That is why the unit tables exist.
* **Breakpoints.** Bollard pull nodes include 40, 90 and 100 t and the 200 kN and 1,000 kN points
  (20.394 and 101.972 t). On either side of each breakpoint (bp and bp (1 - 1e-9)), every rule
  factor is continuous to 2e-9.

## Invariants (every cell)

`pull` (34): no NaN; the towline load and the required pull do not fall as any of the 10 load
inputs rises; the towline load does not change with efficiency; the required pull does not rise
with efficiency; required pull >= towline load / efficiency; required pull >= towline load; the
DNV-ST-N001 route (`check_bollard_pull`) gives the same required pull; towline load = wind +
current + drift; every component >= 0; wind = unit wind x A Cs Ch, current = unit current x A Cd
and drift = unit drift x B, each to 1e-11; the efficiency factor = 1 / efficiency; no wind,
current or waves gives no load.

`speed_unit` (10) and `drift_unit` (4): no NaN; each unit load does not fall as its speeds, Hs or
R rise; wind does not depend on current, nor current on wind; still air and still water give no
load; drift / (R Hs)^2 is one constant (0.128125 tf/m3, that is rho_w / 8 in t/m3).

`gear` (19): no NaN; every required MBL and leg ULC does not fall as the bollard pull rises, and
the class MBLs do not fall as the dynamic factor rises; the N001, DNV 2020 and DNV 2010 factors do
not rise with the bollard pull; the N001 factor lies in [2, 3]; benign MBL = 2 BP <= other MBL;
leg ULC = MBL + min(25 % MBL, 40 t); class MBL >= 2 x design load; design load = BP x dynamic
factor.

`gear_check` (7): a stronger line or leg never turns a pass into a fail; a stronger tug never
turns a fail into a pass; the required MBL does not fall with BP; the verdict equals utilisation
<= 1; a bridle pass implies a towline pass.

`drift_head` (18) and `drift_beam` (17): no NaN; the towline load and the resultant do not fall
as any speed, area or Cd rises; towline load >= 0. For head flow: no side force, and
`drift_force` equals `required_bollard_pull` (wind + current) at the same relative speeds, to
1e-12. For beam flow: no tow speed means no towline load.

## Hand checks

Values are from the formulas, worked independently of the module (`summary.json`, `hand_checks`).
The module constants are rho_a = 1.22 kg/m3, rho_w = 1025 kg/m3 and g = 9.80665 m/s2.

* **H1, stationary barge.** Wind 36 m/s, current 1 m/s, Hs 5 m, R 0.67, efficiency 0.8,
  A = 2,000 m2, Cs 1.2, Ch 1, bow area 800 m2, Cd 1.0, B 40 m.
  Wind 0.5 x 1.22 x 36^2 x 2,000 x 1.2 = 1,897.34 kN = 193.4752 tf.
  Current 0.5 x 1,025 x 1^2 x 800 x 1.0 = 410.0 kN = 41.8084 tf.
  Drift 1.025 x 40 x (0.67 x 5)^2 / 8 = 57.5153 tf.
  Towline load 292.7989 tf. Required pull 292.7989 / 0.8 = 365.9987 tf. This is the live Deckhand
  call, and the tool gave the same values.
* **H2, under way at 2 m/s.** Wind 10 + 2 = 12 m/s on 800 m2 x Cs 1.1: 0.61 x 144 x 880 =
  77.299 kN = 7.88232 tf. Current 0.5 + 2 = 2.5 m/s on 400 m2 x Cd 1.2: 512.5 x 6.25 x 480 =
  1,537.5 kN = 156.7814 tf. Drift, B 25 m, R 0.45, Hs 5 m: 1.025 x 25 x 2.25^2 / 8 = 16.2158 tf.
  Towline load 180.8795 tf. With efficiency 0.4, the required pull is 452.1988 tf.
* **H3, gear for a 70 t tug.** N001 factor (220 - 70) / 60 = 2.5, MBL 175 t, leg
  175 + min(43.75, 40) = 215 t, benign 140 t. DNV 2020: Tb = 686.47 kN, K = 2.625 - 686.47 / 1600
  = 2.19596, MBL 153.7171 t. DNV 2010: 3.64 - 0.8 x 70 / 50 = 2.52, MBL 176.4 t. ABS: 140 t.
* **H4, gear for a 40 t tug, dynamic factor 1.5.** N001 3.0 x 40 = 120 t, leg 120 + 30 = 150 t.
  DNV 2010 3.0 x 60 = 180 t. ABS 2 x 60 = 120 t.
* **H5, beam wind under way.** Tow 2 m/s, beam wind 25 m/s, lateral air area 3,000 m2, Cd 1.0.
  Relative speed sqrt(2^2 + 25^2) = 25.0799 m/s, and 0.5 x 1.22 x 3,000 = 1,830 N s2/m2.
  Towline load 1,830 x 25.0799 x 2 = 91,792 N. Side force 1,830 x 25.0799 x 25 = 1,147,404 N.
  Resultant 1,830 x 25.0799^2 = 1,151,070 N.
* **H6, drift per metre of beam.** Hs 4 m, R 0.88: 1.025 x (3.52)^2 / 8 = 1.58752 tf/m.
* **H7, unit loads at 1 m/s tow speed.** Wind 20 + 1 = 21 m/s: 0.61 x 441 / 9,806.65 =
  0.0274314 tf/m2. Current 1 + 1 = 2 m/s: 512.5 x 4 / 9,806.65 = 0.209042 tf/m2.

## Unusual inputs (probes)

63 probes call the module functions directly, outside the tables (`summary.json`, `probes`). NaN,
inf and negative values of every scalar input of `required_bollard_pull` are refused, as are an
efficiency of 0 or 1 + 1e-12, R = 1 + 1e-12, beam 0, a NaN Cs, NaN gravity, an LR society and a
dynamic factor below 1. NumPy integers give the float result. All 63 probes behave as expected.
On this work's base, 14 did not, and those findings became two issues that main has since fixed:

* booleans read as 1, #6399, fixed by #6555: `tug_efficiency`, `reflection_coefficient` and
  `hs_m` = True, `numpy.bool_(True)` efficiency, `WindPart(True, True, True)`,
  `towline_load(True)`, `check_bollard_pull(efficiency=True)`,
  `TowEquipment(continuous_bp_n=True)` and `Flow(area_m2=True)`. All nine are now refused;
* overflow, #6400, fixed by #6556: wind 1e200 and Hs 1e200 (which raised `OverflowError`), NumPy
  wind 1e200, beam 1e308 with Hs 30, and a wind part of 1e308 m2 (which gave infinite results).
  All five are now refused with a `ValueError`.

The test asserts that every probe behaves as expected. The cell wrappers of this module also
refuse `numpy.bool_` in every input, which the test checks for each input of each cell.

## Sources

All sources were opened in this work. Values that cannot be confirmed from two sources are marked
assumed.

| Value | Module | Sources | Status |
|---|---|---|---|
| Wind force 0.5 rho Cs Ch V^2 A | as cited | DNV-OS-C301 (April 2011) Ch.2 Sec.1 B101, p. 12 (rules.dnv.com PDF); 46 CFR 174.055(b) (eCFR) | confirmed |
| Air density | 1.22 kg/m3 | 1.222 kg/m3 in both of the above (46 CFR: 0.0623 kgf s2/m4 x 9.80665 = 0.5 rho) | differs, #6401 |
| Wave drift 1/8 rho_w g R^2 Hs^2 B; Table 7-1 R values (1.00, 0.97, 0.88, 0.67, 0.55, 0.45); rho_w 1025 kg/m3 | as cited | DNV-RP-H103 April 2011 7.2.6.4, p. 108, and February 2014 7.2.6.4, p. 114 (rules.dnv.com PDFs) | confirmed in two editions from one publisher; no independent second source |
| Efficiency multiplies the continuous bollard pull | required = load / efficiency | DNV-RP-H103 2011 and 2014, 7.2.6.3 | as the row above |
| Drift rises with tow speed, F(U) = F(0) + B11 U | not applied (zero-speed drift) | DNV-RP-H103 2011 7.2.6.5 | noted, not an error: the module states it |
| Tow speed added to wind and current | `_pull` | DNV-ST-N001 11.12.2.8 as cited by the module; no public text | assumed |
| N001 towline factors 3.0, (220 - BP)/60, 2.0; benign 2.0; leg + min(25 %, 40 t) | as cited | no public official text of DNV-ST-N001 (2023) or Noble Denton 0030/ND found | assumed |
| Class factors DNVGL-RU-SHIP 2020 [3.6.3], DNV 2010 D104 Table D1, ABS 2014 5-11-1/9.3 | as cited | not re-checked here | assumed |
| Cs 0.5-1.5 and Ch 1.0-1.80 as ordinary values | not limited | 46 CFR 174.055 Tables (a) and (b) | one source; axes use the tool limits |
| Tow speed range 0-5 m/s | none stated | none | assumed |
