# Towline load and required bollard pull as lookup tables (P14 module 23)

**Use the unit tables for screening.** Across 2,000 sampled points the median error in
required pull was 0.048 % and the maximum was 1.26 %. The full 11-axis table had a median
error of 13.66 %. Use the direct calculation to resolve a decision near a limit.
Screening result. Verify with a qualified engineer before use.

The seven tables hold 694,042 cells. No cell breaks any of the 109 declared invariants.
Increasing tow speed, wind, current, area, drag coefficient, Hs, R or beam never lowers
the towline load. Required pull equals towline load divided by efficiency at each node.
All 63 unusual-input probes behave as expected. Main has resolved the three issues found
during the original sweep.

* #6399 (fixed on main by #6555) covered booleans read as 1 by `required_bollard_pull`,
  `towline_load`, `check_bollard_pull`, `check_towing_gear` and `drift_force.Flow`. Nine probes
  found it, and all nine now see a refusal.
* #6400 (fixed on main by #6556) arose when `required_bollard_pull` raised `OverflowError`, or returned an
  infinite pull, for finite inputs that overflow. Five probes found it, and all five now see a
  `ValueError`.
* #6401 (fixed on main by #6558) raised the air density from 1.220 to 1.222 kg/m3.
  Wind force increases by 1.222 / 1.220 - 1 = 0.164 %.

The 16 recorded `bollard_pull_required` cases use the earlier density. The largest relative
difference in required pull is 0.164 %. The tests account for the change in wind force
and its contribution to total load and required pull. The summary retains the raw comparison.
All 16 recorded `towline_load` cases agree with the module on the gear minima. Of those,
two had no selected capacity and two had a unit warning that withheld the verdict.
All 12 reported verdicts agree. Seven hand calculations (26 values) agree with the module
to 3e-10 relative or better.

## How to read the tables

* **Towline load** is the sum of head wind on the exposed
  frontal area, plus head current on the submerged frontal (bow) area, plus the zero-speed wave
  drift. **Required bollard pull** is that load divided by the tug efficiency (DNV-RP-H103 2011,
  7.2.6.3). The pull table uses tonnes-force (9.80665 kN per tf). The vector tables use N.
* **Tow speed.** The module's transit case (`tug.jackup_wet_tow._pull`) adds the tow speed to
  the head wind speed and to the head current speed. The wave drift stays at its zero-speed
  value. This approximation omits the speed correction attributed to DNV-RP-H103 7.2.6.5
  and can understate the load under way.
* **For an accurate value, use the unit tables.** The load is exactly linear in the wind area A,
  Cs, Ch, the bow area, Cd and the beam B, so

      towline load = w(V_tow, V_wind) A Cs Ch + c(V_tow, V_current) A_bow Cd + d(Hs, R) B
      required BP  = towline load / efficiency

  where `w` and `c` come from `speed_unit` and `d` from `drift_unit`. Look them up with
  `digitalmodel.lookup.towline.lookup_towline(table, tow_speed_m_s=..., ...)`.
  `scripts/lookup/build_towline_table.py:compose` does exactly that. Over 2,000 random points
  (seed 223), this gives the required pull to a median error of 0.048 %, a 99th percentile of
  0.26 % and a largest error of 1.26 %. The ranges were tow 0-3 m/s, wind 0-40 m/s, current
  0-2 m/s, Hs 0-8 m, efficiency 0.4-1, R 0.4-1, wind area 100-10,000 m2, bow area
  50-5,000 m2, Cs and Cd 0.5-1.5, Ch 1 and beam 10-150 m. The sample maximum
  does not bound the error elsewhere. See `accuracy.lookup_us` in `summary.json` for
  measured times per call. The median averages the middle two errors and the 99th
  percentile uses the nearest rank (1,980 of 2,000).
* **The 11-axis `pull` table** holds every input at once, so it carries the invariants over the
  joint range. Use this table to review the grid. Its speed, Hs, reflection and efficiency axes
  have only 3 to 6 nodes. Interpolation gave a median error of 13.66 % (99th
  percentile 59 %, maximum 135 %) over the same points. Interpolation visits 2,048 corners.
  It is exact along the linear axes when the other inputs are at nodes.
* **Towline strength.** `gear` gives the DNV-ST-N001 minimum towline MBL and bridle-leg ULC
  (benign and other areas), and the class rules' required MBL (DNV 2020, DNV 2010, ABS 2014) with
  the module's dynamic factor, against the tug's continuous bollard pull. `gear_check` holds the
  pass/fail verdicts of one certified capacity against that pull. Read verdicts from
  `result.flags`. If `result.trusted` is false, use the direct calculation. A flag
  boundary means the surrounding nodes disagree.
* **Lateral area.** `required_bollard_pull` is a head-on screen and has no lateral area. The vector
  function `marine_operations.towing.drift_force` takes one area normal to the flow, so
  `drift_beam` gives beam wind and beam current on lateral areas while under way. Its towline load
  is the force against the direction of tow, and its side force is the beam load. The module keeps
  the given area for any relative-flow direction.

## What is built

* `src/digitalmodel/lookup/towline.py` builds the tables, declares the invariants and holds the
  unusual-input probes (`run_probes`, `KNOWN_CAUSES`). Each cell calls the module code and repeats
  no formula for the tabulated values. The following calls supply each table.
  * `pull`: `tug.jackup_wet_tow._pull`, which calls `tug.bollard_pull.required_bollard_pull`, and
    `marine_operations.towing.check_bollard_pull` as a second route to the required pull.
  * `speed_unit`, `drift_unit`: the same calls with unit areas, coefficients and beam.
  * `gear`, `gear_check`: `marine_operations.towing.check_towing_gear` and `tug.towline.towline_load`.
  * `drift_head`, `drift_beam`: `marine_operations.towing.drift_force`. `drift_head` also calls
    `required_bollard_pull` at the same relative speeds as a cross-check.
* `scripts/lookup/build_towline_table.py` builds the tables and writes `summary.json` in this
  folder. The tables (CSV 94.7 MB in all, including 72.0 MB for `pull`, and Parquet 1.8 MB) go to
  `reports/lookup/towline/`, which git ignores, together with the violation list.
* `tests/lookup/test_towline_lookup.py` covers the small grids, the hand checks, the Deckhand cells,
  the probes, a check that the invariants can fail, and a rebuild of the six smaller tables against
  `summary.json`.
* `tests/lookup/data/towline_deckhand_cells.json` holds 32 tool outputs from the local MCP server at
  commit c6f946f on 23 December 2026. One case of each tool was also called on the public endpoint, and it
  gave the same values.

Rebuild from the repository root with `python scripts/lookup/build_towline_table.py`.
The independent check evaluated every output at the saved grid coordinates, using linear
interpolation between the rule breakpoints for the class factors. All 5,343,496 values
agreed within 2e-12 relative or 1e-13 absolute. SciPy regular-grid interpolation on the
same 2,000 points reproduced both error distributions.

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

Table 1. Base and refined grids. The script records the build times in
`summary.json` under `build_seconds`.

* **Ranges.** Speeds, areas, coefficients and Hs are nonnegative. Efficiency is in (0, 1]
  and R in [0, 1]. Beam, tug rating and selected capacity are positive. The dynamic
  factor is at least 1. Cells, custom grid nodes and lookups accept Python and NumPy
  integer and floating-point scalars and 0-d numeric arrays. They reject booleans,
  durations, `None`, text, complex numbers and non-finite values. The assumed upper
  grid speed for towing is 5 m/s (9.7 kn). A physically valid point outside a table
  returns an untrusted edge value. `compose` refuses such a lookup.
* **Linear axes.** Areas, Cs, Cd and beam have only their end nodes, because multilinear
  interpolation is exact along them. The height coefficient Ch of the single wind part is held at
  1.0, since it enters only as the product A Cs Ch.
* **Refinement.** Midpoints are added where a per-unit column changes by more than its tolerance:
  0.005 tf/m2 for unit wind, 0.05 tf/m2 for unit current, 0.5 tf/m for unit drift and 0.1 for
  1/efficiency in `pull`. In `speed_unit` the tolerances are 0.0005 and 0.005 tf/m2, and in
  `drift_unit` 0.05 tf/m. These columns do not depend on the linear axes, so no node is spent on
  those. In `gear` a midpoint (geometric) is added where a rule factor changes by more than 0.005,
  and in `gear_check` where a pass/fail flag flips. In the drift tables it is added where the
  per-unit drag changes by more than 2 % of the maximum head-flow value. In `pull`, the
  first pass exhausts the available space for another grid plane.
* **Breakpoints.** Bollard pull nodes include 40, 90 and 100 t and the 200 kN and 1,000 kN points
  (20.394 and 101.972 t). Between each breakpoint bp and bp (1 - 1e-9), every rule
  factor changes by less than 2e-9.

## Invariants

Each table checks its principal outputs for non-finite values. The following counts
include those checks. The exact comparison counts are in `summary.json`.

* **Pull (34).** Load and required pull never fall with increasing load inputs.
  Efficiency leaves load unchanged and cannot increase required pull. Required pull
  is at least the load and at least load / efficiency. Both calculation routes agree.
  Wind, current and wave drift are nonnegative, sum to the load and agree with the
  scaled unit loads to 1e-11. The efficiency factor is 1 / efficiency. With no tow
  speed, wind, current or waves the load is zero.
* **Speed unit (10) and drift unit (4).** Each load is nondecreasing in its speeds,
  Hs or R. Wind is independent of current and vice versa. Still air and still water
  at rest give zero load. Drift per metre equals 0.128125 tf/m3 times (R Hs)²,
  including at R Hs = 0.
* **Gear (19).** Required MBL and leg ULC never fall with bollard pull. Class MBLs
  never fall with dynamic factor. N001 and both DNV class factors never rise with
  bollard pull. The N001 factor is in [2, 3]. Benign MBL = 2 BP ≤ other MBL.
  Leg ULC = MBL + min(25 % MBL, 40 t). Class MBL ≥ 2 × design load, where
  design load = BP × dynamic factor.
* **Gear check (7).** Increasing capacity cannot turn a pass into a fail. Increasing
  bollard pull cannot turn a towline fail into a pass or lower required MBL.
  The towline passes at utilisation ≤ 1 with a 1e-9 relative rounding tolerance.
  A bridle pass implies a towline pass.
* **Head drift (18) and beam drift (17).** Towline load is nonnegative. It and the
  resultant never fall with increasing speed, area or Cd. Head flow gives no side
  force and agrees with the tug module at the same relative speeds to 1e-12.
  Beam flow gives no towline load at zero tow speed.

## Hand checks

Values are from the formulas, worked independently of the module (`summary.json`, `hand_checks`).
The module constants are rho_a = 1.222 kg/m3, rho_w = 1025 kg/m3 and g = 9.80665 m/s2.

* **H1, stationary barge.** Wind 36 m/s, current 1 m/s, Hs 5 m, R 0.67, efficiency 0.8,
  A = 2,000 m2, Cs 1.2, Ch 1, bow area 800 m2, Cd 1.0, B 40 m.
  Wind 0.5 x 1.222 x 36^2 x 2,000 x 1.2 = 1,900.45 kN = 193.7924 tf.
  Current 0.5 x 1,025 x 1^2 x 800 x 1.0 = 410.0 kN = 41.8084 tf.
  Drift 1.025 x 40 x (0.67 x 5)^2 / 8 = 57.5153 tf.
  Towline load 293.1161 tf. Required pull 293.1161 / 0.8 = 366.3951 tf.
  The recorded tool result at 1.220 kg/m3 was 365.9987 tf.
* **H2, under way at 2 m/s.** Wind 10 + 2 = 12 m/s on 800 m2 x Cs 1.1: 0.611 x 144 x 880 =
  77.426 kN = 7.89525 tf. Current 0.5 + 2 = 2.5 m/s on 400 m2 x Cd 1.2: 512.5 x 6.25 x 480 =
  1,537.5 kN = 156.7814 tf. Drift, B 25 m, R 0.45, Hs 5 m: 1.025 x 25 x 2.25^2 / 8 = 16.2158 tf.
  Towline load 180.8924 tf. With efficiency 0.4, the required pull is 452.2311 tf.
* **H3, gear for a 70 t tug.** N001 factor (220 - 70) / 60 = 2.5, MBL 175 t, leg
  175 + min(43.75, 40) = 215 t, benign 140 t. DNV 2020: Tb = 686.47 kN, K = 2.625 - 686.47 / 1600
  = 2.19596, MBL 153.7171 t. DNV 2010: 3.64 - 0.8 x 70 / 50 = 2.52, MBL 176.4 t. ABS: 140 t.
* **H4, gear for a 40 t tug, dynamic factor 1.5.** N001 3.0 x 40 = 120 t, leg 120 + 30 = 150 t.
  DNV 2010 3.0 x 60 = 180 t. ABS 2 x 60 = 120 t.
* **H5, beam wind under way.** Tow 2 m/s, beam wind 25 m/s, lateral air area 3,000 m2, Cd 1.0.
  Relative speed sqrt(2^2 + 25^2) = 25.0799 m/s, and 0.5 x 1.222 x 3,000 = 1,833 N s2/m2.
  Towline load 1,833 x 25.0799 x 2 = 91,943 N. Side force 1,833 x 25.0799 x 25 = 1,149,285 N.
  Resultant 1,833 x 25.0799^2 = 1,152,957 N.
* **H6, drift per metre of beam.** Hs 4 m, R 0.88: 1.025 x (3.52)^2 / 8 = 1.58752 tf/m.
* **H7, unit loads at 1 m/s tow speed.** Wind 20 + 1 = 21 m/s: 0.611 x 441 / 9,806.65 =
  0.0274764 tf/m2. Current 1 + 1 = 2 m/s: 512.5 x 4 / 9,806.65 = 0.209042 tf/m2.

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

The second read checked the wind equation and coefficient ranges against a
[published copy of 46 CFR 174.055](https://github.com/lexifina/united-states-cfr-law/blob/HEAD/title-46/part-0174/sec-0055.md).
The calculations use SI inputs and 9,806.65 N per tonne-force. Recalculation checks
the arithmetic. Independent confirmation of the DNV and ABS provisions is not
established because the cited publications were unavailable during this review.

| Quantity | Basis | Evidence |
|---|---|---|
| Wind force | 0.5 rho Cs Ch V² A | 46 CFR 174.055(b) agrees with the form attributed to DNV-OS-C301 (April 2011) Ch.2 Sec.1 B101, p. 12 |
| Air density | 1.222 kg/m3 | 2 x 0.0623 x 9.80665 = 1.22191 kg/m3 from the CFR coefficient |
| Cs and Ch | 0.5-1.5 and 1.00-1.80 | 46 CFR 174.055 tables (a) and (b). The grid extends beyond these examples |
| Wave drift and reflection | rho_w g (R Hs)² B / 8, rho_w 1025 kg/m3, R values 1.00, 0.97, 0.88, 0.67, 0.55, 0.45 | Original review cites DNV-RP-H103 April 2011 p. 108 and February 2014 p. 114, 7.2.6.4 and Table 7-1. No independent second source |
| Efficiency | required pull = load / efficiency | Same editions of DNV-RP-H103, 7.2.6.3 |
| Drift under way | zero-speed drift omits the speed-dependent term | DNV-RP-H103 2011, 7.2.6.5. Low-speed approximation |
| Tow speed | 0-5 m/s added to head wind and current | Assumed transit convention in `_pull`, which cites DNV-ST-N001 11.12.2.8 |
| Towline and bridle | 3.0, (220 - BP)/60, 2.0, benign 2.0, leg addition min(25 %, 40 t) | The [edition record](../../../src/digitalmodel/citations/edition_evidence.yaml) checks Noble Denton 0030/ND Rev 6.1 (2016), Table 13-1 and 13.2.4. DNV-ST-N001 (December 2023) Table 11-18 and 11.13.3.5 remain assumed |
| Class factors | DNVGL-RU-SHIP 2020 Pt.5 Ch.10 Sec.11 [3.6.3], DNV 2010 Pt.5 Ch.7 Sec.2 D104 Table D1, ABS 2014 5-11-1/9.3 | Assumed as implemented in `tug.towline` |

Table 2. Formula sources and limits of confirmation.
