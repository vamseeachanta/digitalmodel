# DNV-RP-C203 S-N fatigue life as a lookup table (pilot P14, module 4)

**Answer.** Across 276,588 cells in 14 classes, allowable life never increases
with stress and seawater with CP never gives more life than air. The 17,355
remaining cells that break the proposed environment ordering all involve free corrosion (#6186).

* **#6185, continuous life at the knee.** The library keeps both rounded segments and
  uses the larger life. This removes the step in nine classes. At a fixed stress, allowable
  cycles rise by at most 0.154 % within 0.08 % of the nominal knee stress. This choice increases
  allowable life locally and is an implementation decision (assumed: DNV-RP-C203 (2011)
  Tables 2-1 and 2-2 give each segment only by cycle count, N <= 1e7 and N > 1e7 in air
  and 1e6 with CP, and do not say which governs where the rounded segments disagree).
* **#6186, B1 and B2 below 1e5 cycles: the ordering check fails, not the module.** On the
  published 2011 curves, free corrosion gives more life than CP below 98,401 cycles and more than
  air below 24,717 cycles. The module evaluates those curves correctly. DNV-RP-C203 (2011) sets
  no cap of free corrosion by the air or CP curve, so invariant 4 does not hold for B1 and B2
  there. This accounts for 17,355 cells. In 11,595 of them the module refuses the CP bin (below
  its 1e4-cycle floor), and the table holds an extrapolated curve value. Both environments are
  accepted in 5,760.

No cell breaks the SCF or thickness invariant, and no life is NaN or infinite.
Ten hand calculations agree with the table.

In this build a lookup took 481 µs and a direct cell took 4,575 µs.
Each direct cell makes three module calls, one per environment.

## What is built

* `src/digitalmodel/lookup/sn_c203.py`: the table definition. Each cell calls
  `digitalmodel.fatigue.weld_fatigue_quickcheck.weld_fatigue_quickcheck` once per environment,
  with a one-bin histogram. It repeats no S-N formula. The sweep tool (`lookup/table.py`,
  `lookup/invariants.py`) is unchanged.
* `scripts/lookup/build_sn_c203_table.py` builds all 14 tables in parallel and writes
  `summary.json` in this folder. It also writes the tables and the full violation list to
  `reports/lookup/sn_c203/`, which git ignores.
* `tests/lookup/test_sn_c203_lookup.py`: a small grid of three classes, hand calculations and
  unusual inputs. It runs in a few seconds.

## Grid and fixed inputs

| Item | Value |
|---|---|
| Curve class | B1, B2, C, C1, C2, D, E, F, F1, F3, G, W1, W2, W3 (one table each) |
| Environment | air, seawater with CP, free corrosion (three columns in every cell) |
| Nominal stress range | 1 to 1000 MPa, 10 values per decade, plus 10 boundary probes per class |
| Thickness | 3, 6, 10, 16, 20, 25, 30, 40, 50, 60, 80, 100, 150, 200 mm |
| SCF | 1, 1.25, 1.5, 2, 3, 4, 5 |
| Hot-spot stress | SCF x nominal stress range, passed to the module as the bin's stress range |
| Pass flag | the module's PASS for 2e6 cycles in one block (design life = block, allowable damage 1) |
| Refinement | a midpoint wherever a flag flips or log10 N differs by more than 0.5; at most 20,000 cells per class, 4 passes |

Table 1: Sweep definition. The base grid has 56,252 cells. The refined tables have 102 x 15 x 13
cells (B1 and B2) or 69 x 22 x 13 cells (the other 12 classes). Refinement reached the 20,000-cell
cap in every class after 1 or 2 passes. The build took 476 s with 4 workers.

The flags are `pass_<env>`, `refused_<env>` (the module refused the bin), `second_segment_<env>`
(the second segment governs at the applied stress) and `thickness_corrected` (t > 25 mm). Here `<env>` is
`air`, `cp` or `fc`.

The module has no SCF input, so the table applies the SCF to the stress range before the call.
Because life depends only on SCF x stress, the SCF axis repeats the stress axis. It is kept so
that a reader can look up a nominal stress and an SCF directly.

**Boundary probes.** For each class and each environment, the stress axis also holds four kinds
of probe:
- the knee stress;
- one part in 1e9 below the knee stress;
- the stress at 2e6 cycles (the pass edge);
- the stress at 1e4 cycles (the refusal edge).

The knee probes cover the nominal knee and the point just below it (#6185).
Their stresses come from the first segment. For F1 and W3 the second segment
gives the larger life at both probes in air and with CP. The segment flag
changes at the actual intersection.
The probes apply directly at SCF 1 and, for classes with k > 0, t ≤ 25.000 mm.

**Below 1e4 cycles** the module raises `ValueError`. Those cells take the allowable cycles of
the same library curve (`fatigue.sn_library.get_library_curve`) at the same thickness-corrected
stress (`fatigue.damage.thickness_correction`), and `refused_<env>` is set. The MCP tool gives
the same number there, with `pass_fail` `OUTSIDE_CURVE_RANGE` (cell H in Table 4).

## Invariants

1. Life does not rise with stress range (each environment).
2. Life does not rise with SCF.
3. Life does not rise with thickness. Above 25 mm, thicker is never better; at and below 25 mm
   the life is flat.
4. Free corrosion is not above CP, CP is not above air, and free corrosion is not above air, at
   the same class and inputs. This is a proposed physical check, not a rule of DNV-RP-C203. The
   published B1 and B2 curves do not satisfy it below 1e5 cycles (see #6186 below).
5. No NaN or infinite life.

The comparison tolerance is relative 1e-9.

## Findings after #6185

| Invariant | Breaks | Classes | Where |
|---|---|---|---|
| life non-increasing in stress range (air and CP) | 0 | | |
| CP not above air | 0 | | |
| free corrosion not above CP | 17,355 cells | B1 8,490, B2 8,865 | hot-spot stress from 305.8 MPa (B1) and 265.1 MPa (B2) up to 5,000 MPa; both accepted 5,760 (2,880 each), CP refused 11,595 (B1 5,610, B2 5,985) |
| free corrosion not above air | 12,840 cells | B1 6,225, B2 6,615 | hot-spot stress from 479.9 MPa (B1) and 419.9 MPa (B2) up to 5,000 MPa; both accepted 2,505 (B1 1,260, B2 1,245), air refused 10,335 (B1 4,965, B2 5,370) |
| life in SCF, life in thickness, no NaN | 0 | | |

Table 2. B1 accounts for 8,490 distinct cells and B2 for 8,865. The previous build
flagged 120 pairs with rising life and 12 cells with CP above air. The rebuilt grid has no
violations of either kind, down from 252 affected cells. The revised segment flags change the
refinement grid. This adds 210 free-corrosion ordering violations without changing the
free-corrosion curve. The counts include cells below the module's 1e4-cycle floor. There the table holds an extrapolated curve value, not a module result. Free
corrosion is refused in 9,570 of them (B1 4,605, B2 4,965), always together with the other
environment. The 12,840 cells against air are a subset of the 17,355 against CP.

The exact crossings, from the tabulated values, are as follows:
- B1: free corrosion exceeds CP above 302.69 MPa and air above 479.73 MPa.
- B2: free corrosion exceeds CP above 264.85 MPa and air above 419.76 MPa.

At each crossing N is 98,401 (CP) or 24,717 (air). Every crossing is below 1e5 cycles. Where
the module accepts both environments, the largest ratios are 1.771 (free corrosion to CP) and
1.254 (free corrosion to air).

**What DNV establishes, and what it does not.** In the 2011 edition, Sec. 2.4.4 limits the
stress range below 1e5 cycles in air to that of the B1 curve, and Sec. 2.4.5 refers back to it
for CP (pp. 18 to 19). Sec. 2.4.9 and Table 2-3 (p. 21) give free corrosion one slope for all
cycles. No clause caps free corrosion by the air or CP curve. The B1 curves in air and with CP
are already the B1 curve, so applying their own limit changes nothing: at 501.187234 MPa,
25 mm and SCF 1 the published curves give 21,677.041 cycles in free corrosion, 20,749.135 in
air and 13,091.819 with CP (cells E1 to E3). So #6186 records a failure of the proposed
ordering check. Neither a module defect nor a requirement to cap free corrosion is established.

## Spot checks by hand

Hand values use only the tabulated 2011 numbers:
- first segment: log N = log a1 - m1 log S;
- second segment: log N = log a2 - 5 log S;
- thickness correction: S x (t/25)^k for t > 25 mm;
- the nominal knee uses 1e7 cycles in air and 1e6 cycles with CP on the first segment.

For a bilinear curve, equating the two log lives gives the slope change at
`log10 S = (log a2 - log a1) / (5 - m1)`. At higher stresses the first
segment gives more life, and at lower stresses the second gives more life.
The air and CP curves share the second segment. The CP first segment lies
below the air first segment, so CP life cannot exceed air life.

The nominal knee and the intersection are at different stresses for nine
classes. For D in air, the nominal knee is 52.6421 MPa at 10,000,000 cycles.
The segments intersect at `10^((15.606 - 12.164) / 2)` = 52.6017 MPa.
There, `10^12.164 / S^3` gives 10,023,052 cycles, about 0.23 % above the
nominal count. The 0.154 % bound compares the two rules at the same stress.

| Cell | Class, env | S x SCF (MPa, rounded) | t (mm) | Applied S (MPa) | Segment | log10 N by hand | N by hand | Table |
|---|---|---|---|---|---|---|---|---|
| A | F, air | 100 x 1 | 25 | 100.000 | first (knee 41.527) | 11.855 - 3(2.00000) = 5.85500 | 716,143.4 | 716,143.4 |
| B | D, CP | 39.8107 x 1.5 | 50 | 59.7161 x 2^0.20 = 68.5958 | second (knee 83.432) | 15.606 - 5(1.83630) = 6.42451 | 2,657,747.5 | 2,657,747.5 |
| C | W3, free corrosion | 50.1187 x 1 | 100 | 50.1187 x 4^0.25 = 70.8786 | single slope | 10.493 - 3(1.85051) = 4.94146 | 87,388.6 | 87,388.6 |
| D | C, air | 19.9526 x 2 | 10 | 39.9052 | second (knee 73.114) | 16.320 - 5(1.60103) = 8.31485 | 206,466,710 | 206,466,710 |
| E1 | B1, free corrosion | 501.187 x 1 | 25 | 501.187 | single slope | 12.436 - 3(2.70000) = 4.33600 | 21,677.0 | 21,677.0 |
| E2 | B1, air | 501.187 x 1 | 25 | 501.187 | first (knee 106.967) | 15.117 - 4(2.70000) = 4.31700 | 20,749.1 | 20,749.1 |
| E3 | B1, CP | 501.187 x 1 | 25 | 501.187 | first (knee 169.531) | 14.917 - 4(2.70000) = 4.11700 | 13,091.8 | 13,091.8 |
| F | F1, air | 31.6228 x 1 | 200 | 31.6228 x 8^0.25 = 53.1830 | first (knee 36.841) | 11.699 - 3(1.72577) = 6.52168 | 3,324,164.4 | 3,324,164.4 |
| G1 | F1, CP | 36.8412 x 1 | 25 | 36.8412 | second (knee 58.389) | 14.832 - 5(1.56633) = 7.00033 | 10,007,678 | 10,007,678 |
| G2 | F1, air | 36.8412 x 1 | 25.000 | 36.8412 | second (nominal knee) | 14.832 - 5(1.56633) = 7.00033 | 10,007,678 | 10,007,678 |

Table 3. Cells E1 to E3 show free corrosion above air and CP (#6186).
G1 and G2 give equal endurance at the nominal F1 air knee (#6185).

Full inputs for replay (nominal stress range in MPa, SCF, thickness in mm): A 100.0, 1, 25;
B 39.810717, 1.5, 50; C 50.118723, 1, 100; D 19.952623, 2, 10; E1 to E3 501.187234, 1, 25;
F 31.622777, 1, 200; G1 and G2 36.84116315316318, 1, 25 (the F1 air knee); H 630.957344, 1, 25.
Rounding the stress to 36.8412 MPa gives 10,007,628 cycles in air.

## The MCP tool against the table

The MCP tool `sn_fatigue_life` is a port of `weld_fatigue_quickcheck`. It was called with the
hot-spot stress (S x SCF, from the full inputs above, SCF already applied) and the thickness of
each cell in Table 3, as one repeating bin of 2,000,000 cycles over a 1-year period, a 1-year
design life and an allowable damage of 1. One more cell, H, was called below
the floor for B1 in air at 630.957 MPa and 25.000 mm. These calls predate #6185. The recorded G2
result of 10,000,000 cycles differs from the rebuilt table by 0.0768 %.
Current parity at the knee is not established (#6490).
- At E1 to E3 and C, both the recorded tool result and the current Python module warn
  that the low-cycle cap below 1e5 cycles is not applied. At E1 the Python module
  also warns that the free-corrosion curve crosses the air and CP curves.
- At H, the tool gives 8,260.3795 extrapolated cycles with `OUTSIDE_CURVE_RANGE`. The Python
  module refuses that bin, and the table holds the same 8,260.3795 with `refused_air` set. A
  detail at H needs a low-cycle fatigue assessment; the S-N screen does not cover it.

Screening result. Verify with a qualified engineer before use.

## How to read the table

* Build: `python scripts/lookup/build_sn_c203_table.py`. Then load one class:
  `read_csv("reports/lookup/sn_c203/sn_c203_F.csv")`.
* Query: `sn_c203.sn_lookup(tables, "F", "seawater_cp", stress_range, thickness_mm, scf)`
  interpolates log10 N, and returns the allowable cycles and two warnings:
  - `trusted` is False when the point is outside the grid, or when its cell spans a pass,
    refusal, knee or thickness edge. Then call `sn_c203.sn_cell` directly.
  - `refused` is True when the module refuses that bin.
  - A NaN, infinite, zero or negative input raises `ValueError`. A life that is not finite (a
    damaged table) is never trusted and never a PASS.
* Of 600 random checks against direct calls, 489 were trusted.
  For those, absolute error in log10 N was 0.0049 (median), 0.0198 (99th percentile)
  and 0.0259 (maximum), equivalent to at most 6.15 % in N.
  `--classes` restricts the build and benchmark to the named classes.
* `summary.json` holds, for each class: the axis sizes, the boundary probes, the knee steps,
  the counts of each invariant break and their regions.

## Sources

| Value | Source 1 | Source 2 | Status |
|---|---|---|---|
| All m, log a1, log a2 and k values of Tables 2-1, 2-2 and 2-3; knee at 1e7 (air) and 1e6 (CP); t_ref 25 mm; t = t_ref for t < t_ref; the low-cycle note of Sec. 2.4.4 | DNV-RP-C203 (October 2011), DNV's PDF at rules.dnv.com, pages 17 to 21 | none for most values | **assumed** (one source) |
| B1 in air: log a1 15.117, m1 4.0 | as above | SINTEF SIMA 5.0 manual, S-N curve page | confirmed |
| t_ref 25 mm for welded connections other than tubular joints | as above | SDC Verifier help for DNV-RP-C203 (2016 edition) | confirmed |

Table 5: Source check. The values in `fatigue.c203_sn_tables` equal the 2011 PDF in every class.
No second public source was found for the full class tables. DNV's page lists a later edition
(2024-10, amended 2025-10) behind a subscription, and it was not checked. Only values are used
here, not text of the standard.

### Independent check of the knee calculation

[DNV QATS](https://github.com/dnvgl/qats/blob/2a5862813cb1660aeb2c7dbb2db1ee0b567fc5d2/qats/fatigue/sn.py)
corroborates the power law, thickness factor and nominal knee formula. QATS derives
the second intercept from the transition count. Here both tabulated intercepts are retained.
The slopes, log intercepts and transition counts for all 28 bilinear curves agree with
[sncurves](https://github.com/iamlikeme/sncurves/blob/17e91919541d8d1be23f1286a41609ffa53d8b19/sncurves.py).
Those implementations refer to other editions. Independent confirmation against
the October 2011 text is not established in this review.

## Continual improvement

Track the F1 air knee in the parity checks when the MCP port adopts the
continuous curve (#6490). Keep the exact stress in the replay inputs.
