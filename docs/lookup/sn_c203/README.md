# DNV-RP-C203 S-N fatigue life as a lookup table (pilot P14, module 4)

**Answer.** The table has 276,588 cells: 14 curve classes, each with the air, seawater-with-CP and
free-corrosion results. The invariant check finds 17,397 cells on main that break a declared
invariant. They have two causes, filed as #6185 and #6186. Only #6185 is a module defect.

* **#6185, step at the knee.** In 9 classes the life is not monotone at the knee, by at most
  0.154 %. Either the life rises with stress as the stress crosses the knee (C1, D, F, F3, W1, B1
  and B2), or seawater with CP gives more life than air at the air knee (F1 and W3). This
  accounts for 252 cells: 120 neighbouring pairs and 12 single cells. **Fixed in the library
  (#6185):** each DNV-RP-C203 curve is now the larger of its two tabulated segments, so it is
  continuous. The counts, `summary.json` and cell G2 below are from the build before that fix;
  G2 is now 10,007,678, the same as G1.
* **#6186, B1 and B2 below 1e5 cycles: the ordering check fails, not the module.** On the
  published 2011 curves, free corrosion gives more life than CP below 98,401 cycles and more than
  air below 24,717 cycles. The module evaluates those curves correctly. DNV-RP-C203 (2011) sets
  no cap of free corrosion by the air or CP curve, so invariant 4 does not hold for B1 and B2
  there. This accounts for 17,145 cells. In 11,475 of them the module refuses the CP bin (below
  its 1e4-cycle floor), and the table holds an extrapolated curve value. Both environments are
  accepted in 5,670.

No cell breaks the SCF or thickness invariant, and no cell is NaN. Ten hand calculations and
eleven calls to the MCP tool `sn_fatigue_life` agree with the table to 3e-15 (relative).

A lookup takes 361 µs. A direct cell takes 7,622 µs, because it makes three module calls, one
per environment. Interpolated log10 N is within 0.026 of the direct call (about 6 % in N) at
every trusted point tested.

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
cap in every class after 1 or 2 passes. The build took 402 s with 7 processes.

The flags are `pass_<env>`, `refused_<env>` (the module refused the bin), `second_segment_<env>`
(the applied stress is below the knee) and `thickness_corrected` (t > 25 mm). Here `<env>` is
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

The knee step is at most 0.154 % of N, at a single stress. Ten values per decade and a few
refinement passes cannot reach it, so without the probes the refinement would miss it. A probe is exact only on the SCF 1 line, and at
t <= 25 mm for classes with k > 0.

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

## Findings on main (552f33db, 23 Dec 2026)

| Invariant | Breaks | Classes | Where |
|---|---|---|---|
| life non-increasing in stress range (air) | 60 pairs | B1, B2 (15 each), C1, D, F, F3, W1 (6 each) | the knee-probe pair; the rise is 0.0576 % (B1, B2) or 0.1536 % |
| life non-increasing in stress range (CP) | 60 pairs | the same | the CP knee-probe pair |
| CP not above air | 12 cells | F1, W3 (6 each) | at the air knee; CP is 0.0768 % above air |
| free corrosion not above CP | 17,145 cells | B1 8,385, B2 8,760 | hot-spot stress from 305.8 MPa (B1) and 265.1 MPa (B2) up to 5,000 MPa; both accepted 5,670 (2,835 each), CP refused 11,475 (B1 5,550, B2 5,925) |
| free corrosion not above air | 12,690 cells | B1 6,150, B2 6,540 | hot-spot stress from 479.9 MPa (B1) and 419.9 MPa (B2) up to 5,000 MPa; both accepted 2,430 (1,215 each), air refused 10,260 (B1 4,935, B2 5,325) |
| life in SCF, life in thickness, no NaN | 0 | | |

Table 2: Invariant breaks. Distinct cells: B1 8,445, B2 8,820, C1, D, F, F3 and W1 24 each,
F1 and W3 6 each; 17,397 in all. The knee breaks of B1 and B2 occur at every thickness,
because k = 0 for those classes; for the other classes they occur only at t <= 25 mm, the lines
where the probe is exact. The free-corrosion counts include cells below the module's
1e4-cycle floor. There the table holds an extrapolated curve value, not a module result. Free
corrosion is refused in 9,495 of them (B1 4,575, B2 4,920), always together with the other
environment. The 12,690 cells against air are a subset of the 17,145 against CP.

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
- the knee is at 1e7 cycles in air and 1e6 cycles with CP.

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
| G2 | F1, air | 36.8412 x 1 | 25 | 36.8412 | first (at the knee) | 11.699 - 3(1.56633) = 7.00000 | 10,000,000 | 10,000,000 |

Table 3: Hand calculations against the table (relative difference at most 3e-15). Cells E1 to E3
show #6186: free corrosion gives more life than air and CP. Cells G1 and G2 show #6185: CP gives
more life than air.

Full inputs for replay (nominal stress range in MPa, SCF, thickness in mm): A 100.0, 1, 25;
B 39.810717, 1.5, 50; C 50.118723, 1, 100; D 19.952623, 2, 10; E1 to E3 501.187234, 1, 25;
F 31.622777, 1, 200; G1 and G2 36.84116315316318, 1, 25 (the F1 air knee); H 630.957344, 1, 25.
The rounded stresses in the table do not replay exactly: G2 at 36.8412 MPa gives 9,999,970
cycles in air, not 10,000,000.

## The MCP tool against the table

The MCP tool `sn_fatigue_life` is a port of `weld_fatigue_quickcheck`. It was called with the
hot-spot stress (S x SCF, from the full inputs above, SCF already applied) and the thickness of
each cell in Table 3, as one repeating bin of 2,000,000 cycles over a 1-year period, a 1-year
design life and an allowable damage of 1. One more cell, H, was called below
the floor: B1 in air at 630.957 MPa and 25 mm. Its allowable cycles agree with the table at all
11 points to 3e-15 (relative).
- At E1 to E3 and C, the tool adds its warning that the low-cycle cap below 1e5 cycles is not
  applied. The Python module gives no such note.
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
* Accuracy: 600 random points were checked against the direct call. 489 of them were trusted.
  For those, the error in log10 N was 0.0048 (median), 0.0198 (99th percentile) and 0.0259
  (maximum), that is up to 6.15 % in N. `--classes` restricts the build and the benchmark to the
  classes named.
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
