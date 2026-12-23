# Free-span VIV onset and allowable span as lookup tables (P14)

**Answer.** Two tables, 298,980 cells in all, built from `digitalmodel.subsea.pipeline.free_span`
on main (DNV-RP-F105, February 2006, screening as the module states it):

* **onset table**, 149,040 cells: frequency, onset flags and pass/fail at a given span length;
* **allowable-span table**, 149,940 cells: the in-line, cross-flow and axial span limits.

Across both grids no cell breaks an invariant: 61 invariants are checked on the onset table and
20 on the allowable-span table, on the base and the refined grids. Probes at the flow speeds where
the in-line screen fails only in a narrow window break one invariant, "the module's in-line limit
equals an independent search". Of the 5,400 probe rows that have such a window, 2,241 break it,
at 1.000002 to 1.000166 times the tangency speed. The module's 2 % search steps over the window
and reports no in-line limit. With the default factors the cross-flow limit is shorter, so no
allowable span changes. With `gamma_CF = 1.0` the allowable span is 56.64 m where the in-line
screen fails at 50 m, which is unconservative. This is issue #6261; the module is not changed here.

No Deckhand MCP tool calls this module. On 23 Dec 2026 `tools/list` at the live endpoint gave 42
tools and none for free spans or VIV, so there is no MCP check against the table.

## How to read the tables

`scripts/lookup/build_free_span_table.py` writes both tables to `reports/lookup/free_span/`, which
git ignores. Each table is a CSV with a `.meta.json` sidecar, plus Parquet. This folder keeps
`summary.json` and the chart. Load a table with `digitalmodel.lookup.read_csv`, then:

* `lookup(table, point)` interpolates multilinearly. `result.trusted` is False when the point is
  outside the grid or the cell straddles a flag flip (pass/fail, onset, buckling). Do not use an
  interpolated value across a flip: call the module.
* `spread(table, point, output)` gives the min and max over the neighbouring cells. This is the
  band to quote next to a value.
* The boundary condition is a column suffix, not an axis: `_pp` pinned-pinned, `_fp`
  fixed-pinned, `_ff` fixed-fixed.

### Onset table (axes `L_m`, `od_m`, `S_kN`, `e_D`, `Uc`, `Uw`)

| Column | Meaning |
|---|---|
| `stable_k` | effective compression below the Euler load at `L_m` |
| `fn_k` | natural frequency at `L_m`, Hz (in-line = cross-flow: no sag); NaN where buckled |
| `Ur_k` | reduced velocity (Uc + Uw) / (fn D) |
| `il_onset_k`, `cf_onset_k` | module onset flags; True where buckled (no frequency) |
| `L_allow_k`, `gov_k` | allowable span and the screen that gives it (`IL`, `CF`, `axial`, `none`) |
| `pass_k` | `L_m <= L_allow_k` |
| `il_screen_k`, `cf_screen_k` | the two screens evaluated directly at `L_m` |
| `Ks`, `Vr_onset_IL`, `Vr_onset_CF` | stability parameter and onset reduced velocities (support-independent) |
| `beyond_L_D_140` | L/D > 140 (see Sources) |

### Allowable-span table (axes `od_m`, `S_kN`, `e_D`, `Uc`, `Uw`)

`L_IL_k`, `L_CF_k`, `L_ax_k`, `L_allow_k` (m), `L_allow_over_D_k`, `gov_k`, and the independent
`L_IL_check_k` and `L_CF_check_k`. `L_allow` does not depend on the span length, so this table
drops that axis and is denser in the others. `Uc` starts at 0.05 m/s, so U > 0 in every cell. At
U = 0 there is no screen and `L_allow` is infinite (or the Euler length under compression), as in
the onset table.

## Grid and fixed inputs

| Item | Onset table | Allowable-span table |
|---|---|---|
| Span L | 2 to 400 m, 12 log-spaced values, refined to 23 | (no axis) |
| Outside diameter D | 0.1, 0.2, 0.3, 0.5, 0.75, 1.0 m | 0.1 to 1.0 m, 8 log-spaced values, refined to 15 |
| Effective axial force S | -2000 to +2000 kN, 9 values | -2000 to +2000 kN, 13 values, refined to 17 |
| Gap ratio e/D | 0, 0.2, 0.5, 0.8, 1.5 | 0, 0.1, 0.2, 0.4, 0.6, 0.8, 1.5 |
| Current Uc | 0, 0.1, 0.3, 0.6, 1.0, 1.5 m/s | 0.05 to 1.5 m/s, 12 values |
| Wave velocity Uw | 0, 0.2, 0.5, 1.0 m/s | 0 to 1.0 m/s, 7 values |
| Refinement | midpoint at any flip of pass, onset or stability (12 flags) | midpoint where log10 L_allow moves by more than 0.02, or in-line starts or stops governing |
| Cap | 150,000 cells: reached after 1 pass (the L axis took the first pass) | 150,000 cells: reached after 1 pass |

Fixed inputs in both tables: wall thickness D/20, and every other input at its
`PipeSpanInput` default: E 207 GPa, steel 7850 kg/m3, contents 900 kg/m3, seawater
1025 kg/m3, damping 0.005 + 0.010, no sag, gamma_on,IL 1.1, gamma_on,CF 1.2, gamma_k 1.15, and
gamma_IL = gamma_CF = 1.4.

## Invariants

Per support, along every grid line:

1. **Frequency** falls as L rises, rises with tension (falls with compression) and rises with
   the gap.
2. **A longer span never passes where a shorter one fails** at the same flow: `pass` does not
   rise with L, Uc or Uw. Onset, once reached, stays as L or Uc rises.
3. **Allowable span** does not rise with Uc or Uw, and does not fall with tension or with the gap.

Per cell:

4. No span that fails either screen at L lies at or below `L_allow`.
5. The module's in-line and cross-flow limits equal the independent ones to 1e-6. The
   cross-flow one is in closed form for x = 1/L^2: a^2 (x^2 + s x) = T^2. The in-line one uses
   a 0.2 % scan and then bisection.
6. A cross-flow screen pass means no cross-flow onset.
7. Fixed-fixed >= fixed-pinned >= pinned-pinned for the frequency and the allowable span.
8. No NaN limit; an infinite limit only where no screen applies.

Not declared: monotonicity in D at fixed S. With tension, the frequency can fall as D grows,
because S L^2 / EI shrinks.

## Results

| | Onset table | Allowable-span table |
|---|---|---|
| Base grid cells | 77,760 | 61,152 |
| Refined cells | 149,040 | 149,940 |
| Invariants | 61 | 20 |
| Violating cells (base and refined) | 0 | 0 |
| Governing screen, pinned-pinned (cells) | IL 131,675; CF 11,155; axial 2,760; none 3,450 | IL 142,846; CF 7,094 |

In the onset table, 116,760 cells are stable and 60,989 pass, both for pinned-pinned.

**Tangency probes (#6261).** For S = 0, write the in-line margin with u = L/(250 D) as
B (alpha/u^2 - (1 - u)). Its minimum, 1.5 (2 alpha)^(1/3) - 1, touches zero at alpha = 4/27,
at L = 2/3 x 250 D. There are 10,827 probe rows: D 0.1, 0.3 and 1.0 m, e/D 0, 0.5 and 1.5, the
three supports, and 401 speeds within 4e-4 of the tangency speed. Of the 5,400 rows with a
failing window, the module reports a longer in-line limit (`inf`) in 2,241, at 1.000002 to
1.000166 times the tangency speed. The allowable span is changed in none of them, because
the cross-flow limit is shorter with the default factors.

## Spot checks by hand

All use the D/20 wall, E 207 GPa, 7850, 900 and 1025 kg/m3. The formulas are the ones the module
states:

* I = pi/64 (D^4 - d^4)
* m_e = rho_s A_s + rho_c A_i + Ca rho_w pi D^2/4, with Ca = 0.68 + 1.6/(1 + 5 e/D) for
  e/D < 0.8 and 1 otherwise
* fn = C1/(2 pi L^2) sqrt(EI/m_e) sqrt(1 + S L^2/(k EI)), with k the Euler factor
* `tests/lookup/test_free_span_lookup.py` redoes each check without the module.

1. **Pinned-pinned, D 0.3 m, e/D 1.5, S 0, Uc 0.5 m/s, L 20 m.** EI = 2.83046e7 N m2,
   m_e = 229.411 kg/m (Ca 1). fn = 9.87/(2 pi 400) x sqrt(2.83046e7/229.411) = 1.37943 Hz.
   Ur = 0.5/(1.37943 x 0.3) = 1.20823. Ks = 4 pi x 229.411 x 0.015/(1025 x 0.09)/1.15 = 0.407616,
   so V_onset,IL = (0.6 + 0.407616)/1.1 = 0.91601 and V_onset,CF = 3/1.2 = 2.5. The result is
   in-line onset and no cross-flow onset. The table matches to 1e-12.
2. **Fixed-fixed, same pipe, S = +500 kN.** The axial factor is
   sqrt(1 + 5e5 x 400/(4 pi^2 x 2.83046e7)) = 1.08581, so fn = 22.4/(2 pi 400) x 351.25 x
   1.08581 = 3.39925 Hz, above the S = 0 value.
3. **Pinned-pinned, same pipe, S = -200 kN.** The Euler length is
   sqrt(pi^2 x 2.83046e7/2e5) = 37.3735 m. The table is stable at 37.0 m and buckled at 37.5 m.
4. **Cross-flow limit, pinned-pinned, D 0.5 m, e/D 0, U 1.0 m/s.** Ca = 2.28, psi = 0.8, and
   V_onset,CF = 3 x 0.8/1.2 = 2.0. a = 9.87/(2 pi) x sqrt(EI/m_e), so
   L_CF = sqrt(a x 2.0 x 0.5/(1.4 x 1.0)) = 23.5439 m.
5. **In-line limit, pinned-pinned, D 0.3 m, e/D 1.5, U 0.5 m/s.** Solve
   a/(1.4 L^2) = 0.5 x 1.1/0.3 x (1 - L/75) with a = 551.771 for its first root:
   L_IL = 16.6183 m. It governs, so L_allow = 16.6183 m.
6. **Lookup at a node** returns the direct call to 1e-12 (fixed-fixed, D 0.3 m, Uc 0.3 m/s,
   Uw 0.5 m/s).

## Timing and interpolation error

The figures are from 2,000 random points, with errors taken at trusted points only.

| | Onset table (`fn_pp`) | Allowable-span table (`L_allow_pp`) |
|---|---|---|
| One lookup | 489 µs | 173 µs |
| One module call | 11 µs (`SpanNaturalFrequency.compute`) | 824 µs (`SpanAllowableLength.limits`) |
| Relative error, median / p99 / max | 3.6 % / 27 % / 52 % | 0.39 % / 4.4 % / 21 % |

Use the onset table as a map of flags and boundaries, not for frequency values, because fn
varies as 1/L^2 between nodes. Call the module for a frequency. The allowable-span table is about
five times faster than the module, with a median error of 0.4 %. Its largest errors are next to
kinks, where the governing screen or the axial limit changes; quote `spread` there.

![allowable span against current](free_span_allowable_vs_current.png)

## Sources and assumed values

No official text of DNV-RP-F105 was reachable for this check. DNV's product page lists Edition
2025-12 behind a subscription, and the older official PDF links return no document. So the
values below are the module's, checked against what public sources could be read:

| Value in the module | Second source | Status |
|---|---|---|
| C1 = 9.87 (pinned), 22.4 (fixed) for fn = C1/(2 pi L^2) sqrt(EI/m_e), i.e. 1.57 and 3.56 in F105 notation | Phuor, Trapper and Ganz, *Mathematics* 2023, 11(21), 4481 (MDPI), citing DNVGL-RP-F105: 1.57 and 3.56 | one source: assumed |
| C1 = 15.42, fixed-pinned | none | assumed (not in the F105 table the paper quotes) |
| Euler factor 4 pi^2, fixed-fixed (module derives it from beam theory) | the same paper gives C2 = 0.25 for fixed-fixed in Pcr = (1+CSF) C2 pi^2 EI/L_eff^2 | not settled: one source disagrees with the derived value; no issue opened |
| Frequency formula valid for L/D < 140 | same paper | one source: assumed; flagged as `beyond_L_D_140` (59,400 onset cells) |
| Ca = 0.68 + 1.6/(1 + 5 e/D), psi_proxi = (4 + 1.25 e/D)/5, onset 1.0 / 0.6 + Ks / 2.2 (Ks 0.4 and 1.6), 3 psi, gamma_on 1.1 and 1.2, gamma_k 1.15, gamma_IL = gamma_CF = 1.4, the (1 - (L/D)/250) term | none readable | assumed |

The module cites the 2006 edition; the current edition is 2025-12. The table checks the module
against physics and against itself. It does not check the module against the current edition.
