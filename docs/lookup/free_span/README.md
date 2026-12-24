# Free-span VIV onset and allowable span as lookup tables (P14)

**Answer.** Two tables, 298,980 cells in all, built from `digitalmodel.subsea.pipeline.free_span`
on main (DNV-RP-F105, February 2006, screening as the module states it):

* **onset table**, 149,040 cells: frequency, onset flags and pass/fail at a given span length;
* **allowable-span table**, 149,940 cells: the in-line, cross-flow and axial span limits.

Across both grids no cell breaks an invariant: 64 invariants are checked on the onset table and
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

* `lookup(table, point)` interpolates multilinearly. `result.trusted` is False when any of these
  holds, and the value shall then not be used without a direct module call:
  * the point is outside the grid (`outside_grid`);
  * the cell straddles a flag flip: pass/fail, onset, buckling (`flag_boundary`);
  * a requested output mixes finite and infinite or NaN corners, or is NaN (`nonfinite_mix`).
    Example: no limit at Uc = 0 and 54.37 m at Uc = 0.1 m/s interpolate to infinity at 0.05 m/s,
    where the direct cross-flow limit is 76.89 m;
  * a boolean output that is not one of the flags (`il_screen_k`, `cf_screen_k`,
    `wave_check_required`, `beyond_L_D_140`) differs over the cell (`bool_mix`). Such outputs are
    never interpolated: where the touching corners agree the value is that `bool`, otherwise it
    is `None`. Example: at L 2.5446 m, D 0.1 m, S -500 kN, e/D 0.5, the cross-flow screen passes
    at Uc 1.0 m/s and fails at 1.5 m/s; at 1.25 m/s fn/1.4 = 4.916647 Hz is below
    1.25/(2.3125 x 0.1) = 5.405405 Hz, so the screen fails, and the lookup returns `None`;
  * an interpolated span length fails at the requested inputs (`checks_failed`). Every length
    column is tested, in metres, whatever its form: `L_IL`, `L_CF`, `L_allow`, `L_ax`, the
    checks, `L_allow_over_D` (times D) and `log10_L_allow` (10 to that power). Under
    compression the length must be stable by the module's own test
    (`SpanNaturalFrequency.is_axially_stable`). At any force, an allowable length must not
    exceed the in-line or the cross-flow limit found directly at the point by
    `independent_limits` (to 1e-6), an in-line limit the in-line one and a cross-flow limit the
    cross-flow one. A node value equals the direct limit, so a node stays trusted.
    Example 1: D 0.1 m, e/D 0.8, Uc 0.05 m/s, S -200 kN interpolates 4.6126 m (`L_allow`, and
    46.1256 as L/D), 4.4470 m (`log10_L_allow`) and 4.6316 m (`L_ax`) between the IL-governed
    nodes at -300 and -100 kN; all four are past the Euler length 4.1526 m (direct limit
    4.1451 m). Example 2: D 0.1 m, e/D 0.8, S 0, Uc 0.7 m/s interpolates 4.6132 m between
    4.9864 and 4.2400 m at 0.6 and 0.8 m/s, but the direct in-line limit is 4.5692 m: at 4.59 m
    the in-line margin is 183.923722/(1.4 x 4.59^2) - 0.7 x 1.1/0.1 x (1 - 4.59/25) =
    -0.050593 Hz.
  Both tables carry this check in their metadata (`lookup_check`), so it also applies after
  `read_csv`. Because the span limits are convex in flow, force and diameter, most interpolated
  limits lie a little above the direct one, and the check refuses them (see Timing): the
  allowable-span table is an estimate, and only a direct call decides a pass.
* An output the table does not hold raises `KeyError`. A text output (`gov_k`) interpolates to
  NaN and is not judged; read it from the corner rows in `cell` instead.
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
| `il_screen_k`, `cf_screen_k` | the two screens evaluated directly at `L_m`; both False where buckled, at any flow |
| `Ks`, `Vr_onset_IL`, `Vr_onset_CF` | stability parameter and onset reduced velocities; they depend only on D and e/D, so every row holds them, buckled or not |
| `beyond_L_D_140` | L/D >= 140, outside the L/D < 140 range of the frequency formula (see Sources) |
| `wave_check_required` | U > 0 and Uc/U <= 2/3: wave-dominated flow, for which the module calls for its separate wave check |

**Scope of `pass_k`.** `pass_k` is the span-length screen alone: `L_m <= L_allow_k` (in-line,
cross-flow and Euler limits). It does not include the wave check, so a row with
`wave_check_required` True and `pass_k` True is not established as acceptable until that check is
run; in the onset table 33,658 of the 60,989 pinned-pinned passes are such rows. It does not
apply the L/D < 140 range either: 2,857 pinned-pinned passes have `beyond_L_D_140` True.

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
9. A buckled span fails both screens at every flow (onset table).
10. No NaN in EI, m_e, `Ks`, `Vr_onset_IL` or `Vr_onset_CF` (onset table).

Not declared: monotonicity in D at fixed S. With tension, the frequency can fall as D grows,
because S L^2 / EI shrinks.

## Results

| | Onset table | Allowable-span table |
|---|---|---|
| Base grid cells | 77,760 | 61,152 |
| Refined cells | 149,040 | 149,940 |
| Invariants | 64 | 20 |
| Violating cells (base and refined) | 0 | 0 |
| Governing screen, pinned-pinned (cells) | IL 131,675; CF 11,155; axial 2,760; none 3,450 | IL 142,846; CF 7,094 |

In the onset table, 116,760 cells are stable and 60,989 pass, both for pinned-pinned.

**Tangency probes (#6261).** For S = 0, write the in-line margin with u = L/(250 D) as
B (alpha/u^2 - (1 - u)). Its minimum, 1.5 (2 alpha)^(1/3) - 1, touches zero at alpha = 4/27,
at L = 2/3 x 250 D. Above the tangency speed (alpha below 4/27) the screen fails in a window
around that length, narrow just above it; below the tangency speed there is no window. There are 10,827 probe rows: D 0.1, 0.3 and 1.0 m, e/D 0, 0.5 and 1.5, the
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
* `tests/lookup/test_free_span_lookup.py` redoes checks 1 to 5 without the module. Check 6
  compares the lookup with the module's own call, so it tests the interpolation, not the module.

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

The figures are from 2,000 random points (seed 105), with errors taken at trusted points only.
The median is the ordinary sample median; p99 is the sorted error at index int(0.99 (n - 1)).
Times are from one local run and vary between machines.

| | Onset table (`fn_pp`) | Allowable-span table (`L_allow_pp`) |
|---|---|---|
| Trusted points (errors taken) | 799 | 47 |
| Refused only by the length check | 0 | 1,553 |
| One lookup | 569 µs | 485 µs (with the length check) |
| One module call | 13.8 µs (`SpanNaturalFrequency.compute`) | 999 µs (`SpanAllowableLength.limits`) |
| Relative error, median / p99 / max | 3.58 % / 27.3 % / 52.1 % | 0.0468 % / 0.914 % / 1.28 % |

The errors are taken over the trusted points of the requested output only. For `fn_pp` that also
needs every support stable at every corner, because a buckled corner has a NaN frequency; other
outputs, such as the flags or `L_allow_k`, can be trusted at a buckled node. Before the round-2
trust rules, 1,056 points passed the flag test and 257 of them had a buckled corner.

In the allowable-span table 1,583 points pass the grid, flag and finite-value tests. The length
check refuses 1,553 of them: 17 interpolate a limit past the Euler length, and 1,536 interpolate a
limit above the direct in-line or cross-flow limit at the point (the limits are convex, so the
chord lies above them). The 47 trusted points all lie at or below the direct limit; their error is
an underestimate. Before round 3 the errors over all 1,583 were 0.381 % / 4.36 % / 20.9 %, and
those values remain a fair measure of how far an estimate is from the direct limit.

The times are from one local run on a loaded machine (the module call took 13.8 µs here against
8.0 µs in round 2) and vary between machines. Use the onset table as a map of flags and
boundaries, not for frequency values, because fn varies as 1/L^2 between nodes: a frequency
lookup is about 41 times slower than the module call (569/13.8) and less accurate. Call the module
for a frequency. A lookup on the allowable-span table, with its length check, is about two times
faster than the module (999/485 = 2.06). It gives an estimate and a reason it is refused; a pass
shall be decided by a direct call unless the lookup is trusted. Its largest errors are next to
kinks, where the governing screen or the axial limit changes; quote `spread` there.

![allowable span against current](free_span_allowable_vs_current.png)

## Sources and assumed values

No official text of DNV-RP-F105 was reachable for this check. DNV's catalogue lists Edition
2025-12 behind a subscription. Two public sources were read:

* **DNV, Sesam User Manual, PET v4.1, section 4.6 "Free Span"** (printed pp. 28-33, read from the
  PDF text layer). It applies the screening of DNV-RP-F105 February 2006 and states that the
  DNVGL-RP-F105 screening criterion is the same. It describes DNV's PET tool, not the RP text.
* **Phuor, Trapper and Ganz, *Mathematics* 2023, 11(21), 4481** (MDPI), Eqs. 17 and 20, citing
  the 2017 edition of DNVGL-RP-F105 (ref. 24).

| Value in the module | PET v4.1 section 4.6 | Phuor et al. 2023 | Status |
|---|---|---|---|
| C1 = 9.87 pinned-pinned, 22.4 fixed-fixed, in fn = C1/(2 pi L^2) sqrt(EI/m_e) | 1.57, 3.56 (Eq. 4.18 table) | 1.57, 3.56 | two sources; the conversions are approximate: 9.87/(2 pi) = 1.570859 and 22.4/(2 pi) = 3.565071 (3.57, against 3.56: 22.4 is 0.142 % above 3.56 x 2 pi = 22.368). 9.87 is 0.00401 % above pi^2 |
| C1 = 15.42, fixed-pinned | not given | not given | beam theory: the root of tan q = tanh q gives q^2 = 15.418206, which rounds to 15.42; no F105 source |
| Euler factor 4 pi^2, fixed-fixed | Eqs. 4.18-4.19: S/P_E times C2 = 0.25 with P_E = pi^2 EI/L^2 (CSF = 0), i.e. S/(4 pi^2 EI/L^2) | Eq. 20 prints C2 = 0.25 in the critical load | PET supports the module's factor; the paper's printed form differs |
| Euler factor (pi/K)^2 = 20.190729, fixed-pinned (K = 0.69915566) | not given | not given | beam theory (first root of tan q = q); no F105 source |
| Ca = 0.68 + 1.6/(1 + 5 e/D) for e/D < 0.8, else 1 | same | - | two sources (module, PET) |
| In-line screen fn/gamma_IL >= (Uc + Uw) gamma_on,IL/D (1 - L/(250 D)), i.e. V_R,onset,IL = 1.0/gamma_on,IL fixed; cross-flow fn/gamma_CF >= (Uc + Uw)/(V_R,onset,CF D); gamma_IL = gamma_CF = 1.4 (2006) | Eq. 4.15 (in-line): f0/gamma_f >= Uc/(V_R,onset,IL D) (1 - L/(250 D)) gamma_IL/alpha, alpha = Uc/(Uc + Uw) (Eq. 4.17), with the current Uc alone in the numerator. Eq. 4.16 (cross-flow): f0/gamma_f >= (Uc + Uw)/(V_R,onset,CF D) gamma_CF. Eq. 4.22 likewise defines V_R,IL with Uc and V_R,CF with Uc + Uw | - | velocity the same: Uc/alpha = Uc + Uw (Uc = Uw = 0.5 m/s, alpha = 0.5: 0.5/0.5 = 1.0 m/s = Uc + Uw). 250 D term and 1.4 corroborated. **Differs**: PET also divides f0 by gamma_f = 1.20 (1.20 x 1.4 = 1.68 in all, against 1.4), and takes V_R,onset,IL from Eq. 4.20 (Ks dependent), not the fixed 1.0/1.1. The placement of alpha is read from the pdftotext layout of the PDF, whose typography is not fully reliable |
| In-line onset 1.0 / 0.6 + Ks / 2.2, breaks at Ks 0.4 and 1.6, gamma_on,IL 1.1 | same branches, gamma_on 1.10 (Eq. 4.20) | - | corroborated by PET |
| Frequency used without a separate factor | gamma_f = 1.20 divides f0 (Eqs. 4.15-4.16) | - | **differs**: PET applies 1.20 |
| Damping zeta_T = 0.005 + 0.010 = 1.5 %; gamma_k 1.15 | zeta_T = 1 %; gamma_k = 1.30 | - | **differs** |
| Cross-flow onset 3 psi/gamma_on,CF, psi = (4 + 1.25 e/D)/5 below e/D 0.8 (0.8 at e = 0), gamma_on,CF 1.2 | 3 psi_proxi psi_mass psi_alpha psi_trench/gamma_on, psi_proxi = (3 + 1.25 e/D)/4 (0.75 at e = 0), gamma_on 1.10 (Eq. 4.21) | - | **differs**: PET has other corrections and other factors |
| Frequency formula valid for L/D < 140 | not found in the text layer read here | stated | one source: assumed; flagged as `beyond_L_D_140` (59,400 onset cells) |
| Wave check for Uc/U <= 2/3 | not found | - | the module's; threshold not established |

The module cites the 2006 edition; the current edition is 2025-12. DNV's FatFree 13.3 release
notes record proximity and trench changes in 2025-12 (per the second reader's source check; not
re-read here). The licensed RP clauses, the module's full
factor set, the equivalence of its equations to the RP, the wave threshold and compliance with the
current edition are **not established**: the RP text was not read. The table checks the module
against physics, against itself and against the values above; the differences from PET are
reported, not changed here.
