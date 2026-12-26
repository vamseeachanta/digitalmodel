# Residual-curvature sections: screening against the RC solver and published results

Issue #5841. This page compares the closed-form lateral buckling screening in
`digitalmodel.subsea.pipeline.global_buckling` with the residual-curvature (RC)
solver, case by case. It also records which published RC-method results the
benchmark holds.

## Answer

- **Published RC-method values: not established.** No peer-reviewed RC length,
  RC radius, spacing or buckle-initiation value is entered. Nine sources are
  registered in `published_rc_cases.yaml`: seven conference papers, one
  open-access thesis and one practitioner post. No number is entered from
  the papers or the thesis, because their full texts were not read: the
  papers are paywalled, and the thesis host is outside the worker sandbox's
  allowed network domains. The practitioner post (index 1.696 at 20 m,
  0.880 at 40 m and 0.882 at 60 m) is kept as a trend comparison only,
  because its inputs are not published. Its index falls through 1 between
  20 and 40 m, as the solver's does at high friction and 120 K. The post's
  reported crown-to-side-lobe change between 40 and 60 m is not checked.
  In the RC table the solver's
  change lies between 35 and 37.5 m (high friction, dT 120 K) and between
  30 and 40 m in the other three cases.
- **Hobbs governing mode against the RC solver: the screen is above the solver
  in all 38 rows.** The Hobbs mode 3 post-buckle strain index exceeds the RC
  solver's peak index by at least 0.598. All four finite modes stay above the
  solver at every sampled RC length from 10 to 80 m, by at least 0.239 (mode 4).
- **Non-conservative cases.** The Hobbs periodic ("infinite") mode index
  (0.151 to 0.240) is below the RC solver index in every row, so the periodic
  mode alone does not bound RC-section strain. For RC sections of 2 m (two
  elements, mesh dependent), the RC solver index of 1.962 (high friction,
  dT 120 K) exceeds Hobbs modes 4 (1.918) and 2 (1.956). It stays below the
  governing mode 3 (2.277).
- **Errors in existing code: none found.** No issue is opened.

## Method

The RC solver rows come from the committed table `rc_length_table.csv`
(1 km route with both ends held, one RC section at mid-route, R_rc 150 m,
Ramberg-Osgood section). `scripts/studies/lateral_buckling_rc_screening.py`
evaluates, for each case's pipe, seabed and loads:

1. the fully restrained compressive effective force
   `S_eff = EA alpha dT + dp_i A_i (1 - 2 nu) - H`;
2. the Hobbs (1984) critical force and the utilisation `S_eff / P0_crit` of
   modes 1 to 4 and the periodic mode (`critical_state`);
3. the Hobbs post-buckle state at `P0 = S_eff` (long branch), converted to the
   RC solver's compressive wall strain `max(0, M r_o / EI - N_wall / EA)`, with
   `N_wall = -P + p_i A_i - p_e A_o`. The index uses the same divisor,
   `f_y / E = 0.00217`.

Below a mode's critical force (utilisation below 1), Hobbs predicts no
buckle for that mode. The script then uses the straight-pipe state,
`P = S_eff` and `M = 0`, so only axial compression contributes to the index.
At low friction and dT 12 K, S_eff is 765.156 kN. Mode 3 is above its
critical force (utilisation
1.196) and the periodic mode is below it (utilisation 0.859). The periodic
mode is then straight, with N_wall = +179.772 kN (tension). The signed
strain of -6.24403e-5 gives a compressive index of zero. An RC index of
zero therefore gives equality. All four table cases are above every critical
force, so no committed row uses this branch.

The reader expects the RC table columns listed in `RC_COLUMNS`, with a
case name, a peak location of `crown` or `side_lobe` and `converged` set to
`True` or `False`. Numeric cells take real scalars or numeric text. Friction
must be positive. Temperature rise, RC length, effective compression and
peak index may be zero. If supplied, the strain criterion and divisor must
match the benchmark. A failed solve may carry a NaN peak index. Its
comparison flags read `not evaluated` and it contributes no verdict.

A Hobbs index below the RC solver index marks the screening as
non-conservative for that row, with the criterion `Hobbs index >= RC solver
index` (both are strain / (f_y / E)).

| Case | S_eff [kN] | Governing mode | Utilisation (mode 3) | Hobbs index, modes 1 / 2 / 3 / 4 / periodic | RC solver index, 10 to 80 m |
|---|---|---|---|---|---|
| low_friction_dT90 | 3392.6 | 3 | 5.304 | 1.907 / 1.486 / 1.735 / 1.457 / 0.151 | 0.501 to 0.812 |
| low_friction_dT120 | 4403.2 | 3 | 6.884 | 2.244 / 1.753 / 2.043 / 1.718 / 0.173 | 0.550 to 0.948 |
| high_friction_dT90 | 3392.6 | 3 | 4.094 | 2.119 / 1.658 / 1.933 / 1.626 / 0.214 | 0.677 to 1.289 |
| high_friction_dT120 | 4403.2 | 3 | 5.314 | 2.497 / 1.956 / 2.277 / 1.918 / 0.240 | 0.745 to 1.679 |

Hobbs screening and RC solver range per case. The row-by-row values are in
`screening_benchmark.csv`.

## Checks against closed-form values

| Quantity | Closed form | Code | Tolerance |
|---|---|---|---|
| S_eff, dT 90 K | 3392.626 kN | 3392.6 kN | rel 1e-4 |
| S_eff, dT 120 K | 4403.191 kN | 4403.2 kN | rel 1e-4 |
| Hobbs periodic minimum, q_L 480 N/m | 890.71 kN | `critical_state` | rel 1e-4 |
| Hobbs periodic minimum, q_L 800 N/m | 1149.90 kN | `critical_state` | rel 1e-4 |

Closed-form anchors. The periodic minimum is
`(4/3) k1^(3/4) (3 k2)^(1/4) (EA EI)^(1/4) q_L^(1/2)`, with k1 = 4 pi^2 and
k2 = 4.7050e-5, giving a coefficient of 2.28891. The constants come from
`global_buckling/models.py`. The attribution to Hobbs (1984), Table 1 and
Eqs. 20–29, is not established against the original paper because its full
text was unavailable for this check.

## Limits of the comparison

- The two models do not represent the same line. Hobbs assumes an initially
  straight, infinitely long line with unlimited axial feed-in. The RC table is
  a 1 km segment with held ends, so the feed-in into the buckle is limited to
  that segment. At dT 120 K and mu_a 0.6, the one-sided mode 3 feed-in
  length is (S_eff - P_buckle) / (mu_a W) = (4403.191 - 120.863) / 0.480
  = 8922 m, about 8.9 km.
  The finite-mode margin is therefore a bound for this layout. It does not
  show that the two models agree.
- The RC rows use the Ramberg-Osgood section and Hobbs is elastic. Both
  indices divide total compressive strain by `f_y / E`.
- The RC solver is not run on a long line in this benchmark, so its
  approach to the Hobbs post-buckle force on a long line is not
  established. Earlier long-route runs (4 to 6 km, elastic section) are
  not recorded with complete inputs and are not used.
- RC sections of 2 m or less are two elements or fewer on the 1 m mesh; the
  1 m case did not converge. The crossing of modes 2 and 4 near 2 m is
  mesh dependent.

Screening result. Verify with a qualified engineer before use.

## Adding a published value

A reader with lawful access to a registered source enters its numbers in
`published_rc_cases.yaml`, with quantity, unit, location in the source and a
tolerance, and sets `status: values_entered`. A second reader checks the
entry against the source. `test_published_register_entries_are_sourced`
rejects an entry without these fields. Quote values only; do not transcribe
text or figures.

Tests: `tests/subsea/pipeline/test_lateral_buckling_rc_screening_benchmark.py`.
