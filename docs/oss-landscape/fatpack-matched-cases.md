# fatpack matched cases (pilot P15)

Batch c156, 23 December 2026. Follow-up to the fatigue scout
(`fatigue-pipe-geotech.md`, #5777) and its fatpack pilot (#5772). Decision
date 28 December 2026.

## Answer

**Keep digitalmodel's own rainflow counting, S-N curves and Miner damage.
Do not adopt fatpack for a production path.** Keep fatpack as the optional
cross-check counter already registered as `CROSS_CHECK_PATHS["fatpack_core"]`.

45 of 64 matched cases agree (digitalmodel and fatpack 0.8.3 to a relative
difference of 1e-9, or identical cycle tables): counting 9 of 9,
pathological 6 of 8, S-N 28 of 42, Miner 2 of 5; 9 + 6 + 28 + 2 = 45.
Agreement here is between the two programs; agreement with the tabulated
segments is a separate column (Tables 1 and 2). The 19 differences are
14 S-N, 3 Miner and 2 counting cases:

- 14 S-N and 3 Miner cases: the knee convention. In air and in seawater with
  cathodic protection, 7 of 14 classes differ (B1, B2, C1, D, F, F3, W1);
  F1 and W3 differ from the table but the two programs agree on them. With
  the knee fixed at the tabulated cycles, fatpack keeps the first segment
  and its second segment is up to 0.15362 % longer than DNV-RP-C203 (2011)
  Tables 2-1 and 2-2. digitalmodel is never above the tabulated life (#5433)
  and at most 0.15339 % below it. This is not an error in digitalmodel.
- 2 counting cases (constant and one-point histories): digitalmodel emits one
  half cycle of range 0; the hand count gives no cycle, and so does the
  script's fatpack adapter, which returns before calling fatpack's kernel
  when there are fewer than two reversals. The count convention is declared
  in `fatigue/counting_contract.py`, but `fatigue_life` turns the zero range
  into damage 0.5 x 0.025^5 / 10^15.606 = 1.20968e-24 (the 20-bin
  histogram places range 0 at 0.025 MPa; hand value 0): issue #5965.

A second digitalmodel defect was found by running the NaN case on every
registered counting path. Historical result: at the PR's first revision,
`TimeSeriesComponents.count_cycles` accepted NaN and returned one half cycle
(range 2, mean 1) for `[0, 5, NaN, -3, 2]` (issue #5966). #6086 fixed that
method on main: it now raises ValueError at index 2. The `pypi_rainflow`
registry adapter (`fatigue/counting_contract.py`) calls
`rainflow.extract_cycles` itself and still returns that half cycle.

Reasons for keeping digitalmodel's code:

1. Counting: identical (range, mean, count) tables on every finite history
   tried with at least two reversals, including 1e7 samples (digitalmodel
   and fatpack only, compared outside the timer). The constant and one-point histories are the two
   finite exceptions (#5965). digitalmodel is 1.4 to 4.1 times faster than
   fatpack's exact path in one run on one machine (Table 4). fatpack adds no independent value in
   production beyond the cross-check it already supplies.
2. Input checks: `rainflow_count` refuses NaN and infinity by name.
   fatpack's `find_reversals` returns NaN reversals without an error, and its
   `find_rainflow_ranges` fails later with an unrelated message.
3. S-N: fatpack's `BiLinearEnduranceCurve` holds one knee; built from log a1
   and the tabulated knee, its second segment exceeds the table by up to
   0.15362 % (D, F and five other classes). Reproducing the #5433 correction
   needs the knee cycles passed in from digitalmodel, so fatpack would only
   repeat digitalmodel's curve.
4. Default call: fatpack's `find_rainflow_ranges` classifies the history into
   64 load classes and closes the residue as full cycles. Its ASTM Fig. 6
   ranges are 3.094, 4.078, 7.031 and 9.0 against the exact 3, 4, 7 and 9.
   Numbers from the default call are not comparable with this repository's
   without both conventions stated.

Not established: fatpack's mean-stress corrections (Goodman, Morrow, Walker,
SWT) were not matched; digitalmodel has no single matched function for them.

## Method

Script: `scripts/oss_pilots/fatpack_matched_cases.py`. Test:
`tests/fatigue/test_fatpack_matched_cases.py` (skips when fatpack is absent;
fatpack is not added to `pyproject.toml`). fatpack 0.8.3 was installed from
PyPI into a disposable environment only.

- digitalmodel side: `fatigue.rainflow.rainflow_count`,
  `fatigue.sn_curves.get_sn_curve`, `fatigue.damage.miner_damage`.
- fatpack side: `find_rainflow_cycles` (fatpack's rainflow kernel) on turning
  points found by a reversal function written in the script, which shares no
  code with digitalmodel; residue counted as half cycles (ASTM E1049-85
  Sec. 5.4.4, the digitalmodel convention). S-N curves:
  `BiLinearEnduranceCurve(Sc = S at the knee, Nc = Nd = knee cycles)` from
  log a1 and m1, and `LinearEnduranceCurve` for free corrosion.
- Agreement: identical (range, mean, count) tables for counting, including
  the pathological histories, whose hand counts are kept as
  (range, mean) -> cycles so that a wrong mean fails; relative
  difference at most 1e-9 for endurances and Miner sums.
- References: the ASTM E1049-85 Fig. 6 (range, mean, count) table committed
  as `counting_contract.CONTRACT_EXACT`, hand counts below and the
  tabulated DNV-RP-C203 (2011) segments in `fatigue/c203_sn_tables.py`. The
  broadband Miner references come from a third counter in the script
  (`astm_three_point_rows`, the Sec. 5.4.4 three-point rule) and the
  tabulated segments (`hand_miner`).

## Results

| Group | Case | Reference (hand) | digitalmodel | fatpack | Agree |
|---|---|---|---|---|---|
| Counting | ASTM E1049 Fig. 6, `[-2, 1, -3, 5, -1, 3, -4, 4, -2]` | (range, mean): count (4, 1): 1; (3, -0.5), (4, -1), (6, 1), (8, 0), (8, 1), (9, 0.5): 0.5 each | same, means included | same, means included | yes |
| Counting | Gaussian, 1e3 points, seed 1 | | 338.5 cycles | 338.5, same table | yes |
| Counting | Gaussian, 1e4, seed 2 | | 3 351 | 3 351, same table | yes |
| Counting | Gaussian, 1e5, seed 10 | | 33 280 | 33 280, same table | yes |
| Counting | Uniform, 1e4, seed 3 | | 3 357.5 | 3 357.5, same table | yes |
| Counting | Integer-valued (ties), 1e4, seed 4 | | 3 225 | 3 225, same table | yes |
| Counting | Sine 0.1 Hz plus noise, 2e4, seed 7 | | 6 622 | 6 622, same table | yes |
| Counting | Random walk, 1e4, seed 5 | | 2 490 | 2 490, same table | yes |
| Counting | Alternating +1, -1, 1 000 points | 499 x 2: 1, plus 0.5 | 499.5 | 499.5, same table | yes |
| Pathological | Constant, 10 x 5.0 | no cycle | (0, 5): 0.5 | no cycle (adapter; kernel not called) | no (#5965) |
| Pathological | One point | no cycle | (0, 3): 0.5 | no cycle (adapter; kernel not called) | no (#5965) |
| Pathological | Two points (0, 10) | (range, mean): count (10, 5): 0.5 | same | same | yes |
| Pathological | Monotonic 0 to 9 | (9, 4.5): 0.5 | same | same | yes |
| Pathological | Plateaus `[0, 5, 5, 5, -3, -3, 2, 2]` | (5, 2.5), (8, 1), (5, -0.5): 0.5 each | same | same | yes |
| Pathological | Empty | no cycle | no cycle | no cycle (adapter; kernel not called) | yes |
| Pathological | NaN inside `[0, 5, NaN, -3, 2]` | refuse | ValueError naming NaN | `find_rainflow_ranges` ValueError (unrelated message); `find_reversals` returns `[nan, nan]` | yes |
| Pathological | Infinity inside `[0, inf, 1]` | refuse | ValueError naming infinity | as for NaN | yes |
| S-N | 14 classes, in air | Table 2-1 segments | difference -0.15339 % to 0 | difference -0.07672 % to +0.15362 % | 7 of 14 |
| S-N | 14 classes, seawater with CP | Table 2-2 segments | difference -0.15339 % to 0 | difference -0.07672 % to +0.15362 % | 7 of 14 |
| S-N | 14 classes, free corrosion | Table 2-3 | 0 (rounding) | 0 (rounding) | 14 of 14 |
| Miner | D air, 3 blocks | 0.685977 | 0.686568 (+0.08621 %) | 0.685515 (-0.06731 %) | no |
| Miner | Gaussian 1e5 seed 10, D air | 0.002426188463 | 0.002429406496 (+0.13264 %) | 0.002425680080 (-0.02095 %) | no |
| Miner | Gaussian 1e5 seed 10, E air | 0.003551821742 | 0.003551821742 | 0.003551821742 | yes |
| Miner | Gaussian 1e5 seed 10, F seawater with CP | 0.011393782445 | 0.011406690552 (+0.11329 %) | 0.011389194068 (-0.04027 %) | no |
| Miner | Gaussian 1e5 seed 10, F free corrosion | 0.016030631535 | 0.016030631535 | 0.016030631535 | yes |

Table 1. Matched cases, 45 of 64 agree (counting 9 of 9, pathological 6 of
8, S-N 28 of 42 class-environment pairs, Miner 2 of 5). "Agree" compares
digitalmodel with fatpack; the Reference column is the separate check
against the hand value. Rows marked "adapter" are produced by the script's
fatpack adapter, not by fatpack's kernel. Long histories outside the count:
Gaussian 3e5 points (seed 12, in the test: 99 829 cycles, all three
counters) and 1e7 points (seed 10, the timing history, compared outside the
timer; digitalmodel and fatpack only) also give identical tables. The
script's three-point counter covers the nine counting histories, the
two-point, monotonic and plateau histories and the 3e5 history, not the 1e7
history.
Random histories in MPa: Gaussian standard deviation 20, uniform on
[-50, 50], integers on [-5, 5]. S-N columns give the difference
N / N_hand - 1 over 8 stress ranges from 0.5 to 5 times an anchor stress:
the stress at which the first segment, extended where needed, reaches 1e7
cycles. In air that is the knee stress. With CP the knee is at 1e6 cycles,
so the anchor lies on the extrapolated first segment (F with CP:
10^((11.455 - 7) / 3) = 30.549 MPa, against 41.515 MPa on the curve at 1e7
cycles and 65.816 MPa at the knee); the grid still crosses the knee for
every class in both bilinear environments; free corrosion has no knee. Broadband Miner references: the script's three-point count with
the tabulated segments. Both mixed-segment totals miss the hand sum:
digitalmodel overstates and fatpack understates it. fatpack's counts on
digitalmodel's curve give digitalmodel's sum to 1e-12, so the differences
come from the curve only; against digitalmodel, fatpack is -0.15339 % for
D air and F with CP.

| Classes (each of air, CP) | m1 | d | digitalmodel, difference vs table | fatpack, difference vs table |
|---|---:|---:|---|---|
| B1, B2 | 4 | +0.00025 | -0.05755 % on segment 1, exact on 2 | exact on 1, +0.05758 % on segment 2 |
| C1, D, F, F3, W1 | 3 | +0.000666667 | -0.15339 % on segment 1, exact on 2 | exact on 1, +0.15362 % on segment 2 |
| F1, W3 | 3 | -0.000333333 | exact on 1, -0.07672 % on segment 2 | exact on 1, -0.07672 % on segment 2 |
| C, C2, E, G, W2 | 3 | 0 | exact | exact |

Table 2. Origin of the S-N differences. With k = log10(ND) (7 in air, 6
with CP), d = k + 5 (log a1 - k) / m1 - log a2 is the gap between the
intercept a second segment through the knee would need and the tabulated
log a2. At the fixed knee stress, fatpack's life relative to the tabulated
segments is 1 on segment 1 and 10^d on segment 2; digitalmodel multiplies
both by min(1, 10^-d) (#5433). In the first two rows fatpack matches
segment 1 and digitalmodel matches segment 2; in the F1, W3 row the two
programs agree with each other but not with segment 2. Example, D in air:
7 + 5 (12.164 - 7) / 3 = 15.606667, which rounds to 15.607 against the
tabulated 15.606. The gap is consistent with finite precision of the
tabulated intercepts; it does not establish that rounding log a2 alone
caused it. A continuous curve can hold both lines if the knee moves to
their intersection; the constraint here is the knee fixed at the tabulated
cycles. Free corrosion has one slope (m = 3) and no knee.

### Hand counts

- ASTM Fig. 6: the Sec. 5.4.4 table of the standard; both codes reproduce it.
- Constant and one-point histories: no point is a reversal, so no range
  exists; 0 cycles and Miner sum 0. On the fatpack side the adapter returns
  no cycle before fatpack's kernel is called (also for the empty history);
  a kernel that raises leaves those three results unchanged (test).
- Two points and monotonic: reversals are the two end points; the single
  range is a residue range, one half cycle: (10, 5) and (9, 4.5).
- Plateaus: plateaus collapse to one point, reversals 0, 5, -3, 2. Three-point
  test on (0, 5, -3): Y = 5 contains the start, X = 8 >= Y, count (5, 2.5)
  as a half cycle and drop 0. (5, -3, 2): X = 5 < Y = 8, no count. End:
  residue halves (8, 1) and (5, -0.5). The two range-5 halves have different
  means and are compared separately.
- Alternating +1, -1 (1 000 points, 999 ranges of 2): 499 closed cycles and
  one residue range, 499.5 cycles.
- Miner, D air: 2e5 x 120^3 / 10^12.164 + 1e6 x 60^3 / 10^12.164 +
  5e7 x 30^5 / 10^15.606 = 0.236904731 + 0.148065457 + 0.301006780 =
  0.685976968 (30 MPa is below the 52.63 MPa fatigue limit, second
  segment). With H = 0.384970188 above and L = 0.301006780 below the knee
  and q = 10^(2/3000), digitalmodel gives qH + L = 0.686568373 (+0.08621 %)
  and fatpack H + L/q = 0.685515260 (-0.06731 %). At 30 MPa the tabulated
  life is 166 109 215.21 cycles, fatpack's 166 364 398.09.
- Miner, broadband (Gaussian 1e5, seed 10): reversals counted by the
  three-point rule with half residues, then sum of n S^m / 10^log a by
  segment. D air 0.002094752694 + 0.000331435768 = 0.002426188463; F with
  CP 0.008402427403 + 0.002991355042 = 0.011393782445; E air
  0.003551821742; F free corrosion 0.016030631535.

### NaN on the registered counting paths

| Path (`COUNTING_PATHS`) | `[0, 5, NaN, -3, 2]` |
|---|---|
| `pylife_4pt` (`fatigue.rainflow.rainflow_count`) | ValueError |
| `pypi_rainflow` (adapter calls `rainflow.extract_cycles` itself) | one half cycle of 2.0 |
| `sigproc_astm`, `calm_buoy`, `fapps_counting`, `fapps_counter` | ValueError |
| `struct_fatigue` | NaN sample removed by design (code comment), then 5: 1, 8: 0.5 |

Table 3. Non-finite input on the seven registered counting paths. Not a
fatpack comparison; run because the NaN case was in the matched set. The
registry adapter does not call `TimeSeriesComponents.count_cycles`. The test
module calls that method directly and expects ValueError (fixed by #6086;
before it, the method gave the same half cycle as the adapter). The registry
sweep stays a separate strict xfail for the `pypi_rainflow` adapter.

## Timing

| Samples | digitalmodel `rainflow_count` (s) | fatpack exact reversals + kernel (s) | fatpack default, k = 64 (s) | fatpack exact / digitalmodel |
|---:|---:|---:|---:|---:|
| 1e4 | 0.0037096 | 0.0118482 | 0.0081113 | 3.19 |
| 1e5 | 0.0390013 | 0.1220011 | 0.0801328 | 3.13 |
| 1e6 | 0.4167027 | 1.7089223 | 1.1640298 | 4.10 |
| 1e7 | 11.329366 | 16.032650 | 15.334267 | 1.42 |

Table 4. Run time, Gaussian history (standard deviation 20 MPa, seed 10),
best of three runs up to 1e6 samples and one run at 1e7, Python 3.12 on a
32-thread Linux workstation, 23 December 2026. Ratios are computed from the
unrounded times. Order-of-magnitude indication only: one run, one machine;
the fatpack exact path includes the Python reversal function in the script.
The timed calls discard their results; `timing()` recomputes both
(range, mean, count) tables outside the timer and reports
`tables_identical`, true at all four lengths.

## Reproduce

```bash
uv run --no-project --python 3.12 --no-sources \
    --with 'assetutilities @ git+https://github.com/vamseeachanta/assetutilities.git@v0.2.1' \
    --with 'wkhtmltopdf==0.2' --with-editable '.[test]' --with fatpack==0.8.3 \
    python scripts/oss_pilots/fatpack_matched_cases.py --timing --long 1e7
```

Issues opened: #5965 (zero range gives non-zero damage in `fatigue_life`),
pinned as a strict xfail; #5966 (`count_cycles` accepts NaN), fixed on main
by #6086 and tested directly as a refusal. The `pypi_rainflow` registry
adapter still accepts NaN and is pinned as a strict xfail.
