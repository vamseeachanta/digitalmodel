# fatpack matched cases (pilot P15)

Batch c156, 23 December 2026. Follow-up to the fatigue scout
(`fatigue-pipe-geotech.md`, #5777) and its fatpack pilot (#5772). Decision
date 28 December 2026.

## Answer

**Keep digitalmodel's own rainflow counting, S-N curves and Miner damage.
Do not adopt fatpack for a production path.** Keep fatpack as the optional
cross-check counter already registered as `CROSS_CHECK_PATHS["fatpack_core"]`.

45 of 64 matched cases agree (digitalmodel and fatpack 0.8.3 to a relative
difference of 1e-9, or identical cycle tables). The 19 differences:

- 17 S-N and Miner cases: the knee convention. For 7 of 14 classes in air
  and in seawater with cathodic protection, fatpack's bilinear curve gives a
  second-segment life up to 0.15363 % longer than DNV-RP-C203 (2011)
  Tables 2-1 and 2-2. digitalmodel is never above the tabulated life (#5433)
  and at most 0.15363 % below it. This is not an error in digitalmodel.
- 2 counting cases (constant and one-point histories): digitalmodel emits one
  half cycle of range 0; the hand count and fatpack give no cycle. The count
  convention is declared in `fatigue/counting_contract.py`, but
  `fatigue_life` turns the zero range into damage 1.21e-24 (hand value 0):
  issue #5965.

A second digitalmodel defect was found by running the NaN case on every
registered counting path: `TimeSeriesComponents.count_cycles` accepts NaN and
returns one half cycle of 2.0 for `[0, 5, NaN, -3, 2]` (issue #5966).

Reasons for keeping digitalmodel's code:

1. Counting: identical (range, mean, count) tables on every finite history
   tried, including 1e7 samples. digitalmodel is 3.1 to 4.7 times faster
   than fatpack's exact path (Table 4). fatpack adds no independent value in
   production beyond the cross-check it already supplies.
2. Input checks: `rainflow_count` refuses NaN and infinity by name.
   fatpack's `find_reversals` returns NaN reversals without an error, and its
   `find_rainflow_ranges` fails later with an unrelated message.
3. S-N: fatpack's `BiLinearEnduranceCurve` holds one knee; built from log a1
   and the tabulated knee, its second segment exceeds the table by up to
   0.15363 % (D, F and five other classes). Reproducing the #5433 correction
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
- Agreement: identical (range, mean, count) tables for counting; relative
  difference at most 1e-9 for endurances and Miner sums.
- References: the ASTM E1049-85 Fig. 6 table, hand counts below and the
  tabulated DNV-RP-C203 (2011) segments in `fatigue/c203_sn_tables.py`.

## Results

| Group | Case | Reference (hand) | digitalmodel | fatpack | Agree |
|---|---|---|---|---|---|
| Counting | ASTM E1049 Fig. 6, `[-2, 1, -3, 5, -1, 3, -4, 4, -2]` | 3: 0.5, 4: 1.5, 6: 0.5, 8: 1, 9: 0.5 | same | same | yes |
| Counting | Gaussian, 1e3 points, seed 1 | | 338.5 cycles | 338.5, same table | yes |
| Counting | Gaussian, 1e4, seed 2 | | 3 351 | 3 351, same table | yes |
| Counting | Gaussian, 1e5, seed 10 | | 33 280 | 33 280, same table | yes |
| Counting | Uniform, 1e4, seed 3 | | 3 357.5 | 3 357.5, same table | yes |
| Counting | Integer-valued (ties), 1e4, seed 4 | | 3 225 | 3 225, same table | yes |
| Counting | Sine 0.1 Hz plus noise, 2e4, seed 7 | | 6 622 | 6 622, same table | yes |
| Counting | Random walk, 1e4, seed 5 | | 2 490 | 2 490, same table | yes |
| Counting | Alternating +1, -1, 1 000 points | 499 x 2: 1, plus 0.5 | 499.5 | 499.5, same table | yes |
| Pathological | Constant, 10 x 5.0 | no cycle | 0: 0.5 | no cycle | no (#5965) |
| Pathological | One point | no cycle | 0: 0.5 | no cycle | no (#5965) |
| Pathological | Two points (0, 10) | 10: 0.5 | 10: 0.5 | 10: 0.5 | yes |
| Pathological | Monotonic 0 to 9 | 9: 0.5 | 9: 0.5 | 9: 0.5 | yes |
| Pathological | Plateaus `[0, 5, 5, 5, -3, -3, 2, 2]` | 5: 1, 8: 0.5 | same | same | yes |
| Pathological | Empty | no cycle | no cycle | no cycle | yes |
| Pathological | NaN inside `[0, 5, NaN, -3, 2]` | refuse | ValueError naming NaN | `find_rainflow_ranges` ValueError (unrelated message); `find_reversals` returns `[nan, nan]` | yes |
| Pathological | Infinity inside `[0, inf, 1]` | refuse | ValueError naming infinity | as for NaN | yes |
| S-N | 14 classes, in air | Table 2-1 segments | -0.15343 % to 0 | -0.07672 % to +0.15363 % | 5 of 14 |
| S-N | 14 classes, seawater with CP | Table 2-2 segments | -0.15343 % to 0 | -0.07672 % to +0.15363 % | 5 of 14 |
| S-N | 14 classes, free corrosion | Table 2-3 | 0 (rounding) | 0 (rounding) | 14 of 14 |
| Miner | D air, 3 blocks | 0.685977 | 0.686568 (+0.0862 %) | 0.685515 (-0.0673 %) | no |
| Miner | Gaussian 1e5 seed 10, D air | | 2.429406e-03 | 2.425680e-03 (-0.1534 %) | no |
| Miner | Gaussian 1e5 seed 10, E air | | 3.551822e-03 | 3.551822e-03 | yes |
| Miner | Gaussian 1e5 seed 10, F seawater with CP | | 1.140669e-02 | 1.138919e-02 (-0.1534 %) | no |
| Miner | Gaussian 1e5 seed 10, F free corrosion | | 1.603063e-02 | 1.603063e-02 | yes |

Table 1. Matched cases, 45 of 64 agree (counting 9 of 9, pathological 6 of
8, S-N 24 of 42 class-environment pairs, Miner 2 of 5). Long histories
outside the count: Gaussian 3e5 points (seed 12, in the test) and 1e7 points
(seed 10, the timing history) also give identical tables. Random histories in
MPa: Gaussian standard deviation 20, uniform on [-50, 50], integers on
[-5, 5]. S-N columns give N / N_hand - 1 over 8 stress ranges from 0.5 to 5
times the stress at 1e7 cycles. In every broadband Miner case, fatpack's
counts on digitalmodel's curve give digitalmodel's sum to 1e-12; the
difference comes from the curve only.

| Class | log a1 (air) | log a2 (Table 2-1) | log a2 rebuilt from the knee | digitalmodel vs table | fatpack vs table |
|---|---:|---:|---:|---|---|
| B1, B2 | 15.117, 14.885 | 17.146, 16.856 | +0.00025 | first segment -0.0576 % | second segment +0.0576 % |
| C1, D, F, F3, W1 | 12.449 to 11.261 | 16.081 to 14.101 | +0.00067 | first segment -0.1534 % | second segment +0.1536 % |
| F1, W3 | 11.699, 10.970 | 14.832, 13.617 | -0.00033 | second segment -0.0767 % | second segment -0.0767 % |
| C, C2, E, G, W2 | | | 0 to rounding | 0 | 0 |

Table 2. Origin of the S-N differences: rounding of log a2 to three decimals
in DNV-RP-C203 (2011) Tables 2-1 and 2-2. A one-knee curve cannot hold both
tabulated intercepts; digitalmodel lowers the knee cycles so the life is not
above either segment (#5433), fatpack keeps the first segment.

### Hand counts

- ASTM Fig. 6: the Sec. 5.4.4 table of the standard; both codes reproduce it.
- Constant and one-point histories: no point is a reversal, so no range
  exists; 0 cycles and Miner sum 0.
- Two points and monotonic: reversals are the two end points; the single
  range is a residue range, one half cycle (10 and 9).
- Plateaus: plateaus collapse to one point, reversals 0, 5, -3, 2. Three-point
  test on (0, 5, -3): Y = 5 contains the start, X = 8 >= Y, count 5 as a half
  cycle and drop 0. (5, -3, 2): X = 5 < Y = 8, no count. End: residue ranges
  8 and 5 as half cycles. Total 5: 1.0 cycle, 8: 0.5 cycle.
- Alternating +1, -1 (1 000 points, 999 ranges of 2): 499 closed cycles and
  one residue range, 499.5 cycles.
- Miner, D air: 2e5 x 120^3 / 10^12.164 + 1e6 x 60^3 / 10^12.164 +
  5e7 x 30^5 / 10^15.606 = 0.236877 + 0.148067 + 0.301033 = 0.685977
  (30 MPa is below the 52.63 MPa fatigue limit, second segment).

### NaN on the registered counting paths

| Path (`COUNTING_PATHS`) | `[0, 5, NaN, -3, 2]` |
|---|---|
| `pylife_4pt` (`fatigue.rainflow.rainflow_count`) | ValueError |
| `pypi_rainflow` (`TimeSeriesComponents.count_cycles`) | one half cycle of 2.0 (#5966) |
| `sigproc_astm`, `calm_buoy`, `fapps_counting`, `fapps_counter` | ValueError |
| `struct_fatigue` | NaN sample removed by design (code comment), then 5: 1, 8: 0.5 |

Table 3. Non-finite input on the seven registered counting paths. Not a
fatpack comparison; run because the NaN case was in the matched set.

## Timing

| Samples | digitalmodel `rainflow_count` (s) | fatpack exact reversals + kernel (s) | fatpack default, k = 64 (s) | fatpack exact / digitalmodel |
|---:|---:|---:|---:|---:|
| 1e4 | 0.0030 | 0.0091 | 0.0057 | 3.1 |
| 1e5 | 0.025 | 0.094 | 0.063 | 3.8 |
| 1e6 | 0.23 | 1.10 | 0.61 | 4.7 |
| 1e7 | 3.24 | 10.91 | 7.16 | 3.4 |

Table 4. Run time, Gaussian history (standard deviation 20 MPa, seed 10),
best of three runs up to 1e6 samples and one run at 1e7, Python 3.12 on the
second reader's cloud sandbox. Order-of-magnitude indication only; the
fatpack exact path includes the Python reversal function in the script.
At 1e7 samples the two (range, mean, count) tables are identical.

## Reproduce

```bash
uv run --no-project --python 3.12 --no-sources \
    --with 'assetutilities @ git+https://github.com/vamseeachanta/assetutilities.git@v0.2.1' \
    --with 'wkhtmltopdf==0.2' --with-editable '.[test]' --with fatpack==0.8.3 \
    python scripts/oss_pilots/fatpack_matched_cases.py --timing --long 1e7
```

Issues opened: #5965 (zero range gives non-zero damage in `fatigue_life`),
#5966 (`count_cycles` accepts NaN). Both are pinned as strict xfail tests in
the test module.
