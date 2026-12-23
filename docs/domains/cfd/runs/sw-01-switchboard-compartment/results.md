# SW-01 results

Written by `reduce.py` from `results.json`; README.md explains the case. Calculation comparison with IEC TR 60890, not a comparison with measurements. Values are means over the last 500 iterations as intended; these runs did not record the window endpoints, so the alignment is not verified; ± is half the range over that window.

| Quantity | Coarse | Medium | Fine |
|---|---:|---:|---:|
| Cells | 100 776 | 211 640 | 402 948 |
| Air rise at 0.25 h (K) | 6.988 ± 0.074 | 6.780 ± 0.056 | 6.871 ± 0.037 |
| Air rise at 0.5 h (K) | 10.787 ± 0.087 | 10.519 ± 0.058 | 10.444 ± 0.033 |
| Air rise at 0.75 h (K) | 15.783 ± 0.190 | 15.141 ± 0.095 | 15.233 ± 0.037 |
| Air rise at 0.9 h (K) | 19.260 ± 0.208 | 18.795 ± 0.161 | 18.672 ± 0.055 |
| Air rise at 0.975 h (K) | 21.032 ± 0.251 | 20.545 ± 0.135 | 20.888 ± 0.162 |
| Mean air rise (K) | 11.500 | 11.200 | 11.249 |
| Bar mean rise (K) | 52.428 | 52.740 | 53.140 |
| Bar maximum rise (K) | 54.782 | 55.180 | 55.616 |
| Outer loss, integrated flux (W) | not recorded | not recorded | not recorded |
| Heat balance, integrated flux (%) | not recorded | not recorded | not recorded |
| Outer loss, patch-mean estimate (W) | 146.10 | 143.93 | 145.30 |
| Heat balance, patch-mean estimate, not a gate (%) | +0.73 | -0.77 | +0.17 |
| Bar heat radiated (share) | 0.481 | 0.484 | 0.491 |
| Radiation closure (W) | -1.65 | -2.22 | -0.03 |
| y+ mean / max, bars | 5.6 / 7.5 | 4.9 / 6.8 | 4.2 / 5.9 |
| Run complete (finished, iterations, final window) | not verified (no window record) | not verified (no window record) | not verified (no window record) |
| Solver wall time (s), 4 ranks | 506 | 860 | 2413 |

Table 1. Grid study at 145.05 W.

| IEC TR 60890 item | Value |
|---|---:|
| A_e (m²) | 2.664 |
| k (read from Figure 3) | 0.2636 ± 0.01 |
| x; d; c (c assumed) | 0.804; 1.00; 1.3185 |
| Δt_0.5 (K) | 14.41 (13.87 to 14.96) |
| Δt_1.0 (K) | 19.01 |
| Fine grid against Δt_0.5; against Δt_1.0 | -27.5 %; +9.9 % |

Table 2. Calculation and comparison.

| Quantity | Behaviour | U grid (%) | U iteration (%) | U numerical (%) |
|---|---|---:|---:|---:|
| air rise at 0.5 h (K) | monotonic | 1.54 | 0.32 | 1.57 |
| air rise at 0.975 h (K) | oscillatory | 1.16 | 0.78 | 1.40 |
| air rise at 0.75 h (K) | oscillatory | 2.11 | 0.24 | 2.12 |
| air mean rise (K) | oscillatory | 1.33 | 0.13 | 1.34 |
| bar mean rise (K) | divergent | not established | 0.07 | not established |
| bar max rise (K) | divergent | not established | 0.19 | not established |

Table 3. Numerical uncertainty, fine grid.

| Coarse-grid case | Power (W) | Rise 0.5 h (K) | Rise 0.975 h (K) | Bar mean rise (K) | Against IEC 0.5 h / 1.0 h | Heat balance, patch-mean estimate, not a gate (%) |
|---|---:|---:|---:|---:|---:|---:|
| base | 145.05 | 10.79 | 21.03 | 52.4 | -25.2 % / +10.7 % | +0.73 |
| bar emissivity 0.1 | 145.05 | 13.12 | 28.39 | 73.6 | -9.0 % / +49.4 % | +2.67 |
| bar emissivity 0.9 | 145.05 | 10.08 | 17.94 | 42.9 | -30.1 % / -5.6 % | +0.84 |
| 1600 A (power x 1.638) | 237.64 | 16.82 | 31.54 | 77.6 | -21.5 % / +11.6 % | +1.28 |

Table 4. Sensitivity, coarse grid.

Checks on the fine grid: runs_complete = None; runs_complete_note = not verified: the stored results have no window record, so equal sample counts cannot show that every monitor ends at the last iteration; passes that depend on complete runs are withheld; mid_height_rise_against_iec_pct = -27.55; mid_height_rise_within_limit = False; numerical_uncertainty_mid_height_pct = 1.57; numerical_uncertainty_within_limit = None; heat_balance_pct_all_grids = None; heat_balance_within_limit = None; heat_balance_note = not established: the reduction of these runs used patch-mean temperatures, and their per-face wallHeatFlux histories were not kept, so the integrated exterior flux cannot be recovered; the patch-mean estimates (heat_balance.estimate_from_patch_means_pct) do not bound the actual error.
