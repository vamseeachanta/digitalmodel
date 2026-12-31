# Wave number lookup tables (P14 module 22)

**All 383,969 cells pass the declared checks.** The largest relative
dispersion residual is 9.0e-16 in still water and 6.95e-14 on a uniform
current. All eight solvers meet the 1e-9 limit on the comparison grid.
The 425 failures in the original sweep disappeared after the fixes below.
The 18 recorded Deckhand cases agree on all seven compared quantities
and the depth regime.

Run `python scripts/lookup/build_wave_number_table.py` to rebuild
[`summary.json`](summary.json) and the CSV, Parquet and metadata files in
`reports/lookup/wave_number/`. Build and lookup times depend on the host.

## What each table is

| Table | Axes (range) | Function | Cells |
|---|---|---|---|
| `dispersion` | period T 0.1 to 90,000 s (466 values), depth h 0.01 to 12,000 m (536) | `long_wave_limits.wavenumber` at g = 9.80665 | 249,776 |
| `universal` | log10 s, s = omega^2 h / g, from -12 to 7 (8,077) | the same, solved at h = 1 m | 8,077 |
| `current` | current U -3 to +3 m/s (66), T 0.5 to 30 s (82), h 1 to 3,000 m (22) | `wave_loads.theory.apparent_period`, uniform current | 119,064 |
| `solvers` | the base T and h grid (86 by 82) | the eight solvers listed below | 7,052 |

The dispersion axes span the recorded Deckhand limits. The underlying
`wavenumber` solver also accepts infinite depth for deep water. It requires
finite normal values for omega²/g, omega² h/g at finite depth, and k. The
current table uses wind-sea and swell periods. Its current range of 3 m/s
either way is our choice, because the module states none.

Columns of `dispersion`: `k` (rad/m), `L` (m), `c` (m/s), `kh`, `s`,
`h_over_L`, `L_over_L0` (L0 = g T^2 / (2 pi)), `L_over_Ls` (Ls = T sqrt(g h)),
`log10_k` and `residual` = |omega^2 - g k tanh(k h)| / omega^2. The flags are
`deep` (h/L > 1/2) and `shallow` (h/L < 1/20), the tool's regime labels. There
are 82,911 deep cells and 124,382 shallow cells. The flags are attached after
the sweep: each boundary is a curve h ~ T^2, and midpoint refinement could
follow it only by filling the whole plane.

`current`: `k`, `L`, `T_app` (the period in the frame moving with the current),
`sigma` = 2 pi / T_app, `k_still` (no current), `L_over_L_still`, `residual` =
|sigma^2 - g k tanh(k h)| / sigma^2, and the flag `blocked`. A blocked cell
(22,910 of them) is NaN, where the module refuses the cell because the current
blocks the wave. Refinement runs on that flag, so the table finds the blocking
boundary.

## How to read the tables

- **Use `universal` for k and L.** Linear dispersion depends only on
  s = omega^2 h / g, so one axis holds every period, depth and gravity.
  `lookup_wave(table, T, h, g=9.80665)` interpolates log10(k h) linearly in
  log10 s. Both limits are straight lines in those coordinates. Over 2,000
  random points in the tool's range, k is within 1.6e-10 (median) and 1.2e-7
  (max) of a direct call.
- **`dispersion` is the review table.** It shows every T and h directly,
  together with the regime flags. Interpolated log10 k from it is within 1.3e-4
  (median) and 6.7e-3 (max) of a direct call, so do not use it for k.
- **Current.** `lookup_current(current, universal, U, T, h)` takes the
  still-water k from `universal` and divides it by the interpolated
  L / L_still. Over 500 unblocked samples that passed the grid checks,
  before the 1% dispersion check, the relative errors are
  2.95e-4 (median), 8.87e-3 (p99) and 1.83e-2 (max). Interpolating k itself
  gives 2.93e-3, 2.73e-2 and 6.77e-2. Both experiments use seed 2211.
- Check `result.trusted` before using a lookup. Both lookup functions flag
  estimates when k / 1.01 and 1.01 k fail to bracket the rising branch of
  the dispersion relation. Use the direct cell in that case. The check
  flagged four of the 500 current samples. A clamped universal coordinate
  appears in `outside_grid` even on a current lookup. A cell spanning the
  blocking boundary has `"blocked"` in `flag_boundary`. Use `current_cell`
  there. If a discrete search misses a propagating root, the cell raises
  `ValueError` when the peak frequency contradicts the reported block.

## Invariants

On every cell of `dispersion`:

1. no NaN in k, L, c, kh, L/L0, L/Ls, residual;
2. k falls as T rises (fixed h), with no tolerance;
3. k falls as h rises (fixed T), and L rises with h. Both allow relative
   roundoff of 2 × 2^-52. Without this allowance, 4,675 k comparisons and
   4,262 L comparisons reverse in deep water.
4. L rises with T;
5. residual |omega^2 - g k tanh(k h)| <= 1e-9 omega^2;
6. 0 < L/L0 <= 1 and 0 < L/Ls <= 1: a wave in finite depth is shorter than
   both limits;
7. L/L0 rises with h and falls with T. L/Ls does the reverse;
8. **deep-water limit:** L/L0 >= tanh(s). This follows from k >= k0 =
   omega^2 / g, so k h >= s and L/L0 = tanh(k h) >= tanh(s). The bound tends to
   1 as s grows;
9. **shallow-water limit:** L/Ls >= sqrt(1 - s/3) where s < 3. With x = k h,
   x tanh x = s and x coth x <= 1 + x^2/3, so x^2 <= s / (1 - s/3). The bound
   tends to 1 as s falls. To see the coth inequality, differentiate
   (1 + x²/3) sinh x - x cosh x. Its derivative is x(x cosh x - sinh x)/3,
   non-negative for x >= 0 since the bracket starts at zero and has
   derivative x sinh x.

Bounds 8 and 9 use only the inputs. At the ends of the depth range: at
h = 12,000 m and T <= 60 s, 1 - L/L0 peaks at 4.42e-12. At h = 0.01 m and
T >= 10 s, 1 - L/Ls peaks at 6.71e-5 (about s/6).

`universal` has the same residual and limit bounds, with kh rising, L/L0
rising and L/Ls falling as s rises. At s = 1e-12, L/Ls = 1 - 1.7e-13. At
s = 1e7, L/L0 = 1.

`current`:

1. (omega - k U)^2 = g k tanh(k h) to 1e-9 (as sigma^2), and sigma = omega - k U
   to 1e-12;
2. k falls as U rises (a following current lengthens the wave);
3. T_app > T for U > 0 and T_app < T for U < 0. At U = 0, T_app = T and
   k = k_still;
4. blocking does not undo as U falls or as T falls;
5. **deep-water blocking bound.** In deep water omega = sqrt(g k) + k U, whose
   largest value for U < 0 is g / (4 |U|). A wave with U < -g / (4 omega) is
   therefore always blocked, at any depth, because tanh < 1 only lowers that
   largest value. Where the blocking wave number g / (4 U^2) is deep
   (k h >= 10), the check allows a relative margin of 1e-6 on the
   unblocked side and 1e-9 on the blocked side. For a reported block
   with a weaker opposing current, the cell also checks the finite-depth
   peak of sqrt(g k tanh(k h)) + k U. In q = |U| sqrt(k/g), only 0 < q < 1
   can give positive frequency.

`solvers`: every solver's k is finite and meets its own relation
|omega^2 - g k tanh(k h)| <= 1e-9 omega^2. That means g = 9.81 for `wave_tank`
and `forward_speed`, as their docstrings state, and 9.80665 for the others.

## Solver and input checks

Each solver passed 7,052 comparisons. The largest residual was 1.00e-10
for `motion_forecast.reconstruct.wavenumber`. The remaining seven were
below 1.1e-15. The original sweep at `a218f3e1` used absolute stopping
tolerances that lost relative accuracy at long periods.

| Solver | Original failures | Original maximum | Fix |
|---|---|---|---|
| `solve_dispersion` and its `wind_energy` caller | 184 each | 8.14e-6 | #6389, #6537 |
| Capytaine screening | 22 | 2.31e-8 | #6390, #6578 |
| `forward_speed.wave_number` | 35 | 7.15e-8 | #6391, #6592 |

All 19 input probes in `summary.json` gave the expected outcome. The
underlying solvers now reject out-of-range wave numbers (#6392), booleans
(#6393), non-finite current (#6394) and invalid forecast depths (#6395).
The table functions require finite real coordinates. T, h and g are
positive. Current and log10 s may be negative or zero.

## Hand checks

These are independent of the module's Newton solve. Each one is bisection on
x tanh x = s (300 halvings), or a closed form. g = 9.80665 m/s2,
omega = 2 pi / T, s = omega^2 h / g, k = x / h, L = 2 pi / k. Every hand cell
is a node of the table, and `summary.json` (`hand_checks`) compares each one.
The largest relative difference is 1.5e-10.

| Cell | omega (rad/s) | s | x = k h | k (rad/m) | L (m) | Table k |
|---|---|---|---|---|---|---|
| H1 T 10 s, h 50 m | 0.6283185307 | 2.012839125 | 2.077050032 | 0.04154100063 | 151.252623 | 0.04154100063 |
| H2 T 8 s, h 10 m | 0.7853981634 | 0.6290122265 | 0.8864112882 | 0.08864112882 | 70.88340808 | 0.08864112882 |
| H3 T 12 s, h 30 m | 0.5235987756 | 0.8386829686 | 1.064933641 | 0.03549778802 | 177.0021643 | 0.03549778802 |
| H4 T 10 s, h 3 m | 0.6283185307 | 0.1207703475 | 0.3546722133 | 0.1182240711 | 53.14641298 | 0.1182240711 |
| H5 T 5 s, h 100 m (deep) | 1.256637061 | 16.102713 | 16.102713 | 0.1610271300 | 39.01942057 | 0.1610271300 |
| H6 T 3600 s, h 4000 m (shallow) | 0.001745329252 | 0.001242493287 | 0.03525631935 | 8.814079837e-6 | 712,857.77 | 8.814079837e-6 |

- H1 equals the worked case in the `solve_dispersion` docstring (issue #5056:
  k 0.041541, L 151.25 m).
- H2 is the Deckhand spot check below.
- H4 is the transitional-depth case of Coastal Engineering Manual Example
  Problem II-1-1 (T = 10 s, d = 3 m). The manual prints d/L = 0.05641 and
  L = 53.2 m with g = 9.8 and table interpolation. The table gives h/L = 0.05645
  and L = 53.146 m. The differences are 0.067% and 0.10%.
- H5, deep water: k = omega^2 / g = 1.579137 / 9.80665 = 0.16102713. Here
  1/tanh(s) - 1 = 2.1e-14, so L/L0 = 1 - 2.07e-14, and the table gives the
  same.
- H6, shallow water: k_s = omega / sqrt(g h) = 0.0017453 / 198.057 =
  8.812255e-6, and k_s (1 + s/6) = 8.814079e-6.
- H7 and H8, current, deep water (h 3000 m, k h > 380). Write omega = sqrt(g k)
  + k U and q = sqrt(k); then U q^2 + sqrt(g) q - omega = 0. T 5 s, U +1 m/s:
  q = (-3.131557 + sqrt(9.80665 + 5.026548)) / 2 = 0.3599160, so
  k = 0.1295395 and T_app = 5.574660 s. T 5 s, U -0.5 m/s: k = 0.1857024 and
  T_app = 4.655976 s. Deep-water blocking for T 5 s is at U = -1.951 m/s.

## Deckhand MCP tool check

The tool `wave_number` (server aceengineer 1.0.0, commit c6f946f, a JavaScript
port of `long_wave_limits.wavenumber`) was called on the live service at 18
cells. Sixteen are table nodes: round cells, the CEM depth and the four corners
of the tool's limits, 0.1 and 90,000 s by 0.01 and 12,000 m. The other two
repeat T 10 s, h 20 m at g = 9.7 and 9.9 m/s2. The answers are in
`tests/lookup/data/wave_number_deckhand_cells.json`, and the test compares
them with a direct call.

- The recorded k, L, c, kh, h/L, L/L0 and L/Ls match the rebuilt values
  exactly in all 18 cases. All 18 regime labels agree.
- At T = 8 s and h = 10 m, k = 0.08864112882243125 rad/m.

## Sources (values only)

- The [TU Delft Coastal Codebook, 2a](https://github.com/Coastal-Dynamics/CoastalCodebook/blob/e521910fa5958585637424047733b814289b759a/notebooks/2a_pre_knowledge_waves.ipynb)
  confirms the dispersion relation, both wavelength limits and the 1/2
  and 1/20 cutoffs from Bosboom and Stive, *Coastal Dynamics*, Appendix A.
- The [NOAA WAVEWATCH III manual](https://github.com/NOAA-EMC/WW3/blob/9fd3c70ae764da870bbe413d886e204c13a9cd26/manual/eqs/intro.tex#L33-L38)
  confirms the intrinsic dispersion and Doppler equations. Maximising
  the deep-water frequency above gives U/C0 = -1/4. Independent confirmation
  from the cited Chawla and Kirby experiment is not established.
- The NIST CODATA 2022 dataset distributed with SciPy gives standard
  gravity 9.80665 m/s² exactly. The original 1901 CGPM resolution was
  not independently checked.
- The original checks cited USACE Coastal Engineering Manual EM 1110-2-1100
  (2002), Part II-1, equations II-1-8 through II-1-15 and II-1-18,
  Table II-1-1 and Example II-1-1. The official edition was unavailable
  for this review. The exact clause references and printed H4 values
  are not independently established.
