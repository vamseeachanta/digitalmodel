# Wave number lookup tables (P14 module 22)

**Answer.** 383,969 cells in four tables. The wave number function that the
Deckhand tool `wave_number` ports
(`hydrodynamics.diffraction.long_wave_limits.wavenumber`) and the current solve
(`wave_loads.theory.apparent_period`) keep every invariant in every cell. The
worst dispersion residual is 8.0e-16 without current and 6.9e-14 with current.
The repository has seven other dispersion solvers. Three of them break the
1e-9 residual at long periods, all through an absolute stopping tolerance:
`solve_dispersion` (and `wind_energy.waves.wave_number`, which calls it),
capytaine screening and `forward_speed.wave_number`. That gives 425 breaks, in
issues #6389, #6390 and #6391. Unusual-input probes found #6392 (NaN or
ZeroDivisionError outside floating-point range), #6393 (booleans read as
numbers), #6394 (`apparent_period` reports a NaN current as blocking) and #6395
(`motion_forecast` reads a NaN, zero or negative depth as deep water). The
Deckhand tool matches the table at 18 cells to within 3.3e-16 and gives the
same regime label in all 18.

Build: `python scripts/lookup/build_wave_number_table.py` (about 45 s). Tables
go to `reports/lookup/wave_number/` (CSV, Parquet, meta JSON; not in git). The
numbers in this file are in [`summary.json`](summary.json).

## What each table is

| Table | Axes (range) | Function | Cells |
|---|---|---|---|
| `dispersion` | period T 0.1 to 90,000 s (466 values), depth h 0.01 to 12,000 m (536) | `long_wave_limits.wavenumber` at g = 9.80665 | 249,776 |
| `universal` | log10 s, s = omega^2 h / g, from -12 to 7 (8,077) | the same, solved at h = 1 m | 8,077 |
| `current` | current U -3 to +3 m/s (66), T 0.5 to 30 s (82), h 1 to 3,000 m (22) | `wave_loads.theory.apparent_period`, uniform current | 119,064 |
| `solvers` | the base T and h grid (86 by 82) | the eight solvers listed below | 7,052 |

The T and h ranges are the input limits of the Deckhand tool. The module
accepts any omega > 0 and depth > 0, including `math.inf` for deep water. The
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
  L / L_still. Over 500 random unblocked points it is within 3.0e-4 (median),
  8.9e-3 (p99) and 1.8e-2 (max). Interpolating k itself gives 2.9e-3, 2.7e-2
  and 6.8e-2. Near blocking `result.flag_boundary` is `["blocked"]`; call
  `apparent_period` there. A direct call takes about 130 microseconds.
- A direct `dispersion_cell` call takes 2 to 3 microseconds, and a `universal`
  lookup about 10. The tables exist for review, plots and the invariant
  record, not for speed.

## Invariants

On every cell of `dispersion`:

1. no NaN in k, L, c, kh, L/L0, L/Ls, residual;
2. k falls as T rises (fixed h), with no tolerance;
3. k falls as h rises (fixed T), and L rises with h. Both allow 2 ulp: in deep
   water k no longer depends on h, and the solve returns omega^2 / g to within
   2 ulp. With no allowance, 4,675 deep-water neighbour pairs would break the
   check by 1 or 2 ulp;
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
   tends to 1 as s falls.

Bounds 8 and 9 use only the inputs. At the ends of the depth range: at
h = 12,000 m and T <= 60 s, 1 - L/L0 is at most 4.4e-12. At h = 0.01 m and
T >= 10 s, 1 - L/Ls is at most 6.7e-5 (about s/6).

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
   (k h >= 10), a wave with U > -g / (4 omega) is never blocked.

`solvers`: every solver's k is finite and meets its own relation
|omega^2 - g k tanh(k h)| <= 1e-9 omega^2. That means g = 9.81 for `wave_tank`
and `forward_speed`, as their docstrings state, and 9.80665 for the others.

## Breaks and issues

| Solver | Breaking cells | Worst residual (T, h) | Where | Issue |
|---|---|---|---|---|
| `subsea.pipeline.free_span.wave_velocity.solve_dispersion` (default tol 1e-8) | 184 | 8.1e-6 (90,000 s, 0.016 m) | T >= 1,585 s, h <= 40 m | #6389 |
| `wind_energy.waves.wave_number` (calls the above) | 184 | 8.1e-6 | same | #6389 |
| `hydrodynamics.capytaine.screening.finite_depth_wave_number` | 22 | 2.3e-8 (86,400 s, 12,000 m) | T >= 31,623 s, h >= 500 m | #6390 |
| `hydrodynamics.parametric_hull_analysis.forward_speed.wave_number` | 35 | 7.1e-8 (79,433 s, 6,000 m) | T >= 19,953 s, h >= 158 m | #6391 |
| `long_wave_limits.wavenumber`, `wave_loads.theory.wave_number` (tol 1e-13), `wave_tank.dispersion_wavenumber`, `motion_forecast.reconstruct.wavenumber` | 0 | 5.6e-16, 5.4e-16, 5.4e-16, 1.0e-10 | | |

All three breaks have the same cause: a stopping test that is absolute in k or
in k h, which becomes loose where k is small. Wind-sea and swell periods are
not affected. At the worst `solve_dispersion` cell, k is 4.1e-6 (relative) off
the exact root.

Unusual inputs to `long_wave_limits.wavenumber` (the `probes` list in
`summary.json`):

- refused with `ValueError`: NaN, zero, negative and infinite omega; NaN, zero
  and negative depth; NaN gravity;
- accepted as documented: `math.inf` depth (deep water), and NumPy integer and
  float32 inputs;
- not refused: `True` as omega, depth or gravity is read as 1 (#6393); omega =
  1e160 or omega^2 h / g past overflow gives NaN; omega = 1e-200 raises
  ZeroDivisionError (#6392).

In `apparent_period`, a NaN current is reported as blocking and `True` is read
as 1 m/s (#6394, #6393). The table's own cell functions and `lookup_wave` and
`lookup_current` refuse NaN, infinite, zero, negative and boolean inputs.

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
  and L = 53.146 m, which agree to the precision of the printed value.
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

- k, L, c, kh, h/L, L/L0 and L/Ls agree to within 3.3e-16 (relative). k is
  bit-identical in 16 of the 18 cells and 1 ulp off in the other 2.
- The depth regime label agrees in all 18 cells.
- The tool refuses booleans and non-finite input through its JSON schema, and
  its range ends far inside the floating-point limits of #6392.
- One call through the MCP connector (T 8 s, h 10 m) returned the same k,
  0.08864112882243125.

## Sources (values only)

| Value | Source 1 | Source 2 | Status |
|---|---|---|---|
| omega^2 = g k tanh(k h); L0 = g T^2 / (2 pi) | USACE Coastal Engineering Manual EM 1110-2-1100 Part II-1 (2002), Eq. II-1-8 to II-1-15 | Bosboom and Stive, *Coastal Dynamics* (TU Delft Open), Appendix A | confirmed |
| deep h/L > 1/2 (kh > pi), shallow h/L < 1/20 (kh < pi/10) | CEM Part II-1, Table II-1-1 | Bosboom and Stive, Appendix A | confirmed |
| shallow-water celerity sqrt(g h) | CEM Part II-1, Eq. II-1-18 | the limit tanh kh = kh, Bosboom and Stive, Appendix A | confirmed |
| g = 9.80665 m/s2 | BIPM, 3rd CGPM (1901), Resolution 2 (980.665 cm/s2) | NIST CODATA listing (exact) | confirmed |
| deep-water blocking at U/C0 = -1/4 (U = -g / (4 omega)) | derived above | one secondary statement (Chawla and Kirby experiments, ICCE paper) | assumed |
| CEM Example II-1-1, d/L = 0.05641 | CEM Part II-1, pp. II-1-10 to 11 | none | assumed (used only as a check) |

The official USACE PDF refused automated download (HTTP 403). The CEM values
were read from a mirror of that public-domain manual and agree with the TU
Delft text.
