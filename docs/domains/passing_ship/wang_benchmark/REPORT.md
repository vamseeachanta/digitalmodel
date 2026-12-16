# Passing-ship cross-check for #4672

**PassingShipCalculator fails all six numerical comparisons.** The two
parallel passages use the same generic hulls. The differences persist when
the reference is evaluated by direct double integration. This check leaves
the production model unchanged.

## Results

Peaks are absolute sampled maxima in kN for surge and sway and kN·m for yaw.
Positive bias means the calculator peak is higher. RMS and worst error use
the signed time histories at matching times, without shifting or fitting.

| Depth | Component | Wang peak | Calculator peak | Peak bias | RMS error | Worst error | Result |
|---|---|---:|---:|---:|---:|---:|:---:|
| Infinite | Surge | 7.848 | 32.872 | +318.879% | 135.417% | 318.879% | FAIL |
| Infinite | Sway | 25.659 | 53.740 | +109.440% | 39.540% | 109.440% | FAIL |
| Infinite | Yaw | 1030.472 | 1661.706 | +61.257% | 72.450% | 151.982% | FAIL |
| 12 m | Surge | 38.894 | 32.872 | -15.485% | 10.968% | 21.256% | FAIL |
| 12 m | Sway | 95.199 | 53.740 | -43.550% | 16.142% | 43.550% | FAIL |
| 12 m | Yaw | 3427.533 | 1661.707 | -51.519% | 42.135% | 95.144% | FAIL |

For reference samples `r` and calculator samples `c`, let `P = max(abs(r))`.
Peak bias is `max(abs(c))/P - 1`. RMS and worst error are the root mean square
and maximum absolute value of `(c - r)/P`. This common denominator keeps the
zero crossings in the comparison. A component passes if the absolute value
of each unrounded metric is at most **0.001%** (1e-5). This numerical
tolerance allows ten times the reference integrator's 1e-6 relative target.
It applies to implementations of the same equations only.

## Reproduction

The moored hull has length 160 m, beam 20 m and draft 8 m. The passing
hull has length 120 m, beam 15 m and draft 6 m. Both use a coefficient
of 0.8, giving parabolic sectional areas with maxima of 128 and 72 m².
Centreline separation is 48 m, speed is 4 m/s, density is 1025 kg/m³ and
current is zero. Sample 0 through 160 s every 2.5 s (65 samples).
Stagger is `4(t - 80)` m, positive ahead. The hulls are abeam at 80 s.

The reference uses [Wang (1975)](https://doi.org/10.1061/AWHCAR.0000283)
as given by [Varyani, Krishnankutty and Vantorre (2003), Eqs. (2.4)–(2.9) and (2.13)–(2.14)](https://www.zaidan.info/seikabutsu/2003/00574/contents/0479.htm).
The formulas were checked against an independent in-house calculation.
The table uses the existing [scalar port](../../hydrodynamics/wang-passing-ship-forces.md)
of the 2016 VBA method with all five outer panels included. No macros ran.
Infinite depth uses one kernel. Finite depth uses 21 images at vertical
offsets `2nh` for `n = -10 … 10`, with lateral loads projected along the
physical separation. The test also integrates the original double integral
with 48 Gauss–Legendre nodes per hull. Both the scalar and vectorized
Wang paths agree with that calculation within 1.4e-9 of peak at every sample.
That agreement measures quadrature accuracy for a fixed image count.
It does not verify an unmodified executable or validate the loads experimentally.

At 12 m depth, both implementations and the quadrature share the same
21-image cutoff. Extending the quadrature to 401 images (`n = -200 … 200`)
changes the histories by up to **1.42% for surge, 0.261% for sway and
0.073% for yaw**, each relative to its 21-image peak. These differences
exceed the 0.001% implementation tolerance. They measure sensitivity to
truncation and give no bound on the remaining infinite-series error.

The infinite-depth calculator uses a common factor of 2/3 where the Wang
integrals use 1/(2π) for surge and 1/π for sway. These ratios explain the
surge and sway biases. The calculator's yaw integrand uses `x S′(x)` where
Wang uses `x S′(x) + S(x)`. At finite depth the calculator multiplies deep
loads by a correction factor. Its effect here is less than 0.001%, while
the image sum changes both shape and magnitude.

Run from the repository root in the test environment.

```sh
python -m pytest -q -s -rx tests/hydrodynamics/passing_ship/test_wang_cross_check.py
```

The regression tests check the reference paths, sample grid and printed
rows. The six numerical agreement tests are strict expected failures.
Run with `--runxfail` to enforce the tolerance directly. A changed row or
an unexpected pass requires reviewing the comparison.

## Remaining work

- **SMath (2025) and Fortran (2006)** — No attributable formulas or
  reproducible generic outputs were available for these implementations.
  Repeat both depth cases with each. The direct integral is a numerical
  control and does not establish either implementation's results.
- **[Kriebel (2010), pp. 659–668](https://doi.org/10.1061/41098(368)68)** —
  The published experiment uses perpendicular passage. Preparation and
  response analysis reject 90° tracks. A comparison needs a perpendicular
  model, a traceable measured series or digitized figure with its time and
  sign conventions, and a separate tolerance based on experimental and
  digitization uncertainty. No experimental score is reported.
