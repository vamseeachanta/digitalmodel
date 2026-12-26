# Forecast error vs lead time against a nonlinear reference (#1357)

`error_vs_lead` in `reference_compare.py` compares the linear
`surface_elevation` forecast with a reference surface record at one point and
reports the normalized RMS error (`nrmse = rms(error) / sqrt(m0)`) per
lead-time bin. This page records the result for one closed-form nonlinear
reference.

## Reference used

The reference is the deep-water third-order Stokes regular wave. A HOS-class
solver converges to this solution for a regular sea:

- `eta = a {[1 + (ka)^2/8] cos th + (ka/2) cos 2th + (3/8)(ka)^2 cos 3th}`, with `th = kx - omega t`
- `omega^2 = g k [1 + (ka)^2]`, used here as `omega = sqrt(g k) (1 + (ka)^2/2)`

Source: Wikipedia, "Stokes wave", section "Third-order Stokes wave on deep
water", revision oldid 1392750524. The page cites Whitham, *Linear and
Nonlinear Waves*, section 13.13, for the dispersion relation. That citation is
assumed and was not checked against the book.

The linear forecast has one component. It uses the first-harmonic amplitude
`a [1 + (ka)^2/8]` and the linear frequency `sqrt(g k)`, with a 10 s linear
period, deep water and a 60 s forecast horizon.

## Result

The error is the root of two summed terms. One is a constant floor from the
bound harmonics, `(h2^2 + h3^2) / a1^2`. The other is a phase-drift term that
grows with lead, `4 <sin^2(d_omega t / 2)>`. The computed values agree with
that formula within 0.009 absolute and at most 3.4 % relative. Both bounds
hold for every bin at once, and both gaps are largest in the first two bins.
The formula keeps only the slowly varying part of the squared error. The
parts that oscillate at about twice the wave frequency and above do not
average out exactly over a 30 s bin. Neither do the cross terms between the
harmonics.

| Lead bin (s) | nrmse, ka = 0.05 | nrmse, ka = 0.1 | nrmse, ka = 0.2 |
|---|---|---|---|
| 0–30 | 0.028 | 0.072 | 0.231 |
| 30–60 | 0.043 | 0.151 | 0.567 |
| 60–90 | 0.064 | 0.240 | 0.909 |
| 90–120 | 0.086 | 0.332 | 1.225 |
| 120–150 | 0.109 | 0.423 | 1.501 |
| 150–180 | 0.132 | 0.514 | 1.724 |
| 180–210 | 0.155 | 0.603 | 1.886 |
| 210–240 | 0.178 | 0.692 | 1.980 |
| 240–270 | 0.201 | 0.779 | 2.005 |
| 270–300 | 0.225 | 0.865 | 1.957 |

Table: Normalized RMS error of the linear forecast against the third-order
Stokes reference at x = 0. Only the 0–30 and 30–60 s bins lie inside the 60 s
horizon. Source: `tests/motion_forecast/test_reference_compare_stokes.py`.

For ka = 0.1 the error passes 0.2 between 60 and 90 s of lead. For ka = 0.2
it is already 0.23 in the first bin. At ka = 0.2 the phase drift passes pi
near 240–270 s, so the error stops growing near 2. That value is the error of
a forecast that is fully out of phase.

## Irregular sea: HOS reference

The second reference is a higher-order spectral (HOS) run, the method that
HOS-Ocean uses. The solver is in
`tests/motion_forecast/test_reference_compare_hos.py` and serves as a
reference only. It uses the form of Dommermuth & Yue (1987) at order M = 3,
for deep water and a long-crested periodic domain. The nonlinear terms ramp in
as `1 - exp(-(t/Ta)^4)` with Ta = 20 s (Dommermuth 2000).

The sea is JONSWAP with Tp = 10 s and gamma = 3.3. Its 95 components lie
between 0.6 and 2.5 times the peak frequency, with seed 1357. The domain is 16
peak wavelengths long (2498 m) on 512 points, and the time step is 0.1 s. The
linear forecast holds the same components, amplitudes and phases as the HOS
start. The nrmse is the root of the squared error averaged over 16 points
spread evenly along the domain.

Checks on the solver:

- For a regular wave with ka = 0.1, the HOS frequency rises by (ka)^2 / 2,
  which is the third-order Stokes value, within 2 %.
- For Hs = 0.01 m, the HOS surface equals the linear forecast (nrmse below 1e-3).
- For Hs = 4 m, halving the time step leaves every value unchanged at three
  decimals. Doubling the grid to 1024 points changes the values by at most 0.022.

| Lead bin (s) | nrmse, Hs = 2 m | nrmse, Hs = 4 m | nrmse, Hs = 6 m |
|---|---|---|---|
| 0–30 | 0.049 | 0.120 | 0.184 |
| 30–60 | 0.071 | 0.226 | 0.410 |
| 60–90 | 0.117 | 0.398 | 0.719 |
| 90–120 | 0.147 | 0.524 | 0.946 |
| 120–150 | 0.188 | 0.636 | 1.072 |
| 150–180 | 0.218 | 0.735 | 1.261 |
| 180–210 | 0.252 | 0.842 | 1.355 |
| 210–240 | 0.294 | 0.921 | 1.406 |
| 240–270 | 0.326 | 0.996 | 1.466 |
| 270–300 | 0.359 | 1.095 | 1.485 |

Table: Normalized RMS error of the linear forecast against the order-3 HOS
reference of a long-crested JONSWAP sea (Tp = 10 s). Only the 0–30 and
30–60 s bins lie inside the 60 s horizon. Source:
`tests/motion_forecast/test_reference_compare_hos.py`.

For Hs = 4 m the error passes 0.2 within the 30–60 s bin. For Hs = 2 m it
passes 0.2 in the 150–180 s bin. The error at a single point can be much larger
than the average. In the Hs = 2 m sea, a focused group with a 2.5 m crest
passes one of the 16 points near t = 20–25 s. The error at that point over
0–30 s is 0.187, against 0.049 for the average.

## Short-crested sea: HOS reference in two dimensions

The third reference is the same order-3 HOS solver with two horizontal
dimensions, in `tests/motion_forecast/test_reference_compare_hos2d.py`. The
sea is JONSWAP with Tp = 10 s and gamma = 3.3. It spreads as
`D = (2/pi) cos^2(theta)` within 90 degrees of the mean heading. Each grid
wavenumber with a frequency between 0.6 and 2.5 times the peak frequency is
one component, with `a^2/2 = S(omega) D (c_g / k) dkx dky`. That gives 952
components, with seed 1357. The variance is scaled to Hs^2/16. The domain is
4 x 4 peak wavelengths (625 m square) on 128 x 128 points, with a 0.1 s time
step and a 120 s record. The nrmse is averaged over 16 points.

Checks on the solver:

- For a regular wave with ka = 0.1 at 63.4 degrees to the grid, the HOS
  frequency rises by (ka)^2 / 2 within 2 %.
- For a long-crested sea on the 2-D grid (512 x 4 points), the values equal the
  Hs = 4 m row of the long-crested table above.
- For Hs = 0.01 m, the HOS surface equals the linear forecast (nrmse below 1e-3).
- For Hs = 6 m, halving the time step changes every value by at most 0.001.
  Doubling the grid to 256 x 256 points changes the values by at most 0.011.

| Lead bin (s) | nrmse, Hs = 2 m | nrmse, Hs = 4 m | nrmse, Hs = 6 m |
|---|---|---|---|
| 0–30 | 0.017 | 0.039 | 0.069 |
| 30–60 | 0.038 | 0.119 | 0.242 |
| 60–90 | 0.067 | 0.247 | 0.506 |
| 90–120 | 0.092 | 0.338 | 0.647 |

Table: Normalized RMS error of the linear forecast against the order-3 HOS
reference of a short-crested JONSWAP sea (Tp = 10 s, cos^2 spreading). Only the
0–30 and 30–60 s bins lie inside the 60 s horizon. Source:
`tests/motion_forecast/test_reference_compare_hos2d.py`.

For the same Hs, the error is lower than in the long-crested sea. For
Hs = 4 m it passes 0.2 in the 60–90 s bin, not in the 30–60 s bin. These
values come from one sea state each. Two more seeds at Hs = 4 m give
0.033–0.039 for 0–30 s and 0.119–0.133 for 30–60 s. The long-crested sea with
the same seeds gives 0.041–0.120 and 0.152–0.226. A domain of 8 x 8 peak
wavelengths (3862 components) gives 0.031, 0.127, 0.216 and 0.371.

## Not established

The error against a measured or HOS-Ocean record of a real sea is not
established. The references here are periodic, order-3, deep-water runs, and
the spreading is cos^2 only. Wave breaking is not modelled. The harness
accepts a HOS-Ocean record once one exists.
