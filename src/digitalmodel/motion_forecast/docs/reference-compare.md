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
that formula within 0.01 absolute and 1 % relative.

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

## Not established

This result covers only a regular wave. The error against an irregular,
short-crested HOS-Ocean run of the same sea is not established, because no
such reference record is in the repository. The harness accepts that record
once one exists.
