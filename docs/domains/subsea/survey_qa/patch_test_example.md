# Synthetic MBES patch-test analysis

The synthetic survey recovers all four injected biases. A 0.3 m residual
exceeds the Special Order depth uncertainty limit at 20 m by about 0.0085 m.
This comparison flags the overlap for review. Survey compliance is not
established because the example has no propagated uncertainty budget.

## Revision history

| Revision | Date | What changed and why |
| --- | --- | --- |
| 1 | 2026-10-19 | Added synthetic profiles, independent displacement equations and a worked example to make the geometry testable. |
| 2 | 2026-12-21 | Couple line observations and compare corrected overlap with the selected order. |
| 3 | 2026-12-27 | Add the beam-by-beam lines, slope-profile matching and gridded overlap, now exported by the package. |

## Basis and geometry

[NOAA Field Procedures Manual (2020), section 1.5.6.2, pages 26–28](https://nauticalcharts.noaa.gov/publications/docs/standards-and-requirements/fpm/field_procedures_manual_2020.pdf)
describes reciprocal flat-bottom lines for roll, reciprocal slope lines for
pitch, same-direction lines at different speeds for timing, and parallel offset
lines with overlapping outer swaths for yaw. The equations here are derived
from those geometries under the stated planar assumptions; they are not formulas
quoted from the manual. The geometry equations set no operational depth, slope or speed limits.
The coupled example below uses a separate depth uncertainty reference.

```text
Roll: common across-track frame, positive depth down
                     sensor
                       |
 y < 0 ----------------+---------------- y > 0
 apparent forward: z_f = d + y tan(r)
 apparent reverse: z_r = d - y tan(r)

Pitch: reciprocal nadir profiles across the same slope/feature
 forward displacement: +d tan(p)
 reverse displacement: -d tan(p)

Yaw: same heading on adjacent lines; feature in the overlap
 reported cross-track coordinates: y_first, y_second
 along-track feature error on each line: -y tan(h)

Latency: same heading over the same slope/feature
 along-track reporting error on each line: speed * latency
```

These definitions specify the signs of estimated biases. Instrument correction
signs need a separate reference-frame transformation. The roll coordinate `y`
is in one shared frame: do not supply starboard coordinates from each reciprocal
run without transforming them first. All shifts below are signed
`x_first - x_second` in the common along-track direction.

| Parameter | Derived relation | Inverse |
| --- | --- | --- |
| Roll `r` | `dz = a + 2*y*tan(r)` | `r = atan(b/2)`, where `b` is fitted slope |
| Pitch `p` | `dx = d*tan(p) - (-d*tan(p))` | `p = atan(dx/(2*d))` |
| Yaw `h` | `dx = -y_first*tan(h) - (-y_second*tan(h))` | `h = atan(dx/(y_second-y_first))` |
| Latency `t` | `dx = v_first*t - v_second*t` | `t = dx/(v_first-v_second)` |

Angles are returned in degrees; lengths and depths are metres, speeds metres per
second, latency seconds. The angular inverses use the principal tangent branch.
The yaw relation uses **reported** cross-track coordinates: an ideal rotated
feature has `dx_local = -y_true*sin(h)` and `y_reported = y_true*cos(h)`, giving
`dx_local = -y_reported*tan(h)` when its true along-track lever is zero.
The pitch relation assumes one common local depth at the feature. Neither
inverse replaces a full sonar observation model on a varying seabed.

The roll fit includes a nuisance vertical offset `a`. The straight-line least
squares solution is given in the
[NIST/SEMATECH e-Handbook, section 4.4.3.1, Least Squares (online edition accessed 2026-10-19)](https://www.itl.nist.gov/div898/handbook/pmd/section4/pmd431.htm).
Minimising
`sum((dz_i-a-b*y_i)**2)` gives
`b = sum((y_i-mean(y))*(dz_i-mean(dz))) / sum((y_i-mean(y))**2)` and
`a = mean(dz)-b*mean(y)`. The factor two follows from opposing slopes, rather
than an empirical coefficient. The fit RMS is the square root of the mean
squared residual about that line. It measures model fit, not survey accuracy;
two distinct points determine a line exactly without providing redundancy.
Nearly equal speeds or lever arms amplify measurement noise.
`correct_roll` removes the opposing angular terms and preserves datum offsets.

## Coupled example

The synthetic inputs use the biases in #2955. The fast, slow and reciprocal
passes observe each depth contour on a plane of slope 0.25. For true position
`x`, local depth `z`, speed magnitude `v` and direction sign `s`, the reported
position is `x + s*(v*t + z*tan(p))`. The same-heading difference isolates
latency. Remove twice the fast timing displacement from the reciprocal shift
before dividing by twice the mean depth. At 20 m, omitting this correction
adds `2*6*0.08 = 0.96 m` to the pitch shift.

Fit roll on the flat reciprocal pair. On each parallel line, remove
`y*tan(r)` from the measured point depth before using it for the pitch
correction. Subtract timing and pitch from the reported point positions,
then estimate yaw from the residual displacement. All coordinates use
pre-matched synthetic targets. The supplied offsets and constant sound speed
are metadata for already reduced data. Ping and navigation stamps must
coincide and increase strictly. The injected latency represents a residual
position bias after clock synchronisation.

```python
from math import isclose, sqrt
from digitalmodel.subsea.survey_qa import Acquisition, calibrate, synthetic_survey

metadata = Acquisition(
    sensor_offset_m=(0, 0, 1), sound_speed_m_s=(1500,),
    ping_s=(0, 1, 2), navigation_s=(0, 1, 2),
    slope=0.25, roll_site_slope=0,
)
survey = synthetic_survey(
    metadata, depth_m=20, speeds_m_s=(6, 2), across_m=(-10, 0, 10),
    roll_deg=0.5, pitch_deg=1.0, yaw_deg=1.5, latency_s=0.08,
    noise_m=(0, 0.3, 0),
)
result = calibrate(survey, order="Special")
for actual, injected in ((result.latency_s, 0.08), (result.pitch_deg, 1.0),
                         (result.roll_deg, 0.5), (result.yaw_deg, 1.5)):
    assert isclose(actual, injected, rel_tol=0, abs_tol=1e-12)
assert isclose(result.max_overlap_m, 0.3)
assert isclose(result.overlap_margin_m, sqrt(0.085) - 0.3)
```

The absolute tolerance of 1e-12 seconds or degrees checks numerical recovery.
The centre beam contributes no leverage to the fitted roll slope. Its injected
0.3 m error remains after the angular correction. The overlap metric takes
the largest absolute depth difference across the flat pair, matched feature
and slope contours. For the latter, multiply the range of corrected positions
by the absolute slope to obtain the equivalent depth difference.

## Beam-by-beam lines

The coupled example starts from matched targets. The functions below start one
step earlier, from soundings. `flat_roll_line` and `estimate_roll_from_lines`
average each beam over its pings, then reuse the roll fit. `feature_yaw_line`
and `estimate_yaw_from_lines` find a shoal in the strongest beam of two
same-heading lines, then reuse the yaw inverse. `slope_samples` matches the
fast, slow and reciprocal slope profiles in depth into the `SlopeSample` rows
of `calibrate`. `grid_overlap` bins two corrected lines into square cells and
compares each shared cell's mean-depth difference with the depth reference of
the selected order.

```python
from math import hypot, isclose
from digitalmodel.subsea.survey_qa import (
    estimate_latency, estimate_roll_from_lines, estimate_yaw_from_lines,
    feature_yaw_line, flat_roll_line, grid_overlap, slope_samples,
)

beams = (-10, -5, 0, 5, 10)
roll = estimate_roll_from_lines(flat_roll_line(20, 0.5, 1, beams, 3),
                                flat_roll_line(20, 0.5, -1, beams, 3))
assert isclose(roll, 0.5, rel_tol=1e-9)

pings = [0.1 * k for k in range(-150, 151)]
fans = [0.5 * k for k in range(-40, 41)]
lines = [feature_yaw_line(20, 1.5, 1, y, pings, fans, feature_x_m=0, feature_y_m=0,
                          height_m=1, radius_m=1) for y in (-15, 15)]
assert isclose(estimate_yaw_from_lines(*lines), 1.5, rel_tol=1e-9)

x, z = [0, 4, 8], [20, 21, 22]
rows = slope_samples((x, z), ([v - 0.32 for v in x], z), ([v - 0.7 for v in x], z))
assert len(rows) == 3
assert isclose(estimate_latency(rows[1].fast_x_m - rows[1].slow_x_m,
                                first_speed_m_s=6, second_speed_m_s=2), 0.08)
assert isclose(rows[1].fast_x_m - rows[1].reverse_x_m, 0.7)

first = ([0, 0.5, 1.5], [0, 0, 0], [20, 20.1, 20])
second = ([0.2, 1.2], [0.1, 0.1], [20.05, 20.2])
overlap = grid_overlap(first, second, cell_m=1, order="Special")
assert overlap.cells == 2 and isclose(overlap.max_difference_m, 0.2)
assert isclose(overlap.worst_limit_m, hypot(0.25, 0.0075 * 20.1))
assert overlap.within_limit
```

Hand checks. Roll and yaw lines are noise-free, so each inverse returns the
injected 0.5° and 1.5°. The slope profiles are the fast line shifted by
0.32 m (slow) and 0.7 m (reciprocal), so every fast depth from 20 m to 22 m,
both ends included, gives one row: latency `0.32/(6 - 2) = 0.08 s`. Before the
pitch inverse, `calibrate` removes the timing displacement from the 0.7 m
reciprocal shift, as in the coupled example. The overlap
cells are 1 m wide from x = 0 m, y = 0 m. Cell 0 holds mean depths 20.05 m on
both lines. Cell 1 holds 20.0 m and 20.2 m: the difference is 0.2 m at mean
depth 20.1 m. The Special Order reference there is `hypot(0.25, 0.0075*20.1)
≈ 0.2919 m`, so the cell is within it by about 0.092 m. As above, this is a
repeatability diagnostic, not survey compliance.

## Depth uncertainty comparison

[IHO S-44, edition 6.2.0 (October 2024), §3.2.3 and Table 1](https://iho.int/uploads/user/pubs/standards/s-44/S-44_Edition_6.2.0_adopted.pdf)
gives the depth reference `sqrt(a² + (b*d)²)` at 95% confidence.
At the synthetic reference depth of 20 m the Special Order values
`a = 0.25 m` and `b = 0.0075` give `sqrt(0.0625 + 0.0225) ≈ 0.2915 m`.
The user selects Exclusive, Special, 1a, 1b or 2. The signed margin subtracts
the observed mismatch from the selected reference. A positive margin alone
cannot qualify the survey. Absolute datum errors common to both passes can
cancel. Ray tracing, raw data matching and field validation remain outside
this planar model.
