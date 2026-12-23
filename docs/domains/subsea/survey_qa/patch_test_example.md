# Synthetic MBES patch-test analysis

The `digitalmodel.subsea.survey_qa` package estimates a roll bias from matched
reciprocal profiles and pitch, yaw and latency biases from measured feature
shifts. The solution is a planar geometry model for synthetic data. It provides
a starting point for implementing feature matching and a complete calibration
workflow; it does not qualify a real survey.

## Revision history

| Revision | Date | What changed and why |
| --- | --- | --- |
| 1 | 2026-10-19 | Added synthetic profiles, independent displacement equations and a worked example to make the geometry testable. |
| 2 | 2026-12-22 | #2955: coupled swath generator with all four offsets injected together, automatic profile matching, pre-checks, the default estimation order with an order-dependence demonstration, and an IHO S-44 overlap screen. |

## Basis and geometry

[NOAA Field Procedures Manual (2020), section 1.5.6.2, pages 26–28](https://nauticalcharts.noaa.gov/publications/docs/standards-and-requirements/fpm/field_procedures_manual_2020.pdf)
describes reciprocal flat-bottom lines for roll, reciprocal slope lines for
pitch, same-direction lines at different speeds for timing, and parallel offset
lines with overlapping outer swaths for yaw. The equations here are derived
from those geometries under the stated planar assumptions; they are not formulas
quoted from the manual. No recommended depth, slope, speed or acceptance value
is embedded in the package.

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
`correct_roll` removes the opposing angular terms and preserves datum offsets.

## Reproducible example

The prescribed offsets follow #2955: roll 0.5 degrees, pitch 1.0 degrees,
yaw 1.5 degrees and latency 0.08 seconds. Depth, line coordinates and speeds
below are deliberately chosen synthetic inputs, not field recommendations.
The pitch and yaw shifts are analytical feature observations; only roll has a
swath generator in this increment. Noise, when supplied, is an explicit additive
array in metres; omitted noise is exactly zero.

```python
from math import isclose, radians, tan

from digitalmodel.subsea.survey_qa import (
    correct_roll,
    estimate_latency,
    estimate_pitch,
    estimate_roll,
    estimate_yaw,
    synthetic_roll_swaths,
)

# Synthetic design inputs; equations derived above from NOAA FPM (2020), 1.5.6.2.
depth = 20.0
first_speed, second_speed = 6.0, 2.0
pair = synthetic_roll_swaths(
    (-10.0, -5.0, 0.0, 5.0, 10.0), depth_m=depth, roll_deg=0.5,
)
latency = estimate_latency(
    (first_speed - second_speed) * 0.08,
    first_speed_m_s=first_speed, second_speed_m_s=second_speed,
)
pitch = estimate_pitch(2 * depth * tan(radians(1.0)), depth_m=depth)
roll = estimate_roll(pair)
yaw = estimate_yaw(
    20.0 * tan(radians(1.5)),
    first_across_track_m=-10.0, second_across_track_m=10.0,
)
corrected = correct_roll(pair, roll.roll_deg)
# Numerical demonstration precision only; no engineering acceptance limit.
for actual, prescribed in ((latency, 0.08), (pitch, 1.0),
                           (roll.roll_deg, 0.5), (yaw, 1.5)):
    assert isclose(actual, prescribed, rel_tol=1e-12, abs_tol=1e-12)
assert all(isclose(a, b, abs_tol=1e-12) for a, b in zip(
    corrected.forward_depth_m, corrected.reverse_depth_m, strict=True,
))
```

The example recovers the prescribed inputs at floating-point precision. This
round trip demonstrates API usage; the test suite separately checks literal
profile depths, offsets, fit residuals and signed shifts using hand calculations
written out in its docstrings. A wrong-sign roll correction doubles the mismatch
in the hand-calculated case.

## Coupled swath patch test

`digitalmodel.subsea.survey_qa.calibration` generates whole swaths with all four
offsets present on every line and estimates them from the soundings alone. A
line runs along world `x` with heading sign `s = +1` or `-1`, speed `v` and line
offset `y0`; a beam's signed across-track coordinate `w` maps to
`y = y0 + s*w`. For a true seabed point at depth `z` the reported sounding is

```text
x_reported     = x_true + s*(z*tan(p) + v*t - w*tan(h))
depth_reported = z + w*tan(r)
```

which is the per-line relation of each row of the table above, written for
every beam. It is a first-order planar model, not ray tracing.

```text
Plan view (x along track, y across track)

 latency:  ---->  v1      pitch:  ---->  v       roll:  ---->        yaw:  ---->  y0 = -10 m
           ---->  v2              <----  v              <----              ---->  y0 = +10 m
           same line, slope       same line, slope      same line, flat    feature at y = 0
```

| Test | Lines | Seabed | Shift measured | Estimate |
| --- | --- | --- | --- | --- |
| Latency | same line and heading, speeds `v1`, `v2` | along-track slope or feature | nadir profiles, `dx = s*(v1-v2)*t` | `t = s*dx/(v1-v2)` |
| Pitch | same line, reciprocal, equal speed | along-track slope or feature | nadir profiles, `dx = s*(2*d*tan(p) + 2*v*t)` | `p = atan(s*dx/(2*d))` once `t` is removed |
| Roll | same line, reciprocal | flat | mean depth per beam position | least-squares fit above |
| Yaw | adjacent lines, same heading and speed | feature in the overlap | beam over the feature in each line, with a free vertical offset | `h = atan(s*dx/(w2-w1))` |

`match_shift` finds `dx` by minimising the mean squared depth difference
between one profile and the other shifted by `dx` (linear interpolation), over
a fixed set of points. The search is exact: interpolation is linear between
the breakpoints `dx = x_first[i] - x_second[j]`, so the cost is a quadratic on
each piece, and the minimum of every piece (ends and flat pieces included) is
found in closed form. `d` is
the mean nadir depth of the first pitch line. `match_shift` refuses a shift it
cannot identify: the compared first-profile points vary by less than 1e-6 m
(less their best-fit line for yaw; a feature outside the compared stretch, a
flat bed, or a plane slope in the yaw fit), the rms difference changes by less
than 1e-6 m across the search, or the shifts within 1e-6 m rms of the best are
not one connected stretch (several equally good minima, as on a periodic
profile) or reach more than a quarter of the second profile's smallest nonzero point
spacing from the optimum (a plateau), or include a flat piece wider than
`1e-9 * max(1, max_shift_m)` m (an exact plateau), or when two shifts more
than that apart reach the best rms at numerical precision (tied exact minima,
however close and whatever the band's width). Minima between sample points are
compared exactly, not through samples. Each piece's residual is formed from
local differences `x - x_second[j]`, so the result does not depend on the
coordinate origin (a tie at x = 500 km is refused as at x = 0). It also refuses an optimum on the search
boundary, where the true shift may lie outside `max_shift_m`. The 1e-6 m
floor is numerical: a noise-level plateau in noisy data is not detected,
since no noise level is assumed. Pitch lines must share the line offset and
each have a nadir beam; every estimator selects each line's beam once, from the
sorted beams, and uses it for both the profile and the lever arm.

**Order.** `run_patch_test` estimates in the default order latency, pitch,
roll, yaw and corrects every line before the next estimate. Reciprocal pitch
lines also carry `2*v*t` of latency displacement: estimated first, pitch
absorbs it. Roll (flat seabed) and yaw (same heading and speed) are not
coupled to the others in this model, so the demonstration is the pitch error.

**Pre-checks** raise `PatchTestPrecheckError` naming every failure; nothing is
defaulted:

- `check_metadata`: lever arms for the transducer, motion sensor and position
  antenna (three finite values each); a sound-velocity profile of at least two
  pairs with strictly increasing depth and positive speed; navigation times
  strictly increasing; ping times monotonic, no beam repeated within one time
  stamp (collapsed pings), and inside the navigation record.
- `require_relief(line, minimum_relief_m=...)` for pitch and latency lines and
  `require_flat(first, second, maximum_relief_m=...)` for roll lines. The
  thresholds are caller inputs; the package holds no recommended value.

**Overlap screen.** `overlap_check` grids two lines into square cells and
compares the mean depth difference per shared cell with the maximum allowable
TVU of an explicitly selected order,
`TVU_max(d) = sqrt(a**2 + (b*d)**2)`, from
[IHO S-44 Edition 6.1.0 (October 2022)](https://iho.int/uploads/user/pubs/standards/s-44/S-44_Edition_6.1.0.pdf),
section 3.2, with `a` and `b` from Table 1 (section 7.3, p. 18):

| Order | a (m) | b |
| --- | ---: | ---: |
| Order 2 | 1.0 | 0.023 |
| Order 1b | 0.5 | 0.013 |
| Order 1a | 0.5 | 0.013 |
| Special Order | 0.25 | 0.0075 |
| Exclusive Order | 0.15 | 0.0075 |

At 20 m the Special Order limit is `sqrt(0.25**2 + (0.0075*20)**2) = 0.292 m`.
The screen compares one depth difference with one depth's TVU limit; it is not
a total propagated uncertainty assessment and does not show S-44 compliance.

### Coupled example

All inputs are synthetic: 41 beams at 1 m spacing, pings every 0.25 m over
100 m, 20 m water depth, a 5 % slope for latency and pitch, a flat bottom for
roll and a 2 m Gaussian mound (3 m radius) for yaw. The offsets are injected
together on every line.

```python
from math import atan, degrees, radians, tan

import numpy as np

from digitalmodel.subsea.survey_qa import (
    PatchBiases, PatchTestLines, SyntheticSeabed, correct_line, overlap_check,
    run_patch_test, synthetic_line,
)

injected = PatchBiases(roll_deg=0.5, pitch_deg=1.0, yaw_deg=1.5, latency_s=0.08)
slope = SyntheticSeabed(depth_m=20.0, along_slope=0.05)
flat = SyntheticSeabed(depth_m=20.0)
mound = SyntheticSeabed(depth_m=20.0, feature_x_m=50.0, feature_y_m=0.0,
                        feature_height_m=2.0, feature_radius_m=3.0)


def line(seabed, heading, speed, offset):
    start, end = (0.0, 100.0) if heading > 0 else (100.0, 0.0)
    return synthetic_line(seabed, injected, heading_sign=heading, speed_m_s=speed,
                          line_offset_m=offset, x_start_m=start, x_end_m=end,
                          ping_spacing_m=0.25, beams_m=np.arange(-20.0, 20.01, 1.0))


lines = PatchTestLines(
    latency=(line(slope, 1, 6.0, 0.0), line(slope, 1, 2.0, 0.0)),
    pitch=(line(slope, 1, 4.0, 0.0), line(slope, -1, 4.0, 0.0)),
    roll=(line(flat, 1, 4.0, 0.0), line(flat, -1, 4.0, 0.0)),
    yaw=(line(mound, 1, 4.0, -10.0), line(mound, 1, 4.0, 10.0)),
)
search = dict(max_shift_m=3.0, yaw_feature_y_m=0.0, yaw_y_tolerance_m=1e-9)
found = run_patch_test(lines, **search).biases
wrong = run_patch_test(lines, **search, order=("pitch", "latency", "roll", "yaw")).biases

assert abs(found.latency_s - 0.08) < 1e-6
assert abs(found.pitch_deg - 1.0) < 0.005
assert abs(found.roll_deg - 0.5) < 1e-9
assert abs(found.yaw_deg - 1.5) < 1e-4
# Pitch before latency: tan(p') = tan(1 deg) + v*t/d = tan(1 deg) + 0.32/22.5.
assert abs(wrong.pitch_deg - degrees(atan(tan(radians(1.0)) + 0.32 / 22.5))) < 0.01

before = overlap_check(*lines.pitch, cell_size_m=1.0, order="special")
after = overlap_check(*(correct_line(x, found) for x in lines.pitch),
                      cell_size_m=1.0, order="special")
assert not before.all_within and after.all_within
```

| Parameter | Injected | Default order | Pitch before latency |
| --- | ---: | ---: | ---: |
| Latency (s) | 0.08 | 0.080 | 0.080 |
| Pitch (deg) | 1.0 | 0.998 | 1.811 |
| Roll (deg) | 0.5 | 0.500 | 0.500 |
| Yaw (deg) | 1.5 | 1.500 | 1.500 |

Hand check of the wrong order: the reciprocal pitch lines at 4 m/s add
`2*4*0.08 = 0.64 m` to the `2*d*tan(1 deg)` shift, so with the mean nadir depth
`d = 22.5 m`, `tan(p') = tan(1 deg) + 0.32/22.5` and `p' = 1.814 deg`. The
default-order pitch differs from 1.0 deg by 0.002 deg because the
displacement `z*tan(p)` varies along the slope (20 to 25 m) while the inverse
uses the mean depth. On the pitch lines the Special Order overlap screen fails
before correction: 744 of the 4,081 shared 1 m cells exceed their own limit.
The largest difference, 0.424 m, occurs in 33 tied cells with limits of 0.305
to 0.312 m; in cell (99, -20), for example, the mean depths are 24.732 m and
25.156 m, and the limit at their mean of 24.944 m is
`sqrt(0.25**2 + (0.0075*24.944)**2) = 0.312 m`. After correction the screen
passes: the largest difference is 0.013 m and the smallest cell limit is 0.292 m.

## Limits and way forward

The package rejects nonfinite values, nonpositive depths/speeds, unequal profile
lengths and unidentifiable geometries. The coupled module adds the metadata and
seabed pre-checks above; heading quality and the sound-velocity values
themselves are not validated, and sound velocity is not applied (constant
velocity, no ray tracing). Near-identical speeds or lever arms can amplify
noise; no conditioning or uncertainty acceptance threshold is assumed.

IHO S-44 acceptance of a survey is **NOT_EVALUATED**: the overlap screen
compares depth differences with Table 1 TVU limits for a user-selected order,
but it is not a total propagated uncertainty assessment.

The first example above isolates the biases; the coupled example injects them
together and shows the order dependence. Real data would need feature
selection, outlier handling and an uncertainty for each estimate; none is
claimed here.

NOAA's cited section excludes timing from routine annual calibration and gives
pitch, roll, heading as its angular sequence. The extra timing step here is a
synthetic study of a supplied latency, not a recommendation for routine practice.
