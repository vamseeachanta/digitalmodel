# W2W relative vertical motion (time domain)

Issue: [digitalmodel #578](https://github.com/vamseeachanta/digitalmodel/issues/578) (first slice; the issue remains open)

The helper `relative_vertical_motion` in
[`motion_forecast/relative.py`](https://github.com/vamseeachanta/digitalmodel/blob/main/src/digitalmodel/motion_forecast/relative.py)
returns the signed vertical displacement and velocity of a receiving point
relative to an access point, for two `MotionForecast` time histories on one
shared time grid. It is arithmetic only. No gangway stroke limit, operability
threshold or DNV-ST-0358 criterion is evaluated, and every result carries
`limit_status = "NOT_EVALUATED"`.

## Equations

Each point displacement reuses `vertical_motion_at` (small-angle rigid-body
kinematics, offsets `(rx, ry, rz)` in m from the body motion origin):

    z(t) = heave(t) - rx * pitch(t) * pi/180 + ry * roll(t) * pi/180      [m]
    dz(t) = z_receiving(t) - z_access(t)                                [m]
    dv(t) = d(dz)/dt  (numpy.gradient via time_derivative)              [m/s]

A positive `dz` places the receiving point above the access point. The
subtraction precedes the magnitudes `|dz|` (m) and `|dv|` (m/s). Heave is in m,
roll and pitch in deg, time in s. `rz` has no vertical lever term.

## Input requirements

- Both bodies carry finite `heave`, `roll` and `pitch` arrays with the shape of
  a one-dimensional time array of at least two strictly increasing finite times.
- The two time arrays, origin times and horizons are identical; every time lies
  within `[origin_time, origin_time + horizon]` (tolerance 1e-9 s).
- Each body has a `MotionBasis(frame, phase_reference, units)` declaration; the
  declarations match and `units` is `"m-deg-s"`. These labels record caller
  declarations and are not physically verified.
- Offsets are three finite numbers in m.

Any violation raises `ValueError` before arithmetic. No interpolation, phase
correction or unit conversion is applied.

## Verification

`tests/motion_forecast/test_relative.py` uses explicitly synthetic inputs:
equal-motion cancellation, opposed unit-rate heave (relative velocity 2 m/s),
mixed heave, roll and pitch lever arms on a nonuniform grid (0.109857 m/s,
`atol = 1e-12`), a sinusoidal case (relative amplitude 0.5 m at 0.5 rad/s),
sign checks and input validation. No case represents a qualified vessel.

## Remaining acceptance items

Operability tables, frequency-domain relative RAO assembly, persistence
statistics, certified motion limits, the SOV and spar reference scenario and
standard citations remain open under issue 578.

Generated with Claude Code
