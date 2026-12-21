# Scour depth below a pipeline

`digitalmodel.geotechnical.pipeline_scour` estimates how deep the sand scours
below a pipeline resting on the seabed, in current, waves or both.

```python
from digitalmodel.geotechnical.pipeline_scour import pipeline_equilibrium_scour

# The source's own example: 0.3 m pipe, 10 s waves.
result = pipeline_equilibrium_scour(
    pipe_diameter_m=0.3, current_velocity_ms=0.43,
    wave_velocity_ms=0.86, wave_period_s=10,
)
result.scour_depth_m          # about 0.14 m
result.standard_deviation_m   # about 0.05 m
```

## Method

Source: Larsen, Fuhrman and Sumer (2016),
[doi:10.1061/(ASCE)WW.1943-5460.0000338](https://doi.org/10.1061/(ASCE)WW.1943-5460.0000338),
[public author version](https://backend.orbit.dtu.dk/ws/files/140504269/Larsenetal2016preprint.pdf).
It restates the laboratory fits of Sumer and Fredsøe (1990, 1996).

| Equation | Form |
| --- | --- |
| 5 | `KC = Um Tw / D` |
| 6 | `m = Uc / (Uc + Um)`, with Uc at the height of the pipe centre |
| 4 | Current alone: `Sc/D = 0.6`, standard deviation 0.2 |
| 13 | `Se = Sc F` |
| 14 | `F = 5/3 KC^a exp(2.3 b)` for m up to 0.7, and 1 above it |
| 15 | `a = 0.557 - 0.912 (m - 0.25)^2` up to m = 0.4, then `-2.14 m + 1.46` |
| 16 | `b = -1.14 + 2.24 (m - 0.25)^2` up to m = 0.4, then `3.3 m - 2.5` |

For waves alone this gives a depth of 0.1 D times the square root of KC.

## Limits

- These are fits to laboratory tests, not a design code. The scatter is large:
  one standard deviation is a third of the mean.
- The published fits do not join exactly: at m = 0.4 the depth can step by about
  9%. The equations are used as printed.
- The source checked KC from 5.6 to 51. `in_checked_range` is False outside it
  when waves affect the result.
- The pipe rests on sand and the flow is at right angles to it. A buried or
  raised pipe, clay, scour along the pipe and scour time are not covered.
- The function does not check that the sand moves. Use
  `scour.pipeline_scour_depth` for that check. It still reports its own depth
  as `NOT_EVALUATED`.
