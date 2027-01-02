# Shallow-water resistance and speed loss

Use the spread to screen displacement speeds. The corrections disagree even
on the same deep-water curve. Full-scale performance is **not established**.
Screening result. Verify with a qualified engineer before use.

| Case (method, h/T, m/s) | This tool | Reference | Difference |
|---|---:|---:|---:|
| SURSIM, 1.80, 0.50 | 5.950 | 6.28 | -0.330 |
| Jiang, 1.80, 0.50 | 6.418 | 6.28 | +0.138 |
| SURSIM, 1.80, 0.60 | 5.705 | 6.30 | -0.595 |
| Jiang, 1.80, 0.60 | 6.253 | 6.30 | -0.047 |
| SURSIM, 1.50, 0.50 | 6.902 | 7.25 | -0.348 |
| Jiang, 1.50, 0.50 | 6.832 | 7.25 | -0.418 |
| SURSIM, 1.50, 0.60 | 6.619 | 7.33 | -0.711 |
| Jiang, 1.50, 0.60 | 6.737 | 7.33 | -0.593 |

Total resistance coefficient × 1000. Difference is prediction minus the
[Zeng model measurement](https://repository.tudelft.nl/record/uuid:d4d8524a-fedc-4949-a953-f5848a1634bb), table 3.9. Jiang uses measured sinkage
from the same tests. These comparisons do not independently validate a
sinkage model, a full-scale ship or operation near banks.

| Case (method, h/T, m/s) | Depth Froude | Force (N) | Power (W) | Extra (W) | Loss (m/s) |
|---|---:|---:|---:|---:|---:|
| SURSIM, 1.80, 0.50 | 0.348 | 1.169 | 0.585 | 0.059 | 0.0189 |
| Jiang, 1.80, 0.50 | 0.348 | 1.261 | 0.631 | 0.105 | 0.0310 |
| SURSIM, 1.80, 0.60 | 0.418 | 1.615 | 0.969 | 0.098 | 0.0233 |
| Jiang, 1.80, 0.60 | 0.418 | 1.770 | 1.062 | 0.191 | 0.0395 |
| SURSIM, 1.50, 0.50 | 0.381 | 1.357 | 0.678 | 0.153 | 0.0436 |
| Jiang, 1.50, 0.50 | 0.381 | 1.343 | 0.671 | 0.146 | 0.0402 |
| SURSIM, 1.50, 0.60 | 0.457 | 1.873 | 1.124 | 0.253 | 0.0538 |
| Jiang, 1.50, 0.60 | 0.457 | 1.907 | 1.144 | 0.273 | 0.0534 |

Extra effective power holds speed fixed. Speed loss holds deep-water effective
power fixed. Neither quantity gives engine demand without propulsion data.

## Inputs and limits

Call `shallow_water_resistance` in `digitalmodel.naval_architecture.shallow_water_resistance`.
Supply positive, increasing speeds with nondecreasing total forces as
`deep_water_curve` pairs in m/s and N. Computed `(speed_m_s, rt_n)` rows
from `hull_resistance_holtrop` also work. Supply `speed_m_s`, `beam_m`,
`draft_m` and `depth_m`. The solver interpolates linearly and solves
R(v)v = deep-water power. It reports gaps outside curve coverage.

- [Rotteveel](https://repository.tudelft.nl/record/uuid:330b5f75-8fee-4a68-8e63-13bee8149c84), p. 24, eq. 5.1 gives the SURSIM force ratio
  from clearance divided by draft and beam divided by draft. It omits squat.
  Jiang, p. 28, eq. 5.4, requires `deep_water_depth_m`, `deep_sinkage_m`
  and `shallow_sinkage_m`. Give downward sinkage at each curve speed.
  Interpolate the shallow effective speed, then read force against deep
  effective speed. Both effective speeds must increase with tow speed,
  and the shallow value must equal or exceed the deep value. Sinkage
  must leave positive clearance.
  Neither equation gives a calibrated speed ceiling. The screen cuts off
  at critical speed. Rotteveel discusses bias on pp. 30–31.
- [ITTC rev. 07](https://www.ittc.info/media/8370/75-04-01-011.pdf#page=10), p. 10, eq. 2 supplies the common
  deep-water convention. At h ≥ max(3√(BT), 2.75v²/g) the curve passes
  through unchanged below critical speed. An equal-power solution that
  crosses this boundary is reported as a gap. For the historical Lackenby
  comparison use h ≥ 2√(BT), v ≤ √(gh/2) and `midship_area_m2`/h² ≥ 0.05
  (eq. 3 and [p. 69, K-1](https://www.ittc.info/media/8370/75-04-01-011.pdf#page=69)). Apply the speed correction
  to through-water speed at unchanged power, assuming unchanged efficiency
  (pp. 20–21). The model depths fall below this range, and table 3.1
  omits immersed midship area. Lackenby agreement is **not established**.
- Depth Froude number is v/√(gh), using the Holtrop module's g = 9.80665 m/s².
  Critical speed is √(gh) in open water.
  With `channel_width_m` and immersed midship area, Zeng p. 30, eq. 3.1
  lowers that limit for rectangular channels. Width changes only the limit.
  No method here predicts bank resistance.

## Reproduction

Run `python scripts/reusable/shallow_water_comparison.py` from the repository
root. Zeng table 3.1 gives beam 0.380 m, draft 0.117 m and wetted area
1.575 m². Use the printed h/T ratios with that rounded draft and the
deepest tank setting of 1.25 m (pp. 28–29). Convert table 3.9
deep coefficients to force with eq. 3.13 and density 998.3091 kg/m³
(p. 37). Table 3.11 supplies both sinkage series. All selected speeds
are below the tank limits of 0.959 and 0.835 m/s
respectively (table 3.3). The comparison uses the open-water screen
because the immersed midship area needed for blockage is unavailable.

## Continual improvement

Compare independent full-scale power curves and measured bank effects
across channel widths before using the screen for confined-water planning.
