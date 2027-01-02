"""Reproduce the inland ship screen against Zeng's model tests.

python scripts/reusable/shallow_water_comparison.py
"""

from pathlib import Path

from digitalmodel.naval_architecture.holtrop_coefficients import G
from digitalmodel.naval_architecture.shallow_water_resistance import (
    NOTICE,
    shallow_water_resistance,
)

PAGE = Path(__file__).resolve().parents[2] / "docs/domains/naval_architecture/shallow-water-resistance.md"
ROTTEVEEL = "https://repository.tudelft.nl/record/uuid:330b5f75-8fee-4a68-8e63-13bee8149c84"
ZENG = "https://repository.tudelft.nl/record/uuid:d4d8524a-fedc-4949-a953-f5848a1634bb"
ITTC = "https://www.ittc.info/media/8370/75-04-01-011.pdf"

# Zeng (2019), table 3.1, pp. 28–29 (deepest tank setting), p. 37.
BEAM, DRAFT, SURFACE = 0.380, 0.117, 1.575
DEEP_DEPTH, DENSITY = 1.25, 998.3091
# Tables 3.9 and 3.11, matching columns at h/T = 10.71, 1.80 and 1.50.
SPEEDS = (0.40, 0.50, 0.60, 0.70)
DEEP_CT = (5.47, 5.35, 5.13, 5.03)  # 1000 Ct
DEEP_MM = (0.61, 1.03, 1.45, 2.02)
# h/T: (sinkage mm, measured 1000 Ct at 0.50 and 0.60 m/s, table 3.3 critical m/s)
RUNS = {
    1.80: ((2.39, 3.77, 5.44, 8.33), (6.28, 6.30), 0.959),
    1.50: ((2.78, 4.83, 7.12, 11.27), (7.25, 7.33), 0.835),
}


def force_scale(speed):
    """Zeng eq. 3.13, N per unit of tabulated 1000 Ct."""
    return 0.5 * DENSITY * speed**2 * SURFACE / 1000


def inputs(ratio, speed):
    """Only the deep resistance and measured sinkages enter the prediction."""
    return dict(
        beam_m=BEAM, draft_m=DRAFT, depth_m=ratio * DRAFT, speed_m_s=speed,
        deep_water_curve=[(u, force_scale(u) * ct) for u, ct in zip(SPEEDS, DEEP_CT)],
        deep_water_depth_m=DEEP_DEPTH,
        deep_sinkage_m=[z / 1000 for z in DEEP_MM],
        shallow_sinkage_m=[z / 1000 for z in RUNS[ratio][0]],
    )


def render():
    comparison, power = [], []
    for ratio, (_, measurements, critical) in RUNS.items():
        for speed, observed in zip(SPEEDS[1:-1], measurements, strict=True):
            result = shallow_water_resistance(**inputs(ratio, speed))
            for key, name in (("sursim", "SURSIM"), ("jiang", "Jiang")):
                row = result["methods"][key]
                if row["status"] != "computed" or speed >= critical:
                    raise ValueError(f"unusable comparison at {ratio}, {speed}, {key}")
                predicted = row["resistance_n"] / force_scale(speed)
                case = f"{name}, {ratio:.2f}, {speed:.2f}"
                comparison.append(
                    f"| {case} | {predicted:.3f} | {observed:.2f} | {predicted - observed:+.3f} |"
                )
                power.append(
                    f"| {case} | {result['depth_froude_number']:.3f} | {row['resistance_n']:.3f} "
                    f"| {row['effective_power_w']:.3f} | {row['extra_power_w']:.3f} "
                    f"| {row['speed_loss_m_s']:.4f} |"
                )
    return f"""# Shallow-water resistance and speed loss

Use the spread to screen displacement speeds. The corrections disagree even
on the same deep-water curve. Full-scale performance is **not established**.
{NOTICE}

| Case (method, h/T, m/s) | This tool | Reference | Difference |
|---|---:|---:|---:|
{chr(10).join(comparison)}

Total resistance coefficient × 1000. Difference is prediction minus the
[Zeng model measurement]({ZENG}), table 3.9. Jiang uses measured sinkage
from the same tests. These comparisons do not independently validate a
sinkage model, a full-scale ship or operation near banks.

| Case (method, h/T, m/s) | Depth Froude | Force (N) | Power (W) | Extra (W) | Loss (m/s) |
|---|---:|---:|---:|---:|---:|
{chr(10).join(power)}

Extra effective power holds speed fixed. Speed loss holds deep-water effective
power fixed. Neither quantity gives engine demand without propulsion data.

## Inputs and limits

Call `shallow_water_resistance` in `digitalmodel.naval_architecture.shallow_water_resistance`.
Supply positive, increasing speeds with nondecreasing total forces as
`deep_water_curve` pairs in m/s and N. Computed `(speed_m_s, rt_n)` rows
from `hull_resistance_holtrop` also work. Supply `speed_m_s`, `beam_m`,
`draft_m` and `depth_m`. The solver interpolates linearly and solves
R(v)v = deep-water power. It reports gaps outside curve coverage.

- [Rotteveel]({ROTTEVEEL}), p. 24, eq. 5.1 gives the SURSIM force ratio
  from clearance divided by draft and beam divided by draft. It omits squat.
  Jiang, p. 28, eq. 5.4, requires `deep_water_depth_m`, `deep_sinkage_m`
  and `shallow_sinkage_m`. Give downward sinkage at each curve speed.
  Interpolate the shallow effective speed, then read force against deep
  effective speed. Both effective speeds must increase with tow speed,
  and the shallow value must equal or exceed the deep value. Sinkage
  must leave positive clearance.
  Neither equation gives a calibrated speed ceiling. The screen cuts off
  at critical speed. Rotteveel discusses bias on pp. 30–31.
- [ITTC rev. 07]({ITTC}#page=10), p. 10, eq. 2 supplies the common
  deep-water convention. At h ≥ max(3√(BT), 2.75v²/g) the curve passes
  through unchanged below critical speed. An equal-power solution that
  crosses this boundary is reported as a gap. For the historical Lackenby
  comparison use h ≥ 2√(BT), v ≤ √(gh/2) and `midship_area_m2`/h² ≥ 0.05
  (eq. 3 and [p. 69, K-1]({ITTC}#page=69)). Apply the speed correction
  to through-water speed at unchanged power, assuming unchanged efficiency
  (pp. 20–21). The model depths fall below this range, and table 3.1
  omits immersed midship area. Lackenby agreement is **not established**.
- Depth Froude number is v/√(gh), using the Holtrop module's g = {G} m/s².
  Critical speed is √(gh) in open water.
  With `channel_width_m` and immersed midship area, Zeng p. 30, eq. 3.1
  lowers that limit for rectangular channels. Width changes only the limit.
  No method here predicts bank resistance.

## Reproduction

Run `python scripts/reusable/shallow_water_comparison.py` from the repository
root. Zeng table 3.1 gives beam {BEAM:.3f} m, draft {DRAFT} m and wetted area
{SURFACE} m². Use the printed h/T ratios with that rounded draft and the
deepest tank setting of {DEEP_DEPTH} m (pp. 28–29). Convert table 3.9
deep coefficients to force with eq. 3.13 and density {DENSITY} kg/m³
(p. 37). Table 3.11 supplies both sinkage series. All selected speeds
are below the tank limits of {RUNS[1.8][2]} and {RUNS[1.5][2]} m/s
respectively (table 3.3). The comparison uses the open-water screen
because the immersed midship area needed for blockage is unavailable.

## Continual improvement

Compare independent full-scale power curves and measured bank effects
across channel widths before using the screen for confined-water planning.
"""


if __name__ == "__main__":
    PAGE.write_text(render(), encoding="utf-8")
