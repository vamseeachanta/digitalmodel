# Yaw moment sweep for a typical ship

At 5 m/s and +10° rudder angle, the example stern rudder produces
**−4317.184 kN·m** about the vessel's centre of gravity (CG). This moment
tends to turn the bow to starboard. The sweep estimates the moment over
a grid of forward speeds and rudder angles. It does not predict the
vessel's motion or establish compliance with maneuverability criteria.

## Traceability links

| Item | GitHub link |
|---|---|
| Worked example input | [Yaw workflow at 5 m/s](https://github.com/vamseeachanta/digitalmodel/blob/main/examples/workflows/naval-arch-yaw-moment/input.yml) |
| Calculation source | [`yaw_moment.py`](https://github.com/vamseeachanta/digitalmodel/blob/main/src/digitalmodel/naval_architecture/yaw_moment.py) |
| Rudder force source | [`maneuverability.py`](https://github.com/vamseeachanta/digitalmodel/blob/main/src/digitalmodel/naval_architecture/maneuverability.py) |
| Packaged input YAML | [`yaw_moment_typical_ship.yml`](https://github.com/vamseeachanta/digitalmodel/blob/main/src/digitalmodel/naval_architecture/data/yaw_moment_typical_ship.yml) |
| Validation tests | [`test_yaw_moment_sweep.py`](https://github.com/vamseeachanta/digitalmodel/blob/main/tests/naval_architecture/test_yaw_moment_sweep.py) |

## Packaged input

The packaged sample input is available through `importlib.resources` at:

```text
digitalmodel.naval_architecture.data/yaw_moment_typical_ship.yml
```

Key input sections:

- `case`: case identifier and description.
- `vessel`: descriptive typical-ship dimensions.
- `rudder`: rudder area, span, aft/forward lever arm from CG, and `behind_hull` flag.
- `sign_convention`: `+x` forward, `+y` port, `+z` up; positive yaw moment is bow-to-port.
- `environment`: seawater density.
- `sweep`: forward speeds in `kn` or `m/s`, plus rudder angles in degrees.
- `outputs`: CSV/JSON table formats and required chart set.

## Methodology

The calculation reuses the existing maneuverability helper:

```python
rudder_normal_force(
    velocity_m_s=...,
    rho_kg_m3=...,
    rudder_area_m2=...,
    rudder_span_m=...,
    rudder_angle_deg=...,
    behind_hull=...,
)
```

The rudder normal makes an angle δ with the transverse axis when the
rudder turns through δ from the centreline. Only the transverse component
of the signed normal force contributes to yaw about the CG for this
centreline rudder.

```text
transverse_force_N = direction * scalar_normal_force_N * cos(δ)
M_z = x_rudder_from_cg_m * transverse_force_N
```

Convert `rudder_angle_deg` to radians for the cosine. The transverse axis
points to port. The `positive_force_direction` setting selects the sign.

- `port` uses direction +1 and keeps the sign of the projected force.
- `starboard` uses direction −1 and reverses the sign of the projected force.

## Propeller rotation factor `Cr`

The reusable yaw-moment sweep does not use the <job-code> workbook propeller rotation
factor `Cr`. `Cr` belongs to the legacy workbook-regression formula
`F = beta * AR * V^2 * Cr`, not to the Whicker/Fehlner-style rudder normal-force
helper used here. If that legacy workbook formula is run for a non-rotating
propeller, the neutral value is `Cr=1.0`.

## Sample working example

The synthetic worked example uses a speed in m/s. The packaged sweep uses
knots. Carry the unrounded forces through the calculation and round only
the displayed results.

```text
V = 5.0 m/s
rho = 1025 kg/m^3
rudder area = 20.0 m^2
rudder span = 5.0 m
rudder angle = +10 deg
behind_hull = false
x_rudder_from_cg = -45.0 m
positive_force_direction = port

scalar normal force F_N = 97417.403 N
transverse force F_y = F_N * cos(10 deg) = 95937.414 N
Mz = -45.0 * F_y = -4317183.614 N*m = -4317.184 kN*m
```

The force acts to port. Its point of application lies aft of the CG, so
the negative lever arm gives a negative yaw moment.

## Outputs

`write_yaw_moment_results(...)` writes:

- `yaw_moment_sweep.csv` with unit-suffixed, stable headers.
- `yaw_moment_sweep.json` with `metadata`, `provenance`, `rows`, and `artifacts`.
- Required PNG/HTML charts:
  - yaw moment vs rudder angle by speed;
  - yaw moment vs speed by rudder angle;
  - transverse force vs rudder angle by speed;
  - speed/angle yaw-moment heatmap.

PNG charts use Matplotlib. HTML charts use self-contained Plotly output.

## Provenance and limitations

The example uses the lift law implemented in `maneuverability.py`. The
Whicker & Fehlner attribution is assumed from that module. An independent
check of the original coefficients is not established. The cosine follows
from the rudder geometry. The projection introduces no class-rule coefficient.

## Continual improvement

Keep the worked example in step with the workflow input and compare its
displayed forces and moment with the calculation whenever the lift law changes.
