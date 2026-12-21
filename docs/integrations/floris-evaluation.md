# FLORIS wake and yaw evaluation (#1688)

Use FLORIS to screen layouts and yaw settings before selecting dynamic load cases.
Keep it separate from the [wind farm workflow](../domains/wind/bottom-up-farm-workflow.md).
[FLORIS 4.7](https://github.com/NatLabRockies/floris/blob/v4.7/pyproject.toml) requires
NumPy 2 and digitalmodel requires NumPy below 2. The evaluated clone was tag `v4.7`,
commit `8bcbbb1fbb11d0ae82c2ab4dd36fe0324e90b5b0`, under the
[BSD 3-Clause licence](https://github.com/NatLabRockies/floris/blob/v4.7/LICENSE.txt).

## Three-turbine row

The [script](../../scripts/integrations/floris_evaluation.py) passes the packaged
[IEA 15 MW power and thrust data](../../src/digitalmodel/wind_energy/data/SOURCES.md)
and `grid_layout` coordinates to FLORIS. The row is centred on the origin and
ordered west to east. Both models use a 240 m rotor, 150 m hub,
1.225 kg/m³ air density, uniform 8 m/s wind and no direction averaging. FLORIS
uses 6% turbulence intensity, its default Gauss–curl hybrid model and cosine yaw
loss with 6° reference tilt. The native Gaussian model uses a fixed expansion
coefficient of 0.04. The two models differ in wake recovery and rotor sampling.

For each spacing the [serial-refine optimizer](https://natlabrockies.github.io/floris/examples/examples_control_optimization/001_opt_yaw_single_ws.html)
searches 0–25° yaw for both directions together. The script reruns the chosen settings
to obtain turbine power and rotor speeds. The table shows row power for west wind (270°).

| Spacing | Native Gaussian (MW) | FLORIS zero yaw (MW) | Wake loss | Yaw (°) | FLORIS steered (MW) | Gain over zero yaw |
|---|---:|---:|---:|---|---:|---:|
| 5 diameters | 12.229 | 9.762 | 48.67% | 25, 21.875, 0 | 11.909 | 21.99% |
| 7 diameters | 13.757 | 11.572 | 39.15% | 25, 15.625, 0 | 13.396 | 15.76% |

The north wind control (0°) gives 19.018 MW in both layouts, matching the
no-wake run and three times the curve power. Wake loss uses that no-wake
reference. Steering sacrifices upstream power to recover more downstream.
The first turbine reaches the yaw bound in both cases. These gains apply only
to this inflow. The model difference warrants comparison against measurements
before using FLORIS for site yield.

## OpenFAST and economics

Use the [case data](floris-evaluation.json) to select baseline and steered runs.
For [FAST.Farm](https://openfast.readthedocs.io/en/main/source/user/fast.farm/Introduction.html),
rotate the east/north layout into its wind frame, verify yaw signs against the
controller and supply ambient inflow. FAST.Farm calculates wakes and uses OpenFAST
for each turbine's dynamics. Applying the recorded waked speeds as ambient input
would count the deficit twice. Rotor means alone cannot supply turbulent fields,
time histories or fatigue loads. No OpenFAST run or coupling was performed.

The [#575 plan](../plans/2026-05-05-issue-575-fowt-coupled-aero-hydro-facade.md)
defers the OpenFAST backend. A future wind workflow could tabulate FLORIS kW by
direction, speed and turbine for `wake.FarmTable`. Weight by the site resource
and apply other losses once before passing net capacity factor to
[`floating_wind.economics`](../../src/digitalmodel/floating_wind/economics.py).

## Reproduce on Linux with Python 3.12

Run from the repository root. The [pins](../../scripts/integrations/requirements-floris.txt)
cover the solver and tests. The final test compares a fresh run to the saved JSON.

```bash
export PYTHONPATH=src
pins=scripts/integrations/requirements-floris.txt
uv run --no-project --isolated --python 3.12 --with-requirements "$pins" python scripts/integrations/floris_evaluation.py
uv run --no-project --isolated --python 3.12 --with-requirements "$pins" python -m pytest tests/scripts/test_floris_evaluation.py -q
```
