# Hanging monopile and jack-up during lowering

This example finds the natural periods of a monopile held in the crane and gripper of a
jack-up, coupled with the sway of the jack-up on its legs, as the pile is lowered through the
water and into the seabed. It needs no licensed software.

Run it from the repository root:

```sh
uv run --no-sources python -m digitalmodel.marine_ops.installation.hanging_monopile_report examples/workflows/hanging-monopile/input.yml
```

The results, method, checks and limits are in
[the report](../../../docs/domains/installation/hanging-monopile-lowering.md). This is a
screening example and is not cleared for engineering use.

## Output

Files go to `results/` beside the input. The exit code is 1 when an independent check fails.

| File | Content |
| --- | --- |
| `sweep.csv`, `sweep.png` | Periods, coupling, gripper force and leg base shear against tip depth |
| `rao.csv`, `rao.png` | Gripper force and base shear per metre of wave amplitude |
| `checks.csv` | The model against a beam model, hand formulas and published curves |
| `sensitivity.csv` | Strongest coupling with one input changed at a time |
| `lowering.png` | Time-domain lowering in an irregular sea |
| `summary.json` | The main numbers |

## Inputs

All values are generic and in SI units. Tip depth is the depth of the pile tip below still
water. Soil penetration is the tip depth less the water depth.

| Input | Value | Basis |
| --- | --- | --- |
| Pile | 2,500 t, 110 m, 11 m diameter | Public size class; gives an 84 mm wall |
| Crane tip, gripper | 150 m and 18 m above water | Assumed |
| Gripper stiffness | 3e7 N/m | Li (2016), who gives a range of 1e7 to 1e8 N/m |
| Hull mass | 22,000 t | Assumed |
| Leg bending stiffness | 1.5e11 N m2 for each leg | Assumed, to give a sway period near 6 s |
| Spudcan rotational stiffness | 2e10 N m/rad for each leg | Assumed |
| Soil stiffness | 1e7 N/m2 at the seabed, growing by 1.5e7 N/m3 | Assumed |
| Self-weight penetration | 10 m | Assumed |
| Damping | 5% in every mode | Assumed |
| Sea | Hs 1.5 m, Tp 6, 8 and 10 s | Assumed |

To study another case, copy `input.yml` and change it. A misspelled key is rejected.
