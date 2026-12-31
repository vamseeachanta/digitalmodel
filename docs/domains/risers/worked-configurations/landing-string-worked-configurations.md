# Landing string in a marine riser

Compare the highest bore stress with the assumed limit of 0.67 times 550 MPa, or 368.5 MPa. A negative margin means that limit is exceeded. Hook capacity and available travel are not established. The inputs in landing-string-*.yml are assumed, including both fluid densities.

The hook carries the effective payload, overpull and submerged string. Add internal pressure thrust and subtract external thrust for wall force. Use the average wall force for axial elongation. The bore hoop and radial stresses enter von Mises with the axial stress. All three vary linearly in depth here, so the norm of their differences is largest at an end.

The tests compare the hook with displaced volume, the stretch with a uniform hanging bar and the stress with a thick cylinder. The JSON records both end forces and stresses. Changes use the middle wall.

## 1000 m string

![Elevation](figures/landing-string-1000m.svg)

| Wall (mm) | Hook (kN) | Stretch (m) | Change (%) | Peak (MPa) | Ratio | Change (%) | Margin |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 14.000 | 752.64 | 0.4599 | +10.11 | 124.60 | 0.3381 | +6.27 | +0.6619 |
| 16.000 | 810.59 | 0.4177 | +0.00 | 117.25 | 0.3182 | +0.00 | +0.6818 |
| 18.000 | 866.87 | 0.3849 | -7.84 | 111.63 | 0.3029 | -4.80 | +0.6971 |

Table 1. Wall sensitivity at 1000 m. Margin equals one minus the stress ratio.

## 2000 m string

![Elevation](figures/landing-string-2000m.svg)

| Wall (mm) | Hook (kN) | Stretch (m) | Change (%) | Peak (MPa) | Ratio | Change (%) | Margin |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 14.000 | 1205.28 | 1.1922 | +7.62 | 186.48 | 0.5061 | +3.72 | +0.4939 |
| 16.000 | 1321.19 | 1.1078 | +0.00 | 179.80 | 0.4879 | +0.00 | +0.5121 |
| 18.000 | 1433.75 | 1.0423 | -5.91 | 174.70 | 0.4741 | -2.83 | +0.5259 |

Table 2. Wall sensitivity at 2000 m. Margin equals one minus the stress ratio.

## 3000 m string

![Elevation](figures/landing-string-3000m.svg)

| Wall (mm) | Hook (kN) | Stretch (m) | Change (%) | Peak (MPa) | Ratio | Change (%) | Margin |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 14.000 | 1657.92 | 2.1971 | +6.12 | 250.85 | 0.6807 | +2.57 | +0.3193 |
| 16.000 | 1831.78 | 2.0705 | +0.00 | 244.55 | 0.6636 | +0.00 | +0.3364 |
| 18.000 | 2000.62 | 1.9723 | -4.74 | 239.75 | 0.6506 | -1.96 | +0.3494 |

Table 3. Wall sensitivity at 3000 m. Margin equals one minus the stress ratio.

Pressure-driven Poisson strain, slip-crush, dynamic heave loads and shear/seal operations in the BOP are not established.

## Reproduce

```sh
export PYTHONPATH=src
python scripts/riser_capability/build_landing_string_worked_configurations.py --check
python -m pytest tests/drilling_riser/test_landing_string.py tests/riser_capability/test_landing_string_worked_configurations.py -q
```

## Run-it-yourself prompt

Increase the overpull by 10 kN. Rebuild without --check and compare the hook change with the change in elastic stretch at each depth.
