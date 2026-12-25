# Subsurface buoy equilibrium

The tether must remain taut with tension at least 35% of uplift and inclination at most 5 degrees. Compare each SCR with 1250 kN and each jumper radius with 10 m. All values in bsr-*.yml are assumed. Negative margins in the JSON identify missed criteria. The SCR check covers axial tension only.

The inextensible tether rotates about its foundation. Positive offset is toward the host. Touchdown moves to preserve SCR departure. The jumper length stays fixed. Removing one SCR leaves all jumpers connected. The horizontal residual uses the vertical reaction times the tether slope. Tests independently resolve both axes and compare catenary forces with the weight times elevation change.

## 1500 m water depth

![Schematic, not to scale](figures/bsr-1500m.svg)

| Removed | Uplift factor | Offset m | Tether kN | Change % | Tilt deg | Change % | T/U | SCR ratio | Radius m | Missed limits |
|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---|
| 0 | 0.9 | -41.24 | 4394.51 | -16.96 | 1.818 | +13.31 | 0.543 | 0.696 | 124.78 | None |
| 0 | 1.0 | -36.40 | 5292.03 | +0.00 | 1.604 | +0.00 | 0.588 | 0.697 | 119.94 | None |
| 0 | 1.1 | -32.52 | 6190.18 | +16.97 | 1.433 | -10.66 | 0.625 | 0.697 | 116.24 | None |
| 1 | 0.9 | -20.51 | 5250.54 | -14.62 | 0.904 | +12.55 | 0.648 | 0.697 | 105.71 | None |
| 1 | 1.0 | -18.22 | 6149.78 | +0.00 | 0.803 | +0.00 | 0.683 | 0.697 | 103.84 | None |
| 1 | 1.1 | -16.39 | 7049.19 | +14.63 | 0.722 | -10.08 | 0.712 | 0.697 | 102.37 | None |

Table 1. Changes relative to nominal uplift for the same SCR count.

## 2000 m water depth

![Schematic, not to scale](figures/bsr-2000m.svg)

| Removed | Uplift factor | Offset m | Tether kN | Change % | Tilt deg | Change % | T/U | SCR ratio | Radius m | Missed limits |
|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---|
| 0 | 0.9 | -74.68 | 6133.46 | -19.52 | 2.411 | +10.00 | 0.454 | 0.951 | 180.44 | None |
| 0 | 1.0 | -67.90 | 7621.57 | +0.00 | 2.192 | +0.00 | 0.508 | 0.951 | 168.08 | None |
| 0 | 1.1 | -61.91 | 9112.40 | +19.56 | 1.999 | -8.81 | 0.552 | 0.951 | 158.37 | None |
| 1 | 0.9 | -54.40 | 7282.65 | -17.02 | 1.756 | +10.97 | 0.539 | 0.951 | 147.44 | None |
| 1 | 1.0 | -49.02 | 8776.54 | +0.00 | 1.583 | +0.00 | 0.585 | 0.951 | 140.35 | None |
| 1 | 1.1 | -44.49 | 10271.82 | +17.04 | 1.436 | -9.24 | 0.623 | 0.951 | 134.78 | None |

Table 2. Changes relative to nominal uplift for the same SCR count.

## 2200 m water depth

![Schematic, not to scale](figures/bsr-2200m.svg)

| Removed | Uplift factor | Offset m | Tether kN | Change % | Tilt deg | Change % | T/U | SCR ratio | Radius m | Missed limits |
|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---|
| 0 | 0.9 | -76.36 | 9141.98 | -19.24 | 2.244 | +8.34 | 0.462 | 1.044 | 203.83 | scr_n |
| 0 | 1.0 | -70.48 | 11320.57 | +0.00 | 2.071 | +0.00 | 0.515 | 1.045 | 189.64 | scr_n |
| 0 | 1.1 | -65.07 | 13503.62 | +19.28 | 1.912 | -7.68 | 0.558 | 1.045 | 178.16 | scr_n |
| 1 | 0.9 | -62.43 | 10392.70 | -17.38 | 1.835 | +9.48 | 0.525 | 1.045 | 173.00 | scr_n |
| 1 | 1.0 | -57.02 | 12579.07 | +0.00 | 1.676 | +0.00 | 0.572 | 1.045 | 163.27 | scr_n |
| 1 | 1.1 | -52.28 | 14768.41 | +17.40 | 1.536 | -8.32 | 0.610 | 1.045 | 155.49 | scr_n |

Table 3. Changes relative to nominal uplift for the same SCR count.

Dynamic response, tether fatigue and installation sequence loads are not established.

## Reproduce

```sh
export PYTHONPATH=src
python scripts/riser_capability/build_bsr_worked_configurations.py --check
python -m pytest tests/subsea/riser/test_buoyancy_supported_riser.py tests/riser_capability/test_bsr_worked_configurations.py -q
```

## Run-it-yourself prompt

Vary the host offset and rebuild without --check. Trace the change in jumper radius and compare intact and one-riser-removed tether inclinations.
