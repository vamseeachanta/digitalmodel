# Top-tensioned casing under offset

The 1.2 tension factor falls below the assumed minimum of 1.25 at every depth. Read each remaining check separately. The JSON contains full precision margins.

All inputs are assumed in the three ttr-*.yml examples. The screen requires positive base tension, stroke at most 0.5 m and end stress divided by 450 MPa at most 0.67. These are illustrative limits. API STD 2RD compliance is not established.

Steel and fluid weight less displaced seawater gives w. Tension rises from top tension minus wL at the wellhead to the specified factor times wL at the surface. The pinned variable-tension solver supplies end slopes. No rotation limit was supplied. The figures exaggerate offset.

Stroke budgets the chord increase plus the magnitude of the elastic change for a prescribed 100 kN tension increment at fixed pressure. The bottom 5 m joint has the same section as the casing. No clamp stiffness is modelled. The closed-end wall force includes internal and external pressure thrust. Hydrostatic gradients use the case densities and standard gravity. The bore stress includes radial stress. The inner string adds weight only.

## 1000 m casing

![Pinned casing at 1000 m](figures/ttr-1000m.svg)

At the base choice the top and lower bore stresses are 125.72 and 61.05 MPa. End slopes from bottom to top are 0.06842 and -0.00151 rad. Chord and elastic contributions are 0.2000 and 0.0377 m.

| Factor | Wall (mm) | Top (kN) | Base (kN) | Stroke (m) | Stress ratio | Change (%) | Missed limits |
|---:|---:|---:|---:|---:|---:|---:|---|
| 1.2 | 16.000 | 1082.3 | 180.4 | 0.2420 | 0.2619 | -6.25 | factor |
| 1.2 | 18.000 | 1191.2 | 198.5 | 0.2377 | 0.2503 | -10.43 | factor |
| 1.2 | 20.000 | 1298.1 | 216.3 | 0.2342 | 0.2413 | -13.62 | factor |
| 1.4 | 16.000 | 1262.7 | 360.8 | 0.2420 | 0.2906 | +4.01 | None |
| 1.4 | 18.000 | 1389.8 | 397.1 | 0.2377 | 0.2794 | +0.00 | None |
| 1.4 | 20.000 | 1514.4 | 432.7 | 0.2342 | 0.2708 | -3.06 | None |
| 1.6 | 16.000 | 1443.0 | 541.1 | 0.2420 | 0.3205 | +14.72 | None |
| 1.6 | 18.000 | 1588.3 | 595.6 | 0.2377 | 0.3096 | +10.82 | None |
| 1.6 | 20.000 | 1730.8 | 649.0 | 0.2342 | 0.3013 | +7.84 | None |

Table 1. Stress ratio change relative to factor 1.4 and 18.000 mm wall at 1000 m.

## 1500 m casing

![Pinned casing at 1500 m](figures/ttr-1500m.svg)

At the base choice the top and lower bore stresses are 164.97 and 64.12 MPa. End slopes from bottom to top are 0.06056 and 0.00214 rad. Chord and elastic contributions are 0.3000 and 0.0379 m.

| Factor | Wall (mm) | Top (kN) | Base (kN) | Stroke (m) | Stress ratio | Change (%) | Missed limits |
|---:|---:|---:|---:|---:|---:|---:|---|
| 1.2 | 20.000 | 2295.1 | 382.5 | 0.3414 | 0.3296 | -10.08 | factor |
| 1.2 | 22.000 | 2494.2 | 415.7 | 0.3379 | 0.3225 | -12.03 | factor |
| 1.2 | 24.000 | 2690.2 | 448.4 | 0.3350 | 0.3168 | -13.57 | factor |
| 1.4 | 20.000 | 2677.6 | 765.0 | 0.3414 | 0.3733 | +1.83 | None |
| 1.4 | 22.000 | 2909.9 | 831.4 | 0.3379 | 0.3666 | +0.00 | None |
| 1.4 | 24.000 | 3138.5 | 896.7 | 0.3350 | 0.3613 | -1.45 | None |
| 1.6 | 20.000 | 3060.1 | 1147.5 | 0.3414 | 0.4180 | +14.03 | None |
| 1.6 | 22.000 | 3325.6 | 1247.1 | 0.3379 | 0.4117 | +12.29 | None |
| 1.6 | 24.000 | 3586.9 | 1345.1 | 0.3350 | 0.4066 | +10.91 | None |

Table 2. Stress ratio change relative to factor 1.4 and 22.000 mm wall at 1500 m.

## 2000 m casing

![Pinned casing at 2000 m](figures/ttr-2000m.svg)

At the base choice the top and lower bore stresses are 205.75 and 69.06 MPa. End slopes from bottom to top are 0.05592 and 0.00426 rad. Chord and elastic contributions are 0.4000 and 0.0377 m.

| Factor | Wall (mm) | Top (kN) | Base (kN) | Stroke (m) | Stress ratio | Change (%) | Missed limits |
|---:|---:|---:|---:|---:|---:|---:|---|
| 1.2 | 24.000 | 4014.4 | 669.1 | 0.4405 | 0.4024 | -11.99 | factor |
| 1.2 | 26.000 | 4314.3 | 719.1 | 0.4377 | 0.3981 | -12.92 | factor |
| 1.2 | 28.000 | 4610.1 | 768.3 | 0.4352 | 0.3947 | -13.68 | factor |
| 1.4 | 24.000 | 4683.5 | 1338.1 | 0.4405 | 0.4611 | +0.85 | None |
| 1.4 | 26.000 | 5033.4 | 1438.1 | 0.4377 | 0.4572 | +0.00 | None |
| 1.4 | 28.000 | 5378.4 | 1536.7 | 0.4352 | 0.4541 | -0.69 | None |
| 1.6 | 24.000 | 5352.5 | 2007.2 | 0.4405 | 0.5207 | +13.88 | None |
| 1.6 | 26.000 | 5752.4 | 2157.2 | 0.4377 | 0.5171 | +13.09 | None |
| 1.6 | 28.000 | 6146.8 | 2305.0 | 0.4352 | 0.5141 | +12.45 | None |

Table 3. Stress ratio change relative to factor 1.4 and 26.000 mm wall at 2000 m.

Dynamic tensioner response, keel-joint contact, clamped joint bending, VIV and fatigue are not established. Limit comparisons in the tests check the uniform beam only. The variable-tension slopes have no independent case-specific reference.

## Reproduce

```sh
export PYTHONPATH=src
python scripts/riser_capability/build_ttr_worked_configurations.py --check
python -m pytest tests/subsea/riser/test_ttr_screening.py tests/riser_capability/test_ttr_worked_configurations.py -q
```

## Run-it-yourself prompt

Change the tension increment in one case. Rebuild without --check and explain which stroke margins change and why the final stresses stay fixed.
