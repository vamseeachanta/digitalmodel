# Static flexible riser profiles

Check the cable radius against 6 m and top tension against 1200 kN. For supported configurations require 25 m below the sag and 30 m above the crest. All limits and product inputs in flexible-*.yml are assumed. API 17J and API RP 17B identify the method family only. Storage MBR is recorded separately.

Integrate the inextensible cable from horizontal touchdown. The wave cases vary buoyed length at fixed horizontal tension and lower length. The arch cases vary elevation at fixed horizontal position and upper horizontal force fraction. These are separate installations with different suspended lengths. The arch transmits equal tension, with the support balancing both tangent forces. Its contact radius is not established, so the reported minimum excludes contact.

## Free hanging

![Elevation with independent axis scales](figures/flexible-free.svg)

| Scale | Top kN | Change % | Touchdown kN | Crest kN | Radius m | Sag m | Above crest m |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 1 | 583.65 | +0.00 | 121.35 | n/a | 131.24 | n/a | n/a |

Table 1. Top tension change from scale 1. Base minimum at touchdown.

Bending is neglected. The base boundary lengths sqrt(EI/T) are 0.293 m at the top and 0.642 m at touchdown.

## Lazy wave

![Elevation with independent axis scales](figures/flexible-wave.svg)

| Scale | Top kN | Change % | Touchdown kN | Crest kN | Radius m | Sag m | Above crest m |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 0.9 | 677.57 | -6.99 | 120.00 | 120.00 | 66.67 | 396.96 | 559.91 |
| 1 | 728.51 | +0.00 | 120.00 | 120.00 | 66.67 | 341.86 | 559.91 |
| 1.1 | 789.28 | +8.34 | 120.00 | 120.00 | 66.67 | 276.14 | 559.91 |

Table 2. Top tension change from scale 1. Base minimum at hog.

Bending is neglected. The base boundary lengths sqrt(EI/T) are 0.262 m at the top and 0.645 m at touchdown.

## Lazy S

![Elevation with independent axis scales](figures/flexible-arch.svg)

| Scale | Top kN | Change % | Touchdown kN | Crest kN | Radius m | Sag m | Above crest m |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 0.9 | 833.45 | +0.70 | 93.77 | 343.41 | 101.42 | 195.72 | 530.00 |
| 1 | 827.64 | +0.00 | 87.96 | 365.34 | 95.14 | 220.97 | 500.00 |
| 1.1 | 822.91 | -0.57 | 83.23 | 388.35 | 90.02 | 246.00 | 470.00 |

Table 3. Top tension change from scale 1. Base minimum at touchdown.

Bending is neglected. The base boundary lengths sqrt(EI/T) are 0.246 m at the top and 0.754 m at touchdown.

Dynamic curvature at the hang-off, bend-stiffener sizing, armour stresses and fatigue are not established. See bend_stiffener.py and design_checks_17J.py for separate checks.

## Reproduce

```sh
export PYTHONPATH=src
python scripts/riser_capability/build_flexible_riser_worked_configurations.py --check
python -m pytest tests/subsea/flexible_pipes/test_static_configuration.py tests/riser_capability/test_flexible_riser_worked_configurations.py -q
```

## Run-it-yourself prompt

Change the net uplift per metre. Rebuild without --check and compare the sag clearance margins.
