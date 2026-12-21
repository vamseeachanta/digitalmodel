# Open-water completion riser

Check positive stress-joint and EDP tension, the 3500 kN frame rating and joint stress below the assumed 0.67 times 450 MPa. Limits are illustrative. ISO 13628-7 and API RP 17G identify the method family only. The YAML inputs adapt the generic open-water test fixture.

The static Hermite beam has a fixed wellhead and 2% rotary offset. Pressure, effective tension and curvature give the larger bore or outer fibre von Mises stress. Independent offset stress verification is not established. The JSON includes the independent weight ledger and the release work balance. The WKB string omits bending and support details. Differences from the beam are diagnostics with no assumed tolerance.

## 500 m water depth

![Stack, schematic](figures/cwo-500m.svg)

| Top kN | Joint kN | EDP kN | Stress ratio | Change % |
|---:|---:|---:|---:|---:|
| 1568.0 | 873.4 | 657.6 | 0.7296 | -1.84 |
| 1600.0 | 905.4 | 689.6 | 0.7433 | +0.00 |
| 1760.0 | 1065.4 | 849.6 | 0.8103 | +9.02 |

Table 1. Tension sensitivity relative to the middle row.

0 of the three settings exceed the assumed joint limit.

| Mode | Beam s | String s |
|---:|---:|---:|
| 1 | 11.8151 | 15.6700 |
| 2 | 5.9036 | 7.8350 |
| 3 | 3.9331 | 5.2233 |
| 4 | 2.9474 | 3.9175 |
| 5 | 2.3559 | 3.1340 |

Table 2. Period comparison at the base tension.

Rigid EDP release at 0.1 s gives momentum 60962.4 N s and kinetic energy 15504.5 J.

## 1000 m water depth

![Stack, schematic](figures/cwo-1000m.svg)

| Top kN | Joint kN | EDP kN | Stress ratio | Change % |
|---:|---:|---:|---:|---:|
| 2156.0 | 1107.5 | 891.8 | 0.8946 | -1.84 |
| 2200.0 | 1151.5 | 935.8 | 0.9114 | +0.00 |
| 2420.0 | 1371.5 | 1155.8 | 0.9938 | +9.04 |

Table 3. Tension sensitivity relative to the middle row.

0 of the three settings exceed the assumed joint limit.

| Mode | Beam s | String s |
|---:|---:|---:|
| 1 | 20.0933 | 23.1061 |
| 2 | 10.0403 | 11.5530 |
| 3 | 6.6918 | 7.7020 |
| 4 | 5.0177 | 5.7765 |
| 5 | 4.0130 | 4.6212 |

Table 4. Period comparison at the base tension.

Rigid EDP release at 0.1 s gives momentum 82576.7 N s and kinetic energy 19454.6 J.

## 2000 m water depth

![Stack, schematic](figures/cwo-2000m.svg)

| Top kN | Joint kN | EDP kN | Stress ratio | Change % |
|---:|---:|---:|---:|---:|
| 2940.0 | 1183.8 | 968.1 | 1.0414 | -1.90 |
| 3000.0 | 1243.8 | 1028.0 | 1.0616 | +0.00 |
| 3300.0 | 1543.8 | 1328.0 | 1.1616 | +9.43 |

Table 5. Tension sensitivity relative to the middle row.

3 of the three settings exceed the assumed joint limit.

| Mode | Beam s | String s |
|---:|---:|---:|
| 1 | 35.6560 | 38.4083 |
| 2 | 17.8035 | 19.2042 |
| 3 | 11.8656 | 12.8028 |
| 4 | 8.8979 | 9.6021 |
| 5 | 7.1176 | 7.6817 |

Table 6. Period comparison at the base tension.

Rigid EDP release at 0.1 s gives momentum 87805.3 N s and kinetic energy 13476.0 J.

Dynamic response, weak-link sizing and a landing string inside a drilling riser are not covered.

## Reproduce

```sh
export PYTHONPATH=src
python scripts/riser_capability/build_cwo_riser_worked_configurations.py --check
python -m pytest tests/riser_capability/test_cwo_riser_worked_configurations.py -q
```

## Run-it-yourself prompt

Reduce the frame rating and rebuild without --check. Compare rating margins with the joint ratios.
