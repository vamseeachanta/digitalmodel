# Mesh machine: native solver results (steps 5 to 9)

Run date 21 December 2026. CalculiX 2.21 (`ccx -v`), Gmsh 4.15.1 (Python API wheel). Hand values and tolerances are those of section 3 of the [plan](mesh-machine-plan.md). No tolerance or hand value was changed.

| Case | Hand value | Native value | Difference | Tolerance | Result |
|---|---:|---:|---:|---:|---|
| Simply supported plate, centre w, 32x32 (mm) | 0.221676 | 0.223621 | +0.877% | 2% | pass |
| Simply supported plate, centre Mx (N mm/mm) | 47.9 | 48.2224 | +0.67% | 5% | pass |
| Clamped plate, centre w, 32x32 (mm) | 0.068796 | 0.0682837 | -0.745% | 2% | pass |
| Clamped plate, centre Mx (N mm/mm) | 23.1 | 22.8131 | -1.24% | 5% | pass |
| Clamped plate, edge Mx (N mm/mm) | -51.3 | -51.605 | +0.59% | 5% | pass |
| Plate reaction (N), both supports | 1000 | 1000 | 0 | 1% | pass |
| Strip, simply supported, w (mm) | 0.78125 | 0.777506 | -0.48% | 2% | pass |
| Strip, simply supported, M (N mm/mm) | 125 | 124.378 | -0.50% | 5% | pass |
| Strip, fixed ends, w (mm) | 0.15625 | 0.155614 | -0.41% | 2% | pass |
| Strip, fixed ends, mid M (N mm/mm) | 41.667 | 41.459 | -0.50% | 5% | pass |
| Nozzle remote hoop, 4 layers, p = 1 MPa (MPa) | 50 | 50.18 | +0.35% | 5% | pass |
| Nozzle remote axial, 4 layers, p = 1 MPa (MPa) | 25 | 24.75 | -1.0% | 5% | pass |
| Tension patch u_x at x = 200 mm (mm) | 0.1 | 0.100000 | 0 | 1% | pass |
| Tension patch reaction (N) | 10000 | 10000 | 0 | 1% | pass |
| Tension patch sigma_x (MPa) | 100 | 100.0000 | 0 | 1% | pass |

Table 1. Native results against hand values. Nozzle rows are the study at p = 2 MPa (100.35 and 49.503 MPa) divided by two.

Notes.

- The simply supported plate ladder gives w = 0.224023, 0.223619, 0.223621 mm. The change between the last two levels is 0.0009%, but its sign reverses, so the screen reports `NOT_ESTABLISHED` (oscillation) on 2.21. The clamped ladder gives 0.0651333, 0.0673694, 0.0682837 mm with changes of 3.32% and 1.34%, so the 2% change screen is not met by the first change either. Both hand-value tolerances are met. The convergence status is not a hand-value miss and was not altered.
- The nozzle study reference uses the thin-wall mean radius (505 mm), giving 50.5 MPa axial at 1 MPa. The closed-end equilibrium value for the modelled wall is p r_i^2 / (r_o^2 - r_i^2) = 24.75 MPa, which equals the native value. The plan values (50 and 25 MPa) use a mean radius of 500 mm; the model has inside radius 500 mm and wall 10.000 mm. The 1.0% difference is geometry, not a solver error.
- The native tension patch test skipped on 2.21 because its gate demanded 2.22 although the DAT parser lists 2.21 as supported. The gate now accepts any version in `DAT_STRESS_VERSIONS` and passes the actual version to the parser.
- Not run: the B32 beam cantilever tests (`test_beam_b32_native.py`, 8 cases) require CalculiX 2.23; installed is 2.21. Release qualification for those is not established. `test_nozzle_fatigue.py` needs no solver.
