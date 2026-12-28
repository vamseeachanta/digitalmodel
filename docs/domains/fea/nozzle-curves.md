# Nozzle utilization curves: six public NPS rows, native (mesh machine step 10)

Four of six sizes qualify. NPS 4 and NPS 6, Sch 40 and Sch 80, give native pressure curves from 0.5 to 2.0 MPa. At each of them the junction membrane+bending stress intensity governs. Per MPa it is 121.8 to 172.0 MPa, against 51.9 MPa at the far shell. **NPS 2 Sch 40 and Sch 80 are not established.** Their junction SCL values change by less than 0.6% across the five-mesh ladder, but the changes reverse sign, so the step 8 mesh screen reports oscillation (Sch 40) or divergence (Sch 80). Those two sizes remain listed and produce no curve. No code acceptance is claimed. Owner decision M01 (design code and edition) and M05 (classification) are open, so each ratio is stress intensity divided by a stated allowable input S, not a code limit.

Run date 21 December 2026, CalculiX 2.21 and Gmsh 4.15.1. Plan: [mesh-machine-plan.md](mesh-machine-plan.md), section 3, step 10.

## Dimension source

The dimensions come from a public page: Wikipedia, *Nominal Pipe Size*, revision 1392330111 of 19 December 2026. The rows are in the tables "NPS 1/8 to NPS 3+1/2" and "NPS 4 to NPS 9", columns Sch. 40 and Sch. 80. Inch values are used as printed, with 1 in = 25.4 mm exactly. The page states that its tables are based on ASME B36.10M and B36.19M. Those standards are licensed and were not consulted. No edition of them is claimed. Independent review of each row is **not established**. The rows are in `PUBLIC_DIMENSIONS` in `src/digitalmodel/fea/mesh_machine/catalog.py`.

## Model and method

- Shell. Inside diameter 1000 mm, wall 10.000 mm, half length 1200 mm. The shell is closed by end tractions. This is the step 8 quarter model in `components/nozzle.py` and its `.geo` file. The mesh topology is unchanged.
- Nozzle. A radial set-in neck with the row's nominal bore and nominal wall. The neck projects 100 mm and is closed by end tractions. The wall is nominal, with no corrosion allowance and no mill deduction. Reinforcement pads and welds are not modelled.
- Material. Linear elastic, E = 200000 MPa, ν = 0.3, C3D20R elements.
- Mesh screen. The step 8 ladder runs at 2.0 MPa: three global meshes and two corner bisections. The checks are remote thin-wall agreement within 5%, reaction balance within 1%, and the plan's 5% two-change screen on the crown and junction SCLs. Any failure gives `NOT_ESTABLISHED`.
- Pressure range. The finest mesh (4 layers, 2 corner splits, 14016 elements) is also solved at 0.5, 1.0 and 1.5 MPa. Both stress intensity and signed stress tensors per unit pressure must agree with the 2 MPa reference within 0.5%. Each tensor comparison divides the largest absolute component difference by the largest absolute reference component.
- SCLs. These are the plan's three through-wall lines in the longitudinal plane: far (the shell bottom, 180° from the nozzle), crown (the shell wall one shell thickness beyond the nozzle OD) and junction (the shell wall at the nozzle OD). Tensors are linearised with the existing straight-SCL routine.
- Stress intensity. SI is the Tresca value, the largest principal difference. The membrane value is the Tresca of the membrane tensor. The membrane+bending value is the larger face Tresca of membrane plus bending. Signed tensors are interpolated between native pressures before the invariant is taken. No stress category (Pm, PL, Pb, Q) is assigned.

## Results

The 27 December 2026 rerun with Gmsh 4.15.1 and CalculiX 2.21 reproduced all six decisions and the four governing ratios below. The stored tensors remain from 21 December. Their six updated `linearity_pct` values agree with the rerun. The largest deviation occurs at the far inner face of NPS 4 Sch 40. Scaling its hoop stress from 0.5 to 2 MPa gives 100 × |4 × 25.3731375 − 101.49203203125| / 101.49203203125 = **0.00051035%**.

All 48 solves (six sizes × five meshes at 2 MPa plus three lower pressures per size) met the 1% force and moment limits. Summing all nodal forces and their moments about the origin gave maximum residuals of 0.00001243% of the shell end thrust and 0.00000641% of thrust × half length. Each finest mesh carried 2048 shell and 384 bore pressure faces, with tensile tractions on 288 shell and 96 nozzle end faces.

| Size | OD (mm) | Wall (mm) | d/D | Status | Remote err (%) | SI/p far M, M+B | SI/p crown M, M+B | SI/p junction M, M+B | Governing ratio at 2 MPa | p at SI = S (MPa) |
|---|---:|---:|---:|---|---:|---|---|---|---|---|
| NPS 2 Sch 40 | 60.325 | 3.912 | 0.060 | NOT_ESTABLISHED | 2.77 | 50.9, 51.9 | 75.9, 80.2 | 94.4, 124.9 | not established | not established |
| NPS 2 Sch 80 | 60.325 | 5.537 | 0.060 | NOT_ESTABLISHED | 2.77 | 50.9, 51.9 | 70.3, 76.1 | 83.4, 110.2 | not established | not established |
| NPS 4 Sch 40 | 114.300 | 6.020 | 0.114 | REFERENCE_MATCH | 2.57 | 50.8, 51.9 | 95.0, 99.4 | 107.5, 145.5 | junction M+B, 2.911 | 0.687 |
| NPS 4 Sch 80 | 114.300 | 8.560 | 0.114 | REFERENCE_MATCH | 2.57 | 50.8, 51.9 | 84.4, 87.2 | 91.2, 121.8 | junction M+B, 2.436 | 0.821 |
| NPS 6 Sch 40 | 168.275 | 7.112 | 0.168 | REFERENCE_MATCH | 2.38 | 50.8, 52.0 | 116.0, 127.6 | 131.1, 172.0 | junction M+B, 3.441 | 0.581 |
| NPS 6 Sch 80 | 168.275 | 10.973 | 0.168 | REFERENCE_MATCH | 2.38 | 50.8, 52.0 | 96.7, 100.0 | 102.5, 135.1 | junction M+B, 2.702 | 0.740 |

Table 1. SI/p is the stress intensity per unit pressure (MPa/MPa) at 2.0 MPa on the finest mesh. M is membrane and M+B is membrane+bending. d/D is nozzle OD over shell ID. "Remote err" is the largest deviation from the thin-wall hoop, axial and von Mises values over all five meshes. The last two columns use the illustrative stated input S = 100 MPa, which is not a code allowable. For any other S, the ratio is (SI/p)·p/S. NPS 2 SI/p values are shown for information only and have no curve.

![Stress intensity ratio vs pressure](nozzle-curves/utilization.svg)

Figure 1. SI/S against internal pressure for each size, S = 100 MPa as a stated input. The dotted line marks SI = S.

For the four qualified sizes, the junction membrane+bending stress intensity is 2.3 to 3.3 times the far-shell value. The thinner Sch 40 neck raises it by 19 to 27% over Sch 80 of the same NPS. The far SCL gives 50.8 to 50.9 MPa/MPa membrane. The thin-wall closed-cylinder value at the 505 mm mean radius is p·r/t + 0.5p = 50.5 + 0.5 = 51.0 MPa/MPa, taking the radial stress as the mean of −p and 0.

## Validity limits

The curves apply only in the following conditions:

- internal pressure from 0.5 to 2.0 MPa, the natively run range. `UtilizationCurve.at` raises outside it, and there is no extrapolation.
- the shell above (1000 mm ID, 10.000 mm wall) with d/D from 0.114 to 0.168, nominal walls, and a radial set-in nozzle without a pad.
- linear elastic material. Ratios above 1 at S = 100 MPa are elastic arithmetic, not a prediction of yield or collapse.

Not assessed: external nozzle loads (the quarter model carries pressure only), a nozzle-neck SCL, corroded or minimum-tolerance walls, peak and fatigue stress, plastic collapse, local failure, buckling, and other shells, materials and temperatures. The corner peak at the junction edge grows without a limit under refinement. At 2.0 MPa its von Mises value rises from 160.6 to 241.3 MPa on NPS 4 Sch 80, with observed order −0.68 to −1.52 across the sizes. It is kept as a diagnostic and is not used. The ladder's junction screen uses von Mises of the linearised tensors, as in step 8. The curves use Tresca.

## Reproduce

```sh
python -m examples.calculix.nozzle_curves run "$TMPDIR/native" docs/domains/fea/nozzle-curves/native-results.json
python -m examples.calculix.nozzle_curves plot docs/domains/fea/nozzle-curves/native-results.json docs/domains/fea/nozzle-curves/utilization.svg "$TMPDIR/table.md" --allowable-mpa 100
python -m pytest tests/structural/mesh_machine/test_nozzle_curves.py
```

`run` takes about 12 minutes on 6 parallel processes. `native-results.json` holds every native tensor, status, ladder history and validity record. `plot` reads only that file. The hand-worked oracles are in the test module docstring. The slow test `test_native_nps4_sch80` reruns one qualified size at 1.0 and 2.0 MPa. It checks qualification, the remote membrane ratio of 1.02 ± 5% and the governing junction SCL.

## Continual improvement

Retain the force and moment residuals for each pressure and mesh in future native records so the balance margin can be checked without rerunning the solver.
