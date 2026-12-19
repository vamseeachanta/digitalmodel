# HT-07: Annex 20 ventilated room, four turbulence models

**Answer.** Standard k-epsilon passes and is the model to use for room airflow in this programme. At the two measured sections 90 % of the points are within 10 % of the supply velocity (criterion 80 %), and the figure is the same on all three grids. No other model passes: realizable k-epsilon reaches 62 to 66 %, k-omega SST 56 to 58 % and the Reynolds-stress model 58 %.

The ranking does not depend on the grid. It does rest on one isothermal, two-dimensional room. HT-09 should therefore carry standard k-epsilon with realizable k-epsilon as the second model.

Case matrix entry: HT-07 in the [programme](../../cfd-programme-2026-12.md), Section 7. Inputs: [case.yaml](case.yaml). Full numbers: [results.json](results.json).

## 1. Case

Nielsen's case 2D1: a room 9 m long and 3 m high, with a 0.168 m supply slot under the ceiling on one side and a 0.48 m exhaust slot at the floor on the other. Supply velocity is 0.455 m/s (slot Reynolds number 5 000) with 4 % turbulence intensity. The measurements are laser-Doppler data from an 89.3 mm high model as wide as it is high.

| Item | Value |
|---|---|
| Solver | buoyantSimpleFoam, OpenFOAM v2606, two-dimensional, constant density, no gravity (the specification leaves buoyancy out) |
| k-epsilon, realizable k-epsilon, Reynolds stress (SSG) | Wall functions; the wall cell is 40 mm on every grid. Mean y+ 26 at the ceiling and 17 at the floor (SSG: 24 and 9) |
| k-omega SST | Resolved to the wall, mean y+ 0.4 to 1.0 at the ceiling |
| Schemes | Second order for velocity (linearUpwind); limited linear for turbulence |
| Partition | hierarchical, 6 × 1 × 1, the same for every run |
| Start | Realizable and SSG start from the k-epsilon result on the same mesh; from rest they collapsed or crashed |

Table 1. Set-up.

## 2. Result

Share of measured points within 10 % of the supply velocity, and mean absolute error as a share of it.

| Model, grid | Cells | Both sections | x = H | x = 2H | Line through the slot | Line near the floor | Solver time |
|---|---:|---:|---:|---:|---:|---:|---:|
| k-epsilon, coarse | 47 784 | **90 %** | 80 % (5.6) | 100 % (3.2) | 75 % (6.2) | 96 % (6.2) | 137 s |
| k-epsilon, medium | 106 774 | **90 %** | 80 % (5.7) | 100 % (3.1) | 75 % (6.5) | 96 % (6.3) | 342 s |
| k-epsilon, fine | 239 540 | **90 %** | 80 % (5.7) | 100 % (3.1) | 75 % (6.7) | 96 % (6.3) | 2 752 s |
| Realizable, coarse | 47 784 | 64 % | 52 % (10.9) | 76 % (6.6) | 43 % (13.9) | 25 % (13.2) | 139 s |
| Realizable, medium | 106 774 | 66 % | 52 % (11.0) | 80 % (6.6) | 43 % (14.2) | 25 % (12.8) | 374 s |
| Realizable, fine | 239 540 | 62 % | 48 % (11.0) | 76 % (6.7) | 43 % (14.2) | 29 % (12.2) | 1 756 s |
| k-omega SST, coarse | 58 240 | 58 % | 16 % (15.0) | 100 % (4.9) | 79 % (10.7) | 50 % (10.1) | 181 s |
| k-omega SST, medium | 131 040 | 58 % | 16 % (15.3) | 100 % (5.0) | 79 % (10.9) | 46 % (10.5) | 904 s |
| k-omega SST, fine | 294 480 | 56 % | 12 % (15.5) | 100 % (5.1) | 79 % (11.1) | 46 % (10.8) | 2 483 s |
| Reynolds stress, coarse | 47 784 | 58 % | 24 % (12.3) | 92 % (4.9) | 57 % (16.1) | 68 % (8.5) | 189 s |
| Reynolds stress, medium | 106 774 | 58 % | 24 % (12.5) | 92 % (4.9) | 57 % (16.3) | 71 % (8.5) | 931 s |

Table 2. The pass criterion uses the two vertical sections (50 points). Mass balance is within 0.001 % in every run. Mean absolute error is in brackets, in percent of the supply velocity.

![Velocity profiles of the four models against the measurements](profiles.png)

Figure 1. The finest grid that ran for each model.

**Where the models differ.** At two room heights from the inlet three of the four do well. The section at one room height decides. SST and the Reynolds-stress model put a second recirculating cell there, with air near the floor moving away from the inlet wall; the data show a single cell. Realizable k-epsilon keeps the single cell but makes it about 2.5 times too strong near the floor.

**What k-epsilon still misses.**

- The small corner vortices. Near the ceiling at the far wall the flow turns at 2.74 H against about 2.82 H measured, and the vortex below the inlet is nearly absent (0.11 H against about 0.43 H).
- The 20 % of points outside the band at x = H lie in the lower edge of the jet, where the predicted jet is too thin.

## 3. Grid and iteration checks

| Model | Jet velocity at 2H | Velocity near the floor at 2H | Ceiling drag | Floor drag | Largest drift, fine grid |
|---|---:|---:|---:|---:|---:|
| k-epsilon | 0.4 % | 1.8 % | 0.2 % | 0.03 % | 0.04 % |
| Realizable | 0.3 % | 0.8 % | 0.3 % | 1.9 % | 0.04 % |
| k-omega SST | 1.9 % | 0.3 % | 14.5 % | 8.6 % | 1.5 % |
| Reynolds stress | not established | | | | does not settle |

Table 3. Three-grid uncertainty by component. It is the grid convergence index where the grids converge in order, and three times the spread of the three grids otherwise ([results.json](results.json) says which). Drift is the change between the last two windows of 1 000 iterations, for the worst of six monitored quantities.

- The wall-drag uncertainties of SST are large because its wall cell shrinks with the grid. Those of the wall-function models cover the interior grid only, because the wall cell is held at 40 mm.
- The Reynolds-stress model does not settle. The flow near the floor still moves by 50 to 75 % between windows after 8 000 and 16 000 iterations, and the fine grid stopped with a floating point error after 59 iterations. Its score is a snapshot.
- The fine k-epsilon and realizable runs had a small ripple along the jet under the light relaxation used for speed. A last 8 000 iterations with heavier relaxation removed it. The scores did not change for k-epsilon.

All runs together took 2.8 solver-hours on 6 ranks, against 0.6 planned for six runs of 5 000 iterations. The eleven runs needed 8 000 to 24 000 iterations. The rate was 0.35 to 0.58 µs per cell and iteration for the uninterrupted 8 000-iteration runs.

## 4. Limits

- The models do not share one wall treatment, so Table 2 compares each model with its usual wall treatment, not the models alone.
- Mean y+ of 26 and 17 is below the 30 the programme asks for with wall functions. The 40 mm wall cell already takes a quarter of the supply slot.
- The measured flow is slightly three-dimensional (Nielsen says so), and the measured supply profile peaks at 1.08 times the mean velocity; the CFD uses a uniform 1.0.
- The case has no heat sources. The choice of k-epsilon is not tested for rooms where buoyancy matters; HT-08 and HT-09 test that.

## 5. Reproduce

```sh
alias py='uv run --no-project --python 3.12 --with numpy --with matplotlib --with pyyaml --with xlrd python'
mkdir -p ~/ws/_runs/cfd/ref     # put the measurement file of case.yaml (reference: url) there as annex20-2d-measurements.xls
py scripts/cfd/heat_transfer/ht07_annex20_room.py run
py scripts/cfd/heat_transfer/ht07_annex20_room.py extend --model k-omega-SST --grid medium fine
py scripts/cfd/heat_transfer/ht07_annex20_room.py extend --model Reynolds-stress --grid medium
py scripts/cfd/heat_transfer/ht07_annex20_room.py extend --model k-epsilon --grid fine
py scripts/cfd/heat_transfer/ht07_annex20_room.py extend --heavy --model k-epsilon realizable --grid fine
py scripts/cfd/heat_transfer/ht07_annex20_room.py reduce
```

Raw fields go to `~/ws/_runs/cfd/ht-07` and are not in git. The Reynolds-stress fine grid fails, which stops the first command, so run that model and grid last.

## Reference

Nielsen, P. V. (1990). Specification of a two-dimensional test case. IEA Annex 20, Aalborg University, R9040, ISSN 0902-7513. Report and data: https://www.en.build.aau.dk/web/cfd-benchmarks/two-dimensional-benchmark-test. The data file states no licence, so it is cited and not copied.
