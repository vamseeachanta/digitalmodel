# cav-02: Betts and Bokhari tall cavity from the OpenFOAM tutorial

**Answer.** The OpenFOAM `buoyantCavity` tutorial, with k-omega SST on three meshes, matches the measured temperatures of Betts and Bokhari (2000) to 1.7 to 5.6 % RMS of the 19.6 K plate difference. It does not match the velocities. In the middle of the cavity (y/H 0.3 to 0.7) both wall jets peak 14 to 38 % faster than measured. Near the ends (y/H 0.1 and 0.9) they agree within 7.2 %. The mean Nusselt number is 4.63 against 5.85 measured, 20.8 % low. Mesh refinement from the tutorial mesh to the fine mesh changes these figures by 3.4 % or less (fine-mesh GCI: 0.3 % on the Nusselt number and 1.0 to 1.8 % on the mid-height peaks). The turbulence model is therefore the cause, not the mesh. This repeats the HT-01 finding ([ht-01-tall-cavity](../ht-01-tall-cavity/README.md)) from an independent mesh family, the uniform tutorial mesh. In closed-enclosure CFD of this kind, SST heat flow should be quoted as about 20 % low.

| y/H | Peak down, expt (m/s) | CFD (m/s) | Diff | Peak up, expt (m/s) | CFD (m/s) | Diff | Core T, expt (°C) | CFD (°C) | Diff, % of ΔT | T RMS, % of ΔT | V RMS, % of peak |
|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| 0.1 | -0.101 | -0.106 | +5.0 % | 0.193 | 0.179 | -7.2 % | 20.70 | 19.70 | -5.1 % | 4.1 % | 7.5 % |
| 0.3 | -0.135 | -0.155 | +14.5 % | 0.142 | 0.196 | +37.9 % | 24.45 | 23.05 | -7.1 % | 5.6 % | 18.2 % |
| 0.4 | -0.127 | -0.164 | +29.3 % | 0.146 | 0.183 | +25.1 % | 25.16 | 24.15 | -5.2 % | 4.4 % | 19.6 % |
| 0.5 | -0.135 | -0.173 | +27.9 % | 0.140 | 0.174 | +24.5 % | 25.22 | 24.73 | -2.5 % | 2.9 % | 16.8 % |
| 0.6 | -0.144 | -0.181 | +25.4 % | 0.139 | 0.166 | +19.1 % | 25.25 | 25.30 | +0.3 % | 2.4 % | 21.2 % |
| 0.7 | -0.150 | -0.192 | +27.7 % | 0.131 | 0.156 | +18.9 % | 25.64 | 26.17 | +2.7 % | 3.2 % | 13.9 % |
| 0.9 | -0.180 | -0.178 | -1.1 % | 0.103 | 0.108 | +4.8 % | 29.85 | 29.67 | -0.9 % | 1.7 % | 7.4 % |

Table 1. Fine mesh (651 000 cells) against the measurements at the seven measured heights, on the plane z = 0. Peak differences compare magnitudes, so + means the CFD jet is faster than measured; the down peak is at the cold wall, the up peak at the hot wall. A temperature percentage is of the plate difference ΔT = 19.6 K, since a percentage of an absolute temperature has no meaning. Core T is the mean over the measured points in the middle half of the gap. RMS differences use the CFD profile interpolated to the measured points; velocity RMS is relative to the largest measured |V| at that height. Source: [results/comparison.csv](results/comparison.csv) (all three meshes).

![Profiles on three meshes against the measurements](profiles.png)

Figure 1. Temperature (top) and vertical velocity (bottom) on the three meshes; circles are the measurements. The three meshes nearly coincide. In the middle heights the CFD jets are too fast and the core velocity gradient is too steep, which means the model gives too little turbulent mixing across the gap.

## 1. Case

| Item | Value |
|---|---|
| Experiment | Betts and Bokhari (2000), air, 76 mm × 2180 mm × 520 mm (width × height × depth), cold wall 15.0 °C, hot wall 34.6 °C, the lower of their two temperature differences; Ra 0.86 × 10⁶ on the width |
| Reference data | ERCOFTAC case 79 mean T and V profiles at y/H = 0.1, 0.3, 0.4, 0.5, 0.6, 0.7, 0.9, as shipped in the tutorial's `validation/exptData`; read from the OpenFOAM installation, not copied into git |
| Solver | `buoyantSimpleFoam`, OpenFOAM v2606, perfect gas, constant properties, no radiation; ends and front/back walls adiabatic |
| Turbulence model | k-omega SST (tutorial default), wall functions with the automatic low-Re blending of v2606 |
| Schemes | tutorial: bounded `limitedLinear 0.2` for U, h and turbulence |
| Partition | hierarchical along the height, 8, 12 and 16 ranks |

Table 2. Set-up.

**Why k-omega SST.** It is the tutorial's model, so the rung tests the shipped case as users get it. It integrates to the wall: the first cell centre on the hot and cold walls sits at y+ 1.1 to 2.4 (Table 4), which SST handles without relying on a log-law. HT-01 has already compared SST-LM, GEKO and Launder-Sharma k-epsilon on its own mesh family. All of them miss the mid-height peak velocities by 20 % or more: the SST-type models are too fast and Launder-Sharma is too slow. Another model would not have changed the outcome of this rung.

**Changes to the tutorial** (all in [case/](case), marked in the files):

| File | Tutorial | Here | Why |
|---|---|---|---|
| `system/fvSolution`, relaxation of h | 0.3 | 0.8 | At 0.3 the core temperature still rose 0.8 K between iterations 2000 and 3000 on the tutorial mesh; at 0.8 it changed 0.01 K |
| `0.orig/T`, initial field | 293 K | 297.95 K | Mean of the plate temperatures; shortens the start-up |
| `system/controlDict` | 1000 iterations, write every 50 | 3000 (fine: 2000), write every 1000; `wallHeatFlux` and `yPlus` function objects | Converged result, drift check between the last two writes, Nusselt number and y+ |
| `system/decomposeParDict` | none | added | Parallel runs |
| `system/blockMeshDict` | 35 × 150 × 15 | the same; `run_all.sh` sets the cells per mesh | Mesh family |

Table 3. Changes to the tutorial input. Boundary conditions, properties, schemes and the sampling lines are the tutorial's.

## 2. Mesh sensitivity

| Mesh | Cells (x × y × z) | Nu hot / cold | Nu vs 5.85 | Peak down / up at y/H 0.5 (m/s) | T RMS, all heights | V RMS, all heights | Heat balance | y+ mean, hot / cold | Drift T / V, last 1000 it. | Drift q, last 500 it. |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| coarse (tutorial) | 78 750 (35 × 150 × 15) | 4.71 / 4.66 | -19.9 % | -0.178 / 0.180 | 4.4 % | 19.3 % | 1.07 % | 2.30 / 2.39 | 0.492 K / 4.7 mm/s | +0.05 % |
| medium | 216 090 (49 × 210 × 21) | 4.67 / 4.63 | -20.5 % | -0.175 / 0.176 | 4.0 % | 17.1 % | 0.68 % | 1.64 / 1.70 | 0.039 K / 7.4 mm/s | -0.02 % |
| fine | 651 000 (70 × 300 × 31) | 4.65 / 4.62 | -20.8 % | -0.173 / 0.174 | 3.7 % | 15.8 % | 0.57 % | 1.14 / 1.19 | 0.061 K / 1.7 mm/s | -0.11 % |
| Measured | | 5.85 | | -0.135 / 0.140 | | | | | | |

Table 4. Three meshes, uniform spacing as in the tutorial, refined by about 1.42 in each direction per step. The T and V RMS columns combine all seven heights. Heat balance is |q_hot + q_cold| / q_hot. Drift T / V is the largest change of any sampled point between the last two writes (iterations 2000 to 3000; fine 1000 to 2000). Source: [results/mesh_summary.csv](results/mesh_summary.csv).

| Quantity, fine mesh | Value | Uncertainty | Method |
|---|---:|---:|---|
| Mean Nusselt number | 4.63 | 0.27 % | GCI, observed order 2.64 |
| Peak down velocity, y/H 0.5 | -0.173 m/s | 1.75 % | GCI, observed order 1.73 |
| Peak up velocity, y/H 0.5 | 0.174 m/s | 1.04 % | GCI, observed order 2.33 |

Table 5. Numerical uncertainty, Roache GCI with safety factor 1.25 and r = 1.42 ([numerical uncertainty](../../numerical-uncertainty.md)). All three quantities converge monotonically.

The comparison errors (21 % on the Nusselt number, 25 to 28 % on the mid-height peaks) are 15 to 80 times the numerical uncertainty. The mesh is not the cause. The peaks fall slowly with refinement, towards the HT-01 values on graded meshes (-0.167 / 0.169 m/s, Nu 4.68), so the two mesh families agree within 4 % (Nusselt number 1.1 %, peaks 3.0 and 3.6 %).

The heat balance misses HT-01's 0.5 % limit on all three meshes (1.07, 0.68 and 0.57 %). It falls with refinement, so it is a discretisation error of the uniform tutorial mesh at the walls; HT-01's wall-graded meshes give 0.20 % (coarse) and 0.04 % or less (medium, fine). The coarse mesh has a 0.49 K drift at y/H 0.9 next to the cold wall, which is unsteadiness in the top corner, not a trend: its wall heat flow changed 0.05 % over the last 500 iterations.

**Iteration counts.** Coarse and medium start from rest and run 3000 iterations. The fine mesh starts from the medium solution (`mapFields`) and runs 2000. From rest, its first trial still drifted 1 % in wall heat flow per 500 iterations at iteration 3000. A second trial, started from the medium solution, reached the 900 s limit at iteration 1187 while the host was heavily loaded (Table 6).

## 3. Run times

| Mesh | Cells | Ranks | Iterations | Mesh, s | Solver, s | Total incl. sampling, s |
|---|---:|---:|---:|---:|---:|---:|
| coarse | 78 750 | 8 | 3000 | 1.0 | 56.3 | 59.3 |
| medium | 216 090 | 12 | 3000 | 5.0 | 169.0 | 179.2 |
| fine | 651 000 | 16 | 2000 | 14.9 | 812.6 | 840.6 |

Table 6. Wall-clock times on a 20-core Arm host (Cortex-X925), [results/run_times.csv](results/run_times.csv). Every run is under the 15 min limit, which `run_all.sh` enforces with a 900 s timeout per solver run. The host was shared with other jobs: the load average was 35 to 54 during the fine run. In the first trial, at a load average of about 30, the fine mesh ran 3000 iterations in 635 s.

## 4. Reproduce

```sh
. /usr/lib/openfoam/openfoam2606/etc/bashrc     # or set FOAM_BASHRC
docs/domains/cfd/runs/cav-02-tall-cavity/run_all.sh            # all three meshes, then postprocess.py
docs/domains/cfd/runs/cav-02-tall-cavity/run_all.sh coarse     # one mesh
python docs/domains/cfd/runs/cav-02-tall-cavity/postprocess.py --run-root ~/ws/_runs/cfd/cav-02
python -m pytest tests/cfd/test_cav02_tall_cavity.py           # post-processing on a stored result, < 1 s
```

Raw cases go to `$CAV02_RUN_ROOT` (default `~/ws/_runs/cfd/cav-02`), outside git. `postprocess.py` needs numpy, and matplotlib for the figure. It writes `results/comparison.csv`, `mesh_summary.csv`, `profiles_cfd.csv` (CFD profiles on the sampling lines, 41 kB), `results.md` and `profiles.png`. The test checks the readers, the comparison arithmetic, the Nusselt number and the GCI on a stored coarse-mesh profile and its wall heat flow ([tests/cfd/fixtures/cav02](../../../../../tests/cfd/fixtures/cav02)). Where the tutorial is installed, it also checks that the stored table reproduces from the measured files.

## 5. Limits

- Only k-omega SST was run. The model comparison is in HT-01, Section 4.
- The reference Nusselt number of 5.85 is the ERCOFTAC UFR 4-10 value used by HT-01 and is quoted, not re-derived. The measured temperature slopes at the walls give 6.5 to 6.9 at mid-height (HT-01, Section 3), so the low CFD value is not an artefact of the reference.
- The measured data have no stated uncertainty in the shipped files, and their licence is not stated (registry entry HT-01), so they are read at run time and not copied.
- No radiation, wall conduction or end-wall heat loss is modelled. The experiment's partly conducting end walls are taken as adiabatic, which is one candidate cause of the core temperature error at y/H 0.1 and 0.3 (5 to 7 % of ΔT low).
- No buoyancy production term is used in the turbulence equations; neither is it in HT-01.
- The sampling lines lie on mesh face planes in y on all three meshes (the tutorial heights are multiples of 1/150 of H). The sample uses the tutorial's `cellPointFace` interpolation.

## Continual improvement

- Run SST with the buoyancy production term (`kOmegaSST` with the `buoyancyTurbSource` fvOption, or `buoyantKEpsilon`; both are in v2606) on the medium mesh. The missing mixing in the core is the main suspect, and this is the cheapest test of it.
- Add a run timer that writes the host load next to each time in `run_times.csv`, so that times from a shared host can be compared.
- Drive the iteration count from the drift: stop when the wall heat flow changes less than 0.05 % per 500 iterations, not at a fixed count.
- Record a pass/fail line per HT-01 criterion in `results.md` so that both rungs report the same way, and add cav-02 to the benchmark registry once a model passes.
- Next rung: a transient (LES or unsteady RANS) run of the same cavity, or the higher temperature difference of the experiment (39.9 K, Ra 1.43 × 10⁶).

## References

1. Betts, P. L., Bokhari, I. H. (2000). Experiments on turbulent natural convection in an enclosed tall cavity. Int. J. Heat and Fluid Flow 21(6):675-683. https://doi.org/10.1016/S0142-727X(00)00033-3
2. ERCOFTAC classic database, case 79 (profiles shipped with the OpenFOAM v2606 tutorial `heatTransfer/buoyantSimpleFoam/buoyantCavity`).
3. Roache, P. J. (1998). Verification and Validation in Computational Science and Engineering. Hermosa. Grid convergence index.
