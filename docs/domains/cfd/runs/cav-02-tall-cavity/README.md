# cav-02: Betts and Bokhari tall cavity from the OpenFOAM tutorial

**Answer.** On the fine mesh (651 000 cells), the OpenFOAM `buoyantCavity` tutorial with k-omega SST matches the measured temperatures of Betts and Bokhari (2000) to 1.7 to 5.6 % RMS of the 19.6 K plate difference; on the tutorial (coarse) mesh the RMS reaches 6.6 %. It does not match the velocities. On the fine mesh, in the middle of the cavity (y/H 0.3 to 0.7), both wall jets peak 14 to 38 % faster than measured; near the ends (y/H 0.1 and 0.9) they agree within 7.2 %. The fine-mesh Nusselt number is 4.63 as the mean of the two walls against 5.85 measured, 20.8 % low (hot wall alone: 4.65, 20.6 % low). From the tutorial mesh to the fine mesh the mean Nusselt number and the two peaks at y/H 0.5 change by 3.3 % or less (-1.1, -3.2 and -3.3 %), but other peaks change by up to 9.4 % (down peak at y/H 0.9), and the up-peak excess at y/H 0.3 falls from 47.9 to 37.9 %. The fine-mesh GCI, with the actual refinement ratios, is 0.2 % on the Nusselt number and 0.8 to 1.4 % on the mid-height peaks; the comparison errors are 16 to 122 times these uncertainties. The discrepancy therefore persists under mesh refinement. These runs do not establish its cause: only SST was run, the end walls are adiabatic while the experiment reports that its partly conducting ends enhance turbulence, and the heat balance misses HT-01's 0.5 % limit on every mesh. They support no general correction factor for SST heat flow. The mid-height fine-mesh figures agree with HT-01's graded meshes ([ht-01-tall-cavity](../ht-01-tall-cavity/README.md)) within 3.3 %.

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

Figure 1. Temperature (top) and vertical velocity (bottom) on the three meshes; circles are the measurements. The three meshes nearly coincide. In the middle heights the CFD jets are too fast and the core velocity gradient is too steep, which is consistent with too little turbulent mixing across the gap; these runs do not show whether the turbulence model or the end-wall treatment causes it.

## 1. Case

| Item | Value |
|---|---|
| Experiment | Betts and Bokhari (2000), air, 76 mm × 2180 mm × 520 mm (width × height × depth), cold wall 15.0 °C, hot wall 34.6 °C, the lower of their two temperature differences; Ra 0.86 × 10⁶ on the width |
| Reference data | ERCOFTAC case 79 mean T and V profiles at y/H = 0.1, 0.3, 0.4, 0.5, 0.6, 0.7, 0.9, as shipped in the tutorial's `validation/exptData`; read from the OpenFOAM installation, not copied into git |
| Solver | `buoyantSimpleFoam`, OpenFOAM v2606, perfect gas, constant properties, no radiation; ends and front/back walls adiabatic |
| Turbulence model | k-omega SST (tutorial default); `nutUWallFunction` and `omegaWallFunction` on the walls, as in the tutorial |
| Schemes | tutorial: bounded `limitedLinear 0.2` for U, h and turbulence |
| Partition | hierarchical along the height, 8, 12 and 16 ranks |

Table 2. Set-up.

**Why k-omega SST.** It is the tutorial's model, so the rung tests the shipped case as users get it. It integrates to the wall: the mean y+ of the first cell on the hot and cold walls is 1.1 to 2.4 (Table 4), and the largest value is 5.1 (coarse mesh, cold wall), with the tutorial's `nutUWallFunction` and `omegaWallFunction`. Whether v2606 blends these between the viscous and log layers is not established; its documented blended treatment uses a different nut condition. HT-01 has compared SST-LM, GEKO and Launder-Sharma k-epsilon on its own mesh family; all of them miss the mid-height peak velocities by 20 % or more. This rung varies no turbulence model, so it cannot attribute the discrepancy to SST (see Limits and Continual improvement).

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

| Mesh | Cells (x × y × z) | Nu hot / cold | Nu (mean) vs 5.85 | Peak down / up at y/H 0.5 (m/s) | T RMS, all heights | V RMS, all heights | Heat balance | y+ mean, hot / cold | Drift T / V, last two writes | Drift q, interval not recorded |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| coarse (tutorial) | 78 750 (35 × 150 × 15) | 4.71 / 4.66 | -19.9 % | -0.178 / 0.180 | 4.4 % | 19.3 % | 1.07 % | 2.30 / 2.39 | 0.492 K / 4.7 mm/s | +0.05 % |
| medium | 216 090 (49 × 210 × 21) | 4.67 / 4.63 | -20.5 % | -0.175 / 0.176 | 4.0 % | 17.1 % | 0.68 % | 1.64 / 1.70 | 0.039 K / 7.4 mm/s | -0.02 % |
| fine | 651 000 (70 × 300 × 31) | 4.65 / 4.62 | -20.8 % | -0.173 / 0.174 | 3.7 % | 15.8 % | 0.57 % | 1.14 / 1.19 | 0.061 K / 1.7 mm/s | -0.11 % |
| Measured | | 5.85 | | -0.135 / 0.140 | | | | | | |

Table 4. Three meshes, uniform spacing as in the tutorial. By the effective spacing cells^(-1/3), the refinement ratio is 1.400 from coarse to medium and 1.444 from medium to fine. The T and V RMS columns combine all seven heights. Heat balance is |q_hot + q_cold| / q_hot. Drift T / V is the largest change of any sampled point between the last two writes (iterations 2000 to 3000; fine 1000 to 2000). Drift q is the change of the hot-wall heat flow reported by the first version of `postprocess.py`, which took the logged time nearest to 500 iterations before the end and did not record it; the raw logs are not on this host, so the interval is not established. `postprocess.py` now uses the latest logged time at least 500 iterations before the end, records the interval and reports no value when there is none. Source: [results/mesh_summary.csv](results/mesh_summary.csv).

| Quantity, fine mesh | Value | Uncertainty | Method |
|---|---:|---:|---|
| Mean Nusselt number | 4.63 | 0.215 % | GCI, observed order 2.90 |
| Peak down velocity, y/H 0.5 | -0.173 m/s | 1.357 % | GCI, observed order 1.98 |
| Peak up velocity, y/H 0.5 | 0.174 m/s | 0.824 % | GCI, observed order 2.59 |

Table 5. Numerical uncertainty, Roache GCI with safety factor 1.25 on the two actual refinement ratios: a = (651 000 / 216 090)^(1/3) = 1.444 (medium to fine) and b = (216 090 / 78 750)^(1/3) = 1.400 (coarse to medium). The order p solves (c − m)/(m − f) = (b^p − 1)/(1 − a^(−p)) for the fine, medium and coarse values f, m, c, and GCI = 1.25 |m − f| / (|f| (a^p − 1)) (`digitalmodel.verification.grid_convergence`; [numerical uncertainty](../../numerical-uncertainty.md)). All three quantities converge monotonically.

Comparison error and grid uncertainty in the same unit, |f − measured| / (|f| × GCI): 121.8 for the Nusselt number, 16.1 for the down peak and 23.9 for the up peak at y/H 0.5. This compares the error with the grid uncertainty alone; the measurement uncertainty is not stated in the shipped data. The peaks fall slowly with refinement, towards the HT-01 values on its finest graded mesh (-0.167 / 0.169 m/s, Nu 4.68; `../ht-01-tall-cavity/results.json`, `grid_study`). Relative to HT-01 the two mesh families differ by 1.0 % on the Nusselt number and 3.3 and 3.2 % on the down and up peaks, so they agree within 4 %. HT-01's Nusselt number is the hot wall's; hot wall against hot wall (4.647 against 4.683) the difference is 0.8 %.

The heat balance misses HT-01's 0.5 % limit on all three meshes (1.07, 0.68 and 0.57 %). It falls with refinement, which is consistent with a wall discretisation error of the uniform tutorial mesh, but these runs do not establish its cause; HT-01's wall-graded meshes give 0.20 % (coarse) and 0.04 % or less (medium, fine). The coarse mesh has a 0.49 K drift at y/H 0.9 next to the cold wall between iterations 2000 and 3000.

**Iteration counts and starts.** Coarse and medium run 3000 iterations, fine 2000. Coarse starts from rest. In the default sequence (`run_all.sh` with no mesh argument) medium starts from the coarse solution and fine from the medium solution (`mapFields`). The stored tables come from one pass of that sequence (`results/run_times.csv`: coarse finished 16:54Z, medium 16:57Z, fine 17:27Z), so medium started from the coarse solution; an earlier version of this README said it started from rest. The mapping logs were not kept; `run_all.sh` now writes `start.txt` in each run folder. From rest, a first trial of the fine mesh still drifted 1 % in wall heat flow per 500 iterations at iteration 3000. A second trial, started from the medium solution, reached the 900 s limit at iteration 1187 while the host was heavily loaded (Table 6).

## 3. Run times

| Mesh | Cells | Ranks | Iterations | Mesh, s | Solver, s | Total incl. sampling, s |
|---|---:|---:|---:|---:|---:|---:|
| coarse | 78 750 | 8 | 3000 | 1.0 | 56.3 | 59.3 |
| medium | 216 090 | 12 | 3000 | 5.0 | 169.0 | 179.2 |
| fine | 651 000 | 16 | 2000 | 14.9 | 812.6 | 840.6 |

Table 6. Wall-clock times on a 20-core Arm host (Cortex-X925), [results/run_times.csv](results/run_times.csv). Every run took under 15 min in total. `run_all.sh` limits the solver alone to 900 s; meshing, mapping, reconstruction and sampling are outside that limit and took 2.0, 5.2 and 13.1 s beyond the mesh and solver times. The host was shared with other jobs: the load average was 35 to 54 during the fine run. In the first trial, at a load average of about 30, the fine mesh ran 3000 iterations in 635 s.

## 4. Reproduce

```sh
. /usr/lib/openfoam/openfoam2606/etc/bashrc     # or set FOAM_BASHRC
docs/domains/cfd/runs/cav-02-tall-cavity/run_all.sh            # all three meshes, then postprocess.py
docs/domains/cfd/runs/cav-02-tall-cavity/run_all.sh coarse     # one mesh
python docs/domains/cfd/runs/cav-02-tall-cavity/postprocess.py --run-root ~/ws/_runs/cfd/cav-02
python -m pytest tests/cfd/test_cav02_tall_cavity.py           # post-processing on a stored result, < 1 s
```

Raw cases go to `$CAV02_RUN_ROOT` (default `~/ws/_runs/cfd/cav-02`), outside git. Each mesh is built in `.<mesh>.building` and replaces `<mesh>` only after `postprocess.py --check` finds it complete and reducible: a `log.checkMesh` cell count equal to the mesh's nx × ny × nz; at the last sampled time after 0, a finite profile at the nx + 1 uniform face positions from wall to wall (36, 50 and 71, each within 1 µm) at all seven heights; wall heat flow and y+ rows for both walls at that same time; the solver log ending there (postProcess can warn on a read error and still exit 0); and a full reduction of the staged case, which also reads the earlier write used for drift and must return finite numbers (a missing drift pair is allowed and reported as n/a); the measured T and V files must be finite in both columns, with every x from 0 to 76 mm and a reading within 5 mm of each wall, and each V profile must hold both wall jets, its minimum negative at x < 19 mm and its maximum positive at x > 57 mm (the shipped peaks lie at 3.7 to 8.0 and 68.7 to 73.2 mm), with a slower reading between each peak and its wall, because interpolation would otherwise compare an infinite or out-of-gap position with a wall value, a file cut short in the core or just before a peak would lose a measured peak and shift the core mean, or one jet would supply both peaks. A failed, timed-out or incompletely sampled run keeps the previous result; `run_all.sh` refuses to replace a folder without its `.cav02-run` marker. `postprocess.py` reduces a mesh only when its heat-flow and y+ logs hold rows at the profiles' iteration, and otherwise writes no tables. It needs numpy and `digitalmodel` (GCI), and matplotlib for the figure. It writes `results/comparison.csv`, `mesh_summary.csv`, `profiles_cfd.csv` (CFD profiles on the sampling lines, 41 kB), `results.md` and `profiles.png` (`CAV02_RESULTS` moves the tables, and then the figure goes into the same folder, so a trial does not overwrite the committed one). The test checks the readers, the comparison arithmetic, the Nusselt number, the GCI with unequal ratios, the drift pairs and the run script's handling of existing folders on stored and stub data ([tests/cfd/fixtures/cav02](../../../../../tests/cfd/fixtures/cav02)). Where the tutorial is installed, it also checks that the stored table reproduces from the measured files.

## 5. Limits

- Only k-omega SST was run; no turbulence model was varied here. The model comparison is in HT-01, Section 4.
- The reference Nusselt number of 5.85 is the hot-wall value for the lower Rayleigh number (Aksouh et al. 2011, Table 3, reference 4); HT-01 cites ERCOFTAC UFR 4-10 for it, which was not opened directly. The fine-mesh mean of the two walls is 20.79 % below it and the hot wall alone 20.56 %. The measured temperature slopes at the walls give 6.5 to 6.9 at mid-height (HT-01, Section 3), which also puts the CFD value low.
- The measured data have no stated uncertainty in the shipped files, and their licence is not stated (registry entry HT-01), so they are read at run time and not copied.
- No radiation, wall conduction or end-wall heat loss is modelled. The experiment's end walls are partly conducting, and Betts and Bokhari report that they enhance turbulence; here they are adiabatic. This is a candidate cause of both the fast mid-height jets and the low core temperatures at y/H 0.1 and 0.3 (5 to 7 % of ΔT low), not tested here.
- No buoyancy production term is used in the turbulence equations; neither is it in HT-01.
- The sampling lines lie on mesh face planes in y on all three meshes (the tutorial heights are multiples of 1/150 of H). The sample uses the tutorial's `cellPointFace` interpolation.

## Continual improvement

- Run SST with the buoyancy production term (`kOmegaSST` with the `buoyancyTurbSource` fvOption, or `buoyantKEpsilon`; both are in v2606) on the medium mesh, and a run with conducting end walls. Too little mixing in the core is one candidate; these two runs separate the turbulence model from the end-wall treatment.
- Add a run timer that writes the host load next to each time in `run_times.csv`, so that times from a shared host can be compared.
- Drive the iteration count from the drift: stop when the wall heat flow changes less than 0.05 % per 500 iterations, not at a fixed count.
- Record a pass/fail line per HT-01 criterion in `results.md` so that both rungs report the same way, and add cav-02 to the benchmark registry once a model passes.
- Next rung: a transient (LES or unsteady RANS) run of the same cavity, or the higher temperature difference of the experiment (39.9 K, Ra 1.43 × 10⁶).

## References

1. Betts, P. L., Bokhari, I. H. (2000). Experiments on turbulent natural convection in an enclosed tall cavity. Int. J. Heat and Fluid Flow 21(6):675-683. https://doi.org/10.1016/S0142-727X(00)00033-3
2. ERCOFTAC classic database, case 79 (profiles shipped with the OpenFOAM v2606 tutorial `heatTransfer/buoyantSimpleFoam/buoyantCavity`).
3. Roache, P. J. (1998). Verification and Validation in Computational Science and Engineering. Hermosa. Grid convergence index.
4. Aksouh et al. (2011), Thermal Science, Table 3 (hot-wall Nusselt number 5.85 at the lower Rayleigh number). https://thermalscience.vinca.rs/pdfs/papers-2011/TSCI110201114A.pdf
