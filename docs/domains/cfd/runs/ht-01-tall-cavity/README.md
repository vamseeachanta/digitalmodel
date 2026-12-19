# HT-01: tall air cavity, two turbulence models

**Answer.** HT-01 does not pass. The temperature criterion passes and the peak velocity criterion fails, with both models:

| Criterion at mid-height | Limit | k-omega SST, fine grid | k-omega SST-LM, medium grid |
|---|---|---|---|
| Temperature, mean error | 5 % of the plate difference | 2.2 %, **passes** | 2.2 %, **passes** |
| Peak velocity | 10 % of the measured value | 21 to 24 % high, **fails** | 20 to 24 % high, **fails** |
| Heat balance | 0.5 % | below 0.001 %, **passes** | 0.02 %, **passes** |

Table 1. Result against the plan. SST-LM is the low-Reynolds-number transition version of SST (`kOmegaSSTLM`).

The temperature pass is on the mean error. If the limit is meant for every point, both models miss it slightly: the largest error is 5.5 % (SST) and 5.2 % (SST-LM).

The grid is not the cause: the three SST grids agree within 0.5 % on heat flow and 0.7 % on peak velocity. The choice of turbulence model moves the peak velocity far more, from 24 % high to 32 % low (Section 4), so the turbulence model is the main suspect. The transition terms of SST-LM do not cure it. The mean Nusselt number is 20 % low with SST and 18 % low with SST-LM, against 5.85 measured.

**Consequence.** The buoyancy set-up (solver, wall heat flow, heat balance) works. Wall heat transfer in buoyancy-driven gaps of this kind is not validated, and heat flow from SST or SST-LM there should be quoted as about 20 % low until a better model is found.

Case matrix entry: HT-01 in the [programme](../../cfd-programme-2026-12.md), Section 7. Inputs: [case.yaml](case.yaml). Full numbers: [results.json](results.json).

## 1. Case

Air between a cold wall (15.0 °C) and a hot wall (34.6 °C), 76 mm apart, 2.18 m high and 0.52 m deep; the other walls are adiabatic. The Rayleigh number from the CFD inputs is 0.84 × 10⁶; the paper states 0.86 × 10⁶.

| Item | Value |
|---|---|
| Solver | buoyantSimpleFoam, OpenFOAM v2606, perfect gas, no radiation |
| Models | k-omega SST on three grids, k-omega SST-LM on the coarse and medium grids; both resolved to the hot and cold walls (mean y+ 0.34 to 0.56) |
| Schemes | Second order for velocity (linearUpwind); limited linear for the rest |
| Partition | hierarchical, 1 × 6 × 1, the same for every run |
| Iterations | 4 000 |

Table 2. Set-up, the same for both models.

## 2. Results against the pass criteria

| Criterion | Limit | SST, medium | SST, fine | SST-LM, coarse | SST-LM, medium | Result, both models |
|---|---|---:|---:|---:|---:|---|
| Temperature at mid-height, mean error | 5 % of 19.6 K | 2.2 % | 2.2 % | 2.2 % | 2.2 % | Pass |
| Temperature at mid-height, largest error | 5 % of 19.6 K | 5.6 % | 5.5 % | 5.2 % | 5.2 % | Marginal fail |
| Peak velocity at mid-height, cold side | 10 % | +24.4 % | +23.8 % | +23.8 % | +23.5 % | **Fail** |
| Peak velocity at mid-height, hot side | 10 % | +21.1 % | +20.6 % | +20.7 % | +20.3 % | **Fail** |
| Heat balance, hot wall against cold wall | 0.5 % | 0.04 % | below 0.001 % | 0.20 % | 0.02 % | Pass |
| Three-grid uncertainty stated | | | 1.4 % on the Nusselt number | | not established | Done for SST only |

Table 3. Pass criteria. SST-LM has no three-grid uncertainty because its fine grid was not run; its two grids differ by 0.3 % on the Nusselt number and 0.4 % on peak velocity. In every run 96 % of the temperature points are inside the limit. The plan does not say whether the temperature limit is for the mean or for every point, so both are given.

![Profiles on three grids against the measurements](profiles.png)

Figure 1. SST on three grids. The curves nearly coincide. Near the ends of the cavity the peaks are within 10 % (within 9 % at 0.1 and 5 % at 0.9 of the height); the excess is in the middle, where the model gives too little mixing.

## 3. Grids and run time

| Model, grid | Cells | Nusselt number | Peak down (m/s) | Peak up (m/s) | Heat balance | Largest drift | Solver time |
|---|---:|---:|---:|---:|---:|---:|---:|
| SST, coarse | 80 640 | 4.662 | -0.168 | 0.170 | 0.20 % | 0.01 % | 124 s |
| SST, medium | 161 920 | 4.671 | -0.168 | 0.169 | 0.04 % | 0.02 % | 290 s |
| SST, fine | 309 024 | 4.683 | -0.167 | 0.169 | 0.00 % | 0.11 % | 712 s |
| SST-LM, coarse | 80 640 | 4.798 | -0.167 | 0.169 | 0.20 % | 0.01 % | 166 s |
| SST-LM, medium | 161 920 | 4.812 | -0.167 | 0.168 | 0.02 % | 0.00 % | 383 s |
| Measured | | 5.85 | -0.135 | 0.140 | | | |

Table 4. Grid study, 6 ranks on a Threadripper PRO 3955WX. Drift is the change between the last two windows of 500 iterations, for the worst of five monitored quantities. The rate is 0.38 to 0.59 µs per cell and iteration; the plan assumed 0.8.

The differences between the SST grids grow slightly with refinement, so no order of accuracy can be observed. The uncertainty is therefore three times the spread of the three values: 1.4 % on the Nusselt number and up to 2.0 % on peak velocity. The refinement ratio is only 1.24 to 1.26 per step, as the planned cell counts set it. Both figures are far below the model error.

The measured temperature slope at the walls gives a mid-height Nusselt number of 6.5 (cold) and 6.9 (hot). These are rough, from four points each, but they confirm that the CFD wall heat flow is too low, not the reference value too high.

## 4. All turbulence models on the coarse grid

| Model, coarse grid | Nusselt number | Error | Temperature, mean / largest error | Peak down / up |
|---|---:|---:|---:|---:|
| k-omega SST | 4.66 | -20 % | 2.3 / 5.6 % | +24 / +21 % |
| k-omega SST-LM | 4.80 | -18 % | 2.2 / 5.2 % | +24 / +21 % |
| GEKO | 4.57 | -22 % | 2.6 / 6.5 % | +26 / +23 % |
| Launder-Sharma k-epsilon | 6.08 | +4 % | 1.9 / 5.0 % | -30 / -32 % |
| k-epsilon-phit-f (v2-f family) | did not run | | | |

Table 5. Model check, not part of the plan. The coarse grid is enough here because the SST grids agree within 0.7 %.

![Profiles with four turbulence models](models.png)

Figure 2. The measured peaks at mid-height lie between Launder-Sharma and the three other models. SST-LM nearly covers SST: its volume-mean turbulence energy is only 5 % higher on the medium grid.

The k-epsilon-phit-f model stopped with a floating point error at every attempt, including one with all relaxation factors at 0.3. Starting it from a settled SST field was not tried.

## 5. Limits

- SST-LM was run on two grids only, to limit run time. Its start values (intermittency 1, transition Reynolds number 70) were not varied.
- No radiation or wall conduction is modelled, and the end walls are taken as perfectly adiabatic.
- The front and back walls are not fully resolved (mean y+ 3 to 5). They are adiabatic and 0.26 m from the measured plane.
- None of the models includes buoyancy production of turbulence, which is one candidate cause of the low mixing in SST. This was not tested.
- The first SST runs used an enthalpy relaxation of 0.3 and had not settled on the fine grid (1.7 % drift in turbulence energy). They were replaced by the runs above with 0.8.

## 6. Reproduce

```sh
alias py='uv run --no-project --python 3.12 --with numpy --with matplotlib --with pyyaml python'
py scripts/cfd/heat_transfer/ht01_tall_cavity.py run
py scripts/cfd/heat_transfer/ht01_tall_cavity.py run --grid coarse medium --model kOmegaSSTLM
py scripts/cfd/heat_transfer/ht01_tall_cavity.py run --grid coarse --model LaunderSharmaKE   # and GEKO
py scripts/cfd/heat_transfer/ht01_tall_cavity.py reduce
```

Raw fields go to `~/ws/_runs/cfd/ht-01` and are not in git.

## References

1. Betts, P. L., Bokhari, I. H. (2000). Experiments on turbulent natural convection in an enclosed tall cavity. Int. J. Heat and Fluid Flow 21(6):675-683. https://doi.org/10.1016/S0142-727X(00)00033-3. The profiles (ERCOFTAC case 79) are read from the OpenFOAM installation at run time and are not copied here.
2. ERCOFTAC knowledge base, UFR 4-10, for the mean Nusselt number of 5.85 (search summary only). https://kbwiki.ercoftac.org/w/index.php/UFR_4-10_Test_Case
