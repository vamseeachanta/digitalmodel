# HT-00c: vertical parallel plates and a plate-fin heat sink in still air

**Answer.** For isothermal plates the OpenFOAM v2606 mean Nusselt number differs from Elenbaas (1942) by −12.3 % to +4.8 % and from Bar-Cohen and Rohsenow (1984) by −8.6 % to +4.8 %. The largest difference is at Ra* 20, where the computed value is 87.7 % of Elenbaas's, 12.3 % below it. The heat-sink optimum fin spacing, fins only, is 7.62 mm. That differs from the three correlation optima by −1.1 % to +2.5 %, so by about 2.5 % at most. Counting the exposed base as well, the optimum is 8.02 mm, which is +4.2 % to +8.0 % from the same optima. At s = 3.5 mm the sink Nu_b is 52 to 54 % above both correlations. Each comparison is with a fitted correlation, not with experimental data under the simulated conditions, so it is not an ASME V&V 20 validation. The "project screen" below is a project comparison, not a criterion from that standard.

- **Isothermal plates.** Over 2 ≤ Ra* ≤ 5000, the fine-grid mean Nusselt number Nu_b differs from Elenbaas (1942) by −12.3 % to +4.8 % and from Bar-Cohen and Rohsenow (1984) by −8.6 % to +4.8 %. Each difference is this work minus the correlation, over the correlation. The grid uncertainty is at most 0.84 % (GCI, three grids). Project screen: |difference| ≤ √(u_num² + u_D²), with u_num the GCI and u_D = 10 % an assumed correlation uncertainty, both taken relative to the correlation value before they are combined. This gives a band of 10.00 to 10.04 %. All 14 Rayleigh numbers are inside it against Bar-Cohen and Rohsenow. Against Elenbaas, 12 of 14 are inside. The two outside are Ra* = 10 (−11.7 % against a 10.01 % band) and Ra* = 20 (−12.3 % against 10.00 %; u_num = 0.294 % × 0.6333/0.7222 = 0.258 % relative to Elenbaas). The screen depends on the assumed 10 %.
- **Optimum spacing, thin plates.** The computed optimum is b_opt P^(1/4) = 2.927. That is +7.9 % against the 2.714 of Bar-Cohen and Rohsenow, and +7.8 % against the 2.716 that their correlation gives when maximised numerically here. The heat-per-width curve is flat near its peak, so at the correlation's spacing the computed heat per unit width is still 98.9 % of its maximum.
- **Plate-fin heat sink (chtMultiRegionSimpleFoam, conduction in the fins).** The heat of the fins alone peaks at s = 7.62 mm. Bar-Cohen and Rohsenow give 7.47 mm for thin plates (+2.0 %) and 7.70 mm with the 1 mm fin thickness counted (−1.1 %). Elenbaas with the thickness counted gives 7.43 mm (+2.5 %). At s = 7.5 mm the fin Nu_b is 1.173, which is 9.7 % below Elenbaas and 10.6 % below Bar-Cohen and Rohsenow (GCI 0.16 %). At s = 3.5 mm (Ra* = 2.6) the sink is +52.4 % above Elenbaas and +54.0 % above Bar-Cohen and Rohsenow. In the one run whose opening flows are stored (coarse grid, s = 7.5 mm), 64.3 % of the net inflow enters through the open front past the fin tips. The inflow split of the medium-grid sweep, including s = 3.5 mm, was not stored. Why the fully developed channel limit does not bound this open-front sink at small spacing is not established. Front inflow is a hypothesis for it, not a measured effect.

This is the third rung of the closed-enclosure ladder. HT-00 (the de Vahl Davis square cavity) checks buoyancy in a closed box. This rung adds open boundaries, entrainment from still air, and conduction between solid and fluid.

## 1. Cases

| Part | Model | Solver | Range | Grids |
|---|---|---|---|---|
| A | 2-D half channel between isothermal plates: centre line (symmetry) to one plate face. b = 10 mm, L = 100 mm (L/b = 10), ΔT = 10 K, Pr = 0.71. A 30 mm adiabatic entry section with symmetry sides sits below the plates | buoyantBoussinesqSimpleFoam, laminar, steady | Ra* = 2, 5, 10, 20, 30, 50, 70, 100, 150, 200, 500, 1000, 2000, 5000; ν is set so that Ra* is exact | 12 × 60, 24 × 120, 48 × 240 cells on the plate (ratio 2); the entry block adds a quarter |
| B | 3-D unit cell of a plate-fin array: half of a 1 mm aluminium fin (k = 200 W/m K, solid region) plus half a gap, between symmetry planes. Isothermal vertical base at 310 K in air at 300 K. Fin L = 50 mm along gravity, H = 20 mm from base to tip, 10 mm of air past the tips to an open front face, 15 mm entry section below | chtMultiRegionSimpleFoam (the steady member of the chtMultiRegionFoam family); air is an ideal gas, laminar | s = 3.5, 5, 7.5, 10, 14 mm on the medium grid | at s = 7.5 mm: 8 470, 23 040 and 64 328 cells (ratio 1.4) |

Table 1. Cases. Every input is in [`case.yaml`](case.yaml).

**Definitions.** Ra* = g β ΔT b⁴ / (ν α L) = Ra_b b/L, and Nu_b = q b / (k ΔT), where q is the mean heat flux of one plate face. Elenbaas: Nu_b = Ra*/24 [1 − exp(−35/Ra*)]^(3/4). Bar-Cohen and Rohsenow, symmetric isothermal plates: Nu_b = (576/Ra*² + 2.873/Ra*^0.5)^(−1/2). The optimum spacing gives the largest heat per unit array width. For thin plates that is the peak of Nu_b/√Ra*, which gives b_opt = 2.714 P^(−1/4) with P = g β ΔT / (ν α L). In Part B, the fin Nu_b uses the fin heat over the wetted fin area (side, tip and bottom edge) and the area-mean fin temperature. Air properties are taken at the film temperature, with β = 1/T_film.

**Open boundaries.** Still ambient air enters through openings with a prescribed total pressure and leaves through the top opening. The driver applies the `totalPressure` condition to p_rgh. In Part A p_rgh is kinematic (m²/s², p0 = 0), so on inflow faces p_rgh = −|U|²/2. In Part B it is in Pa (p0 = 10⁵ Pa), so on inflow faces p_rgh = p0 − ½ρ|U|². On outflow faces p_rgh = p0. The reference height hRef sits at the top opening, where p = p_rgh for any local density. Uniform p_rgh = p0 is the ambient hydrostatic profile of air at rest. On inflow faces the static pressure is lower than that profile by the dynamic head, so the openings match the ambient hydrostatic pressure only where the inflow velocity is zero. The entry section matters: a first version fixed the ambient temperature at the plate leading edge. Heat then conducted out through that inlet, and at Ra* = 2 the plate Nu_b came out 132 % above Elenbaas (0.193 against 0.0833, +131.6 %). With the 3 b entry section the difference is +1.3 %.

## 2. Results: isothermal plates (Part A)

| Ra* | Nu_b, fine grid | Elenbaas | Diff. | Bar-Cohen and Rohsenow | Diff. | GCI (fine) | Heat balance |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 2 | 0.0844 | 0.0833 | +1.3 % | 0.0828 | +2.0 % | 0.84 % | −1.59 % |
| 5 | 0.1948 | 0.2082 | −6.4 % | 0.2028 | −3.9 % | 0.59 % | −0.84 % |
| 10 | 0.3597 | 0.4072 | −11.7 % | 0.3872 | −7.1 % | 0.41 % | −0.61 % |
| 20 | 0.6333 | 0.7222 | −12.3 % | 0.6930 | −8.6 % | 0.29 % | −0.45 % |
| 30 | 0.8514 | 0.9449 | −9.9 % | 0.9267 | −8.1 % | 0.25 % | −0.38 % |
| 50 | 1.1778 | 1.2451 | −5.4 % | 1.2532 | −6.0 % | 0.23 % | −0.33 % |
| 70 | 1.4139 | 1.4490 | −2.4 % | 1.4729 | −4.0 % | 0.23 % | −0.30 % |
| 100 | 1.6743 | 1.6692 | +0.3 % | 1.7028 | −1.7 % | 0.24 % | −0.29 % |
| 150 | 1.9763 | 1.9258 | +2.6 % | 1.9605 | +0.8 % | 0.27 % | −0.27 % |
| 200 | 2.1924 | 2.1135 | +3.7 % | 2.1440 | +2.3 % | 0.28 % | −0.27 % |
| 500 | 2.8949 | 2.7622 | +4.8 % | 2.7651 | +4.7 % | 0.32 % | −0.27 % |
| 1000 | 3.4650 | 3.3278 | +4.1 % | 3.3072 | +4.8 % | 0.34 % | −0.29 % |
| 2000 | 4.1019 | 3.9834 | +3.0 % | 3.9410 | +4.1 % | 0.37 % | −0.31 % |
| 5000 | 5.0869 | 5.0286 | +1.2 % | 4.9597 | +2.6 % | 0.41 % | −0.34 % |

Table 2. Fine grid against both correlations. Diff. is this work minus the correlation. GCI: Roache's grid convergence index, replayed from the runs stored in results.json (the same basis as results.md Table A), three grids, factor 1.25, order capped at 2. The observed order is 0.72 to 1.08, below the scheme's formal 2; the plate leading edge is a singularity. Heat balance: heat carried out of the top opening against the plate heat. All coarse and medium values, and the project screen (bands relative to each correlation), are in [`results.md`](results.md), Table A.

The computed curve crosses the correlations twice. For 5 ≤ Ra* ≤ 50 it is 3.9 to 12.3 % below them, the range where the Elenbaas exponential factor turns over. From Ra* = 150 up it is 0.8 to 4.8 % above them. Elenbaas's correlation is a fit to his measurements on square plates with open sides, and a later plate-array study (https://www.sciencedirect.com/science/article/abs/pii/S1290072917317118) describes a correction for side flow in those square-plate measurements. The size and form of that correction are not reviewed here. Bar-Cohen and Rohsenow's relation is a composite of the fully developed and isolated-plate limits. Whether its constants were fitted to the same data is not established here. A 2-D channel has no side inflow. Missing side inflow is a hypothesis for the low band, not a tested cause. This record does not establish the cause.

| Quantity | This work | Bar-Cohen and Rohsenow | Diff. | From the Elenbaas correlation | Diff. |
|---|---:|---:|---:|---:|---:|
| b_opt P^(1/4) | 2.927 | 2.716 (paper: 2.714) | +7.8 % | 2.603 | +12.5 % |
| Nu_b at b_opt | 1.448 | 1.308 (paper: 1.31) | +10.7 % | 1.194 | +21.3 % |
| Heat per unit width at that b_opt, on this work's curve | 100 % | 98.9 % | | 97.4 % | |

Table 3. Optimum spacing of thin isothermal plates. The optimum is the peak of Nu_b/√Ra*, found with a parabola in ln Ra* through the largest fine-grid value and its two neighbours (Ra* = 50, 70, 100).

## 3. Results: plate-fin heat sink (Part B)

| s (mm) | Ra* (fin) | Nu_b, fin | Elenbaas | Diff. | Bar-Cohen and Rohsenow | Diff. | Fin efficiency | Heat per width, fins + base (W/m) | Heat balance |
|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| 3.5 | 2.6 | 0.1655 | 0.1086 | +52.4 % | 0.1074 | +54.0 % | 0.998 | 5.802 | −4.24 % |
| 5 | 10.8 | 0.4473 | 0.4379 | +2.1 % | 0.4159 | +7.6 % | 0.996 | 8.327 | −1.33 % |
| 7.5 | 54.7 | 1.1742 | 1.2990 | −9.6 % | 1.3118 | −10.5 % | 0.993 | 10.526 | −0.32 % |
| 10 | 172.6 | 1.8697 | 2.0168 | −7.3 % | 2.0498 | −8.8 % | 0.992 | 10.085 | −0.26 % |
| 14 | 662.9 | 2.7960 | 2.9829 | −6.3 % | 2.9761 | −6.1 % | 0.991 | 8.523 | −0.28 % |

Table 4. Spacing sweep on the medium grid. Fin efficiency is the excess of the mean fin surface temperature over the base excess. The wall heat changes by at most 0.022 % between the last two 200-iteration windows.

| Optimum fin spacing | s_opt (mm) | Against BCR, thin plates (7.47 mm) | Against BCR with t (7.70 mm) | Against Elenbaas with t (7.43 mm) |
|---|---:|---:|---:|---:|
| This work, fins only | 7.62 | +2.0 % | −1.1 % | +2.5 % |
| This work, fins and exposed base | 8.02 | +7.4 % | +4.2 % | +8.0 % |

Table 5. Optimum spacing of the heat sink: parabola in ln s through the largest heat per unit width and its neighbours (5, 7.5 and 10 mm). The references use the base temperature difference. "With t" counts the fin thickness in the pitch. The exposed base adds most heat at wide spacings, which moves the total optimum up.

| Quantity at s = 7.5 mm | Coarse | Medium | Fine | Grid study |
|---|---:|---:|---:|---|
| Fin Nu_b | 1.1784 | 1.1742 | 1.1728 | observed order 3.2, GCI 0.16 % |
| Heat of the unit cell (W) | 0.04492 | 0.04474 | 0.04467 | observed order 3.0, GCI 0.19 % |
| Fin efficiency | 0.9929 | 0.9929 | 0.9929 | GCI < 0.01 % |
| Cells (air + fin) | 8 470 | 23 040 | 64 328 | refinement ratio 1.4 |

Table 6. Heat-sink grid study. The GCI uses an order capped at 2. Against Elenbaas the fine-grid Nu_b of 1.1728 is −9.7 %, inside the 10.00 % project screen band. Against Bar-Cohen and Rohsenow it is −10.6 %, outside the 10.00 % band. The band is a project comparison with an assumed 10 % correlation uncertainty, not a V&V 20 result.

The fin efficiency is above 0.99 at every spacing, so the aluminium fins are nearly isothermal and the isothermal-plate correlations apply. At s = 7.5 mm the sink Nu_b sits about 5 % below the 2-D channel at the same Ra* (Part A interpolated to Ra* = 54.7: about 1.23). Two hypotheses, neither tested here, are the cooler corner at the base and the inflow past the tips. At s = 3.5 mm the fin transfers more heat than the fully developed channel limit Ra*/24 allows. Cold air entering through the front along the whole fin height is a hypothesis for this. The front share is measured only for the coarse 7.5 mm run (64.3 % of net inflow), not at 3.5 mm. At 3.5 mm the convected heat leaving the openings is 0.5538 mW short of the wall heat (0.0130546 − 0.0125008 W, −4.24 %). The opening heat-flux data that would attribute the shortfall are not stored, so its cause is not established.

## 4. Run times

| Runs | Cells | Iterations | Solver wall time per run | Cores |
|---|---:|---:|---:|---:|
| Plates, coarse (14) | 900 | 417 to 1 197 | 0.7 to 2.1 s | 1 each |
| Plates, medium (14) | 3 600 | 991 to 4 235 | 4.4 to 25.3 s | 1 each |
| Plates, fine (14) | 14 400 | 2 606 to 14 705 | 51 to 391 s (Ra* = 2 slowest) | 1 each |
| Sink, medium (5 spacings) | 23 040 | 4 000 | 67 to 353 s | 3 each |
| Sink, coarse and fine (s = 7.5 mm) | 8 470 / 64 328 | 4 000 | 29 / 642 s | 3 each |

Table 7. Solver wall time on an AMD Threadripper PRO 3955WX. The manifests record ranks and wall time but no start time, machine load or number of concurrent runs, so the times are not a speed benchmark. Every run converged or met its iteration count without reaching the 840 s stop signal. The longest run, the fine sink, took 642 s, inside the 15-minute limit. The 49 runs used 3 701 s of solver time in total. Plate runs stop at the SIMPLE residual targets (p_rgh 1e-7, U 1e-8, T 1e-9). Sink runs use a fixed 4 000 iterations and are checked by the drift of the wall heat. The seven stored sink manifests predate the `iterations_required` field. They were solved with endTime = `sink.iterations` = 4 000 from case.yaml, and the report checks them against that value. New runs record their own target, and the report requires the larger of that and case.yaml's.

## 5. Limits

- Laminar, steady and 2-D in Part A. Part B is 3-D, but it is one unit cell of an infinite array: there are no end fins and no inflow round the ends of the sink.
- The comparison is with empirical correlations, not with Elenbaas's data points. Neither correlation states an uncertainty in the restatements used here. The 10 % u_D in the project screen is an assumption, and the inside/outside column depends on it. ASME V&V 20 gives an error interval for simulated experimental conditions rather than a pass/fail decision. Experimental, input and correlation-fit uncertainties are not quantified here, so no V&V 20 validation is claimed.
- Runs that did not converge, were stopped at the time limit, or reached fewer iterations than their recorded target stay listed in `results.md` Table F as diagnostics, with the share of the target reached. They get no verdict, grid study or fitted optimum. None of the 49 stored runs is incomplete.
- The references are computed from case.yaml. `report` and `reduce` refuse sink runs whose gravity, recorded inputs (geometry, temperatures, pressure, air, fin material, front gap and entry length), base Ra*, wetted fin area or unit width differ from what case.yaml gives (relative tolerance 1e-5, the six stored digits). The seven stored sink runs carry no recorded inputs, so they are held to the inputs they were solved with, which the driver fixes as `LEGACY_SINK_INPUTS` (the sink block of case.yaml, unchanged since the first commit). An edit that keeps every derived check, such as doubling both k and cp of the air, is therefore also refused. A changed case.yaml needs new solves. A grid study or sweep that mixes runs solved with different fin material, front gap or entry length is therefore refused before any fit. The plate optimum and its interpolation use the runs sorted by Ra*, whatever the order of case.yaml or of the stored runs; a correlation optimum outside the sampled Ra* range is reported as unavailable, not extrapolated. Tables use the grid names coarse, medium and fine, whatever the key order in case.yaml, and the report refuses a grid study whose cell counts do not increase in that order.
- Sampling: the plate outlet function objects write every 50 iterations, so the last outlet sample can precede the final fields (step 700 against fields at 712 in the coarse Ra* = 50 fixture). The stored sink wall-heat samples are 10 iterations apart, although the driver configures 20. The original samples are kept, and both points are to be checked at the next solve.
- No radiation: the model is convection only. The correlations are taken as convective relations.
- Part A uses the Boussinesq model with constant properties. Part B uses an ideal gas with constant viscosity and conductivity, at ΔT = 10 K.
- One scheme set (`linearUpwind`) and one structured block-mesh family per part.

## 6. Reproduce

```sh
alias py='uv run --no-project --python 3.12 --with numpy --with pyyaml python'
py scripts/cfd/heat_transfer/ht00c_parallel_plates.py all        # build, mesh and solve the 49 runs, then reduce
py scripts/cfd/heat_transfer/ht00c_parallel_plates.py reduce     # results.json and results.md, only when all 49 raw runs are present
py scripts/cfd/heat_transfer/ht00c_parallel_plates.py report     # comparisons and results.md again from results.json
py scripts/cfd/heat_transfer/ht00c_parallel_plates.py plates --ra 50 --grid fine
py scripts/cfd/heat_transfer/ht00c_parallel_plates.py sink --spacing 7.5 --grid medium   # only this pair
```

OpenFOAM is taken from `DM_OPENFOAM_DIR` (default `/usr/lib/openfoam/openfoam2606`). Raw fields go to `~/ws/_runs/cfd/ht-00c` (`--root` changes this) and are not in git; they take 402 MB. The test `tests/cfd/test_ht00c_parallel_plates.py` checks the correlations and the post-processing on two stored results (`tests/cfd/fixtures/ht00c_*`, 92.7 kB of file content) in under a second. `reduce` with no raw runs writes nothing. With some runs missing, it writes `results.partial.json` and `.md` in the run root and leaves the canonical record unchanged. A filter given with no value (`--spacing` alone) is an error. A spacing or Ra* with more than six significant digits is refused, because it would share a case folder name. A case folder is deleted for a rebuild only if its `case_setup.json` names the same case.

## References

1. W. Elenbaas (1942). Heat dissipation of parallel plates by free convection. Physica 9(1), 1-28. https://doi.org/10.1016/S0031-8914(42)90053-3
2. A. Bar-Cohen, W. M. Rohsenow (1984). Thermally optimum spacing of vertical, natural convection cooled, parallel plates. J. Heat Transfer 106(1), 116-123. https://doi.org/10.1115/1.3246622
3. F. P. Incropera, D. P. DeWitt, T. L. Bergman, A. S. Lavine. Fundamentals of Heat and Mass Transfer, section 9.7 (parallel-plate channels): restatement of references 1 and 2, and air properties at 300 K (Table A.4).
4. P. J. Roache (1998). Verification and Validation in Computational Science and Engineering. Hermosa. Grid convergence index.
5. ASME V&V 20-2009 (R2021). Standard for Verification and Validation in Computational Fluid Dynamics and Heat Transfer.

## Continual improvement

- Find the cause of the low band at 5 ≤ Ra* ≤ 50 (−12 % at Ra* = 20). Repeat Part A with plenums above and below the plates, and with L/b = 5 and 20, to separate the end effects from the channel physics. Compare with Elenbaas's tabulated data points rather than the fitted curve.
- Part B: add an end-fin cell and a shrouded variant (a wall instead of the open front). That would test the hypothesis that front inflow raises the heat at s = 3.5 mm, separately from the channel behaviour. The reducer now stores the opening flow split for every new run.
- The fine sink grid (642 s) is the costliest run. Starting it from the medium solution (`ofcase.map_fields`) should halve it. Plate runs at low Ra* converge slowly; Ra* = 2 fine used 14 705 iterations. Higher relaxation at low Ra* should cut that.
- Add HT-00c to the [benchmark registry](../../benchmark-registry.yaml), with evidence checks on `results.json`, after review.
- Next rung: a 3-D cubic cavity, then the turbulent HT-01 tall cavity.
