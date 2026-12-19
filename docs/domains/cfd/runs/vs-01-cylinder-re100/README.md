# VS-01: laminar flow past a circular cylinder at Re = 100

**Answer. Pass.** OpenFOAM v2606 `pimpleFoam` was run on the fine grid of three. Against the issue 1166 gate (5 %):

- **Mean drag coefficient:** 1.350, which is 2.3 % above the 2-D benchmark of Qu et al. (2013), 1.319.
- **Strouhal number:** 0.1659, which is 1.0 % above Williamson's experimental fit, 0.1643.
- **RMS lift coefficient:** 0.2373. This is 5.3 % above Qu et al. (0.2253). The issue sets no limit on it.

- **Grid.** All three quantities converge monotonically. On the fine grid the uncertainty (GCI) is 0.04 % on Cd, 0.03 % on Cl' and 0.39 % on St. Grid error is not what separates this work from the benchmark.
- **The gap is mostly the domain.** The side walls are 20 D from the cylinder (blockage 2.5 %). Doubling that to 40 D lowers Cd by 1.2 %, Cl' by 1.8 % and St by 0.9 %. Corrected to the wider domain, the fine-grid values are Cd 1.333 (+1.1 %), Cl' 0.233 (+3.4 %) and St 0.1645 (+0.1 % against Williamson).
- **Not explained.** The remaining Cl' excess of about 3 % is still open. The run here is grid- and time-step converged, so the candidates are the residual blockage and the convection scheme. Published 2-D values of Cl' spread from 0.222 to 0.235 (Section 5).
- **For the wind module.** St = 0.166 (0.1645 at the wider domain) is a laminar, two-dimensional value. It is not a design Strouhal number for chimneys or stacks. See Section 6.

## 1. Case

The set-up is non-dimensional: diameter D = 1, free stream U = 1, kinematic viscosity 0.01 (Re = 100). It is two-dimensional, one cell of unit depth, so Aref = D and lRef = D.

| Item | Value |
|---|---|
| Domain | Inlet 20 D upstream, outlet 50 D downstream, slip sides 20 D from the axis (H = 40 D, blockage 2.5 %) |
| Wide domain | Inlet 40 D upstream, sides 40 D from the axis (H = 80 D, blockage 1.25 %); medium grid only |
| Boundary conditions | Inlet: fixed U, zero-gradient p. Outlet: inletOutlet U, p = 0. Cylinder: no-slip. Sides: slip |
| Mesh | blockMesh: four-block O-grid from the cylinder to a square of half side 2 D, then eight rectangular blocks |
| Solver | `pimpleFoam`, laminar; PISO mode (one outer corrector, two pressure correctors) |
| Schemes | `backward` in time; `Gauss linearUpwind grad(U)` for convection; `Gauss linear corrected` for diffusion |
| Pressure solve | GAMG to an absolute tolerance of 10⁻⁶ |
| Start | Potential flow round the cylinder plus a weak vortex at (2, 0.3) D, so that shedding starts within a few periods |
| Output | `forceCoeffs` every step; fields only at the end time (220 D/U) |
| Build | OpenFOAM v2606, `_481094f-20260618` |

Table 1. Set-up.

Grids refine by 1.5 in each direction, and the time step with them. The triplet therefore refines space and time together, and the uncertainty in Section 3 covers both. The cell gradings are fixed on the coarse grid, so each finer grid splits every cell the same way.

| Grid | Cells | Cells round the cylinder | First cell height on the side axis (D) | Time step (D/U) | Max Courant number | Ranks, solver wall time |
|---|---:|---:|---:|---:|---:|---|
| Coarse | 20 352 | 128 | 0.0104 | 0.0120 | 0.98 | 2, 21 min |
| Medium | 45 792 | 192 | 0.0070 | 0.0080 | 0.99 | 2, 49 min |
| Fine | 103 032 | 288 | 0.0047 | 0.0053 | 0.99 | 3, 101 min |
| Medium, wide domain | 60 264 | 192 | 0.0070 | 0.0080 | 0.99 | 2, 60 min |

Table 2. Grids. checkMesh reports every grid OK: maximum non-orthogonality 44°, skewness 0.52. The machine was shared with other work, so wall times are upper bounds.

**Averaging.** A cycle runs between upward zero crossings of the lift coefficient. Statistics use the last 20 whole cycles, from about 96 to 216 D/U.

- **Settled test.** The two halves of the window differ by less than 0.02 % in lift amplitude, mean Cd, Cl' and St (limit 0.5 %).
- **Strouhal number.** Computed as one over the mean period. A Hann-windowed spectrum of the lift over the same window agrees to four figures.
- **Onset.** From about t = 48 D/U on every grid, every cycle's lift amplitude is within 5 % of its final value. The window starts eight cycles later.

## 2. Results

| Run | Mean Cd | Cd half range | Cl' (rms) | Cl amplitude | St |
|---|---:|---:|---:|---:|---:|
| Coarse | 1.3451 | 0.0097 | 0.2341 | 0.3315 | 0.1635 |
| Medium | 1.3490 | 0.0098 | 0.2372 | 0.3356 | 0.1653 |
| Fine | 1.3496 | 0.0097 | 0.2373 | 0.3357 | 0.1659 |
| Medium, wide domain (H = 80 D) | 1.3326 | 0.0096 | 0.2329 | 0.3295 | 0.1638 |

Table 3. Force coefficients over the last 20 cycles.

| Quantity | This work, fine grid, H = 40 D | Fine grid corrected to H = 80 D | Reference | Locator | Difference (H = 40 D / 80 D) | Limit |
|---|---:|---:|---:|---|---:|---:|
| Mean Cd | 1.3496 | 1.333 | 1.319 | Qu et al. 2013, Table 2, case D9 | +2.3 % / +1.1 % | 5 % |
| St | 0.1659 | 0.1645 | 0.1643 | Williamson 1996, p. 494, Fig. 7a fit | +1.0 % / +0.1 % | 5 % |
| St | 0.1659 | 0.1645 | 0.1648 | Qu et al. 2013, Table 2, case D9 | +0.7 % / -0.2 % | — |
| Cl' (rms) | 0.2373 | 0.233 | 0.2253 | Qu et al. 2013, Table 2, case D9 | +5.3 % / +3.4 % | none in the issue |

Table 4. Comparison with the references. The H = 80 D column scales the fine-grid value by the medium-grid ratio between the two domains. This assumes the domain effect is the same on both grids.

![Force histories](results/history.png)

Figure 1. Lift and drag coefficient histories on the three grids, and the last three cycles. Drag oscillates at twice the shedding frequency.

![Grid convergence](results/convergence.png)

Figure 2. Mean Cd, Cl' and St against grid size, with the fine-grid uncertainty bar, the extrapolated value, the wide-domain run and the references.

![Vorticity](results/vorticity.png)

Figure 3. Vorticity at the end of the fine-grid run: a regular Kármán street of alternating vortices, spaced about 5.2 D apart, persisting to the edge of the plot at 25 D.

## 3. Grid uncertainty

| Quantity | Coarse | Medium | Fine | Behaviour (R) | Observed order | Extrapolated | U, fine grid |
|---|---:|---:|---:|---|---:|---:|---:|
| Mean Cd | 1.3451 | 1.3490 | 1.3496 | monotonic (0.16) | 4.6 | 1.3500 | 0.04 % |
| Cl' | 0.2341 | 0.2372 | 0.2373 | monotonic (0.02) | 9.6 | 0.2373 | 0.03 % |
| St | 0.1635 | 0.1653 | 0.1659 | monotonic (0.36) | 2.5 | 0.1665 | 0.39 % |
| Cl amplitude | 0.3315 | 0.3356 | 0.3357 | monotonic (0.02) | 10.0 | 0.3357 | 0.02 % |
| Cd half range | 0.00967 | 0.00982 | 0.00974 | oscillatory (-0.54) | — | — | 0.77 % |

Table 5. Grid study by ITTC 7.5-03-01-01 (`../common/study.py`), refinement ratio 1.5, fine-grid GCI with a safety factor of 1.25. Where the observed order exceeds 2, the uncertainty uses order 2.

Observed orders well above 2 for Cd and Cl' mean the coarse grid is outside the asymptotic range. The medium and fine grids agree to 0.05 %. So the bound is small but rests on two close values, not on a clean order. St converges at about the formal order (2.5), and its uncertainty is the largest of the three at 0.39 %.

## 4. Domain and solver settings

| Change (medium grid unless stated) | Cd | Cl' | St |
|---|---:|---:|---:|
| Sides and inlet 20 D → 40 D (blockage 2.5 % → 1.25 %) | -1.2 % | -1.8 % | -0.9 % |
| Coarse grid: pressure tolerance 10⁻⁶ instead of 10⁻⁷, no non-orthogonal corrector instead of one | +0.005 % | +0.09 % | +0.006 % |

Table 6. Sensitivity runs. Each entry is the change caused by the setting in the first column.

- **Domain.** The domain effect is larger than the grid uncertainty for every quantity, so the domain sets the accuracy here, not the grid. Qu et al. (2013), Table 2, report the same direction: from H = 200 D to H = 60 D, Cd rises 1.2 %, Cl' 1.9 % and St 0.8 %.
- **Solver settings.** The pressure solve was loosened partway through the study to keep the fine grid affordable on a shared machine. The coarse grid was run both ways (`coarse_tight` in `results/results.json`, averaged over 176 to 299 D/U). The change is two orders of magnitude below the domain effect.

## 5. References

| Reference | Quantity at Re = 100 | Locator | Read in |
|---|---|---|---|
| Qu, L., Norberg, C., Davidson, L., Peng, S.-H., Wang, F. (2013). Quantitative numerical analysis of flow past a circular cylinder at Reynolds number between 50 and 200. *J. Fluids Struct.* 39, 347–370. doi:10.1016/j.jfluidstructs.2013.02.007 | Cd 1.319, Cl' 0.2253, St 0.1648 (H = 120 D, time step 0.005) | Table 2, case D9 | the source (authors' accepted manuscript, Chalmers repository) |
| Same | Domain series at a larger time step: H = 200, 120, 100, 60 D give Cd 1.310, 1.315, 1.317, 1.326 and St 0.1647 to 0.1660 | Table 2, cases D1–D4 | the source |
| Williamson, C.H.K. (1996). Vortex dynamics in the cylinder wake. *Annu. Rev. Fluid Mech.* 28, 477–539. doi:10.1146/annurev.fl.28.010196.002401. Fit from Williamson (1988), *Phys. Fluids* 31, 2742, doi:10.1063/1.866978 | St = -3.3265/Re + 0.1816 + 1.6×10⁻⁴ Re = 0.1643, a fit to parallel-shedding experiments | 1996 review, p. 494, Fig. 7a | the 1996 review; the 1988 paper was not seen |
| Norberg, C. (2001). Flow around a circular cylinder: aspects of fluctuating lift. *J. Fluids Struct.* 15, 459–469. doi:10.1006/jfls.2000.0367 | Cl' = (ε/30 + ε²/90)^½, ε = (Re − Re_c)/Re_c; 0.2251 with Re_c = 47.4 | formula as applied in Qu et al. (2013), p. 22 | secondary (Qu et al.) |
| Posdziech, O., Grundmann, R. (2007). *J. Fluids Struct.* 23, 479–499. doi:10.1016/j.jfluidstructs.2006.09.004 | Cd 1.325, Cl' 0.228, St 0.1644 (H = 140 D) | quoted in Qu et al. (2013), Table 1 | secondary |
| Park, J., Kwon, K., Choi, H. (1998). *KSME Int. J.* 12, 1200–1205. doi:10.1007/BF02942594 | Cd 1.33, St 0.165 | quoted in Qu et al. (2013), Table 1 | secondary |
| Henderson, R.D. (1995). Details of the drag curve near the onset of vortex shedding. *Phys. Fluids* 7, 2102–2104. doi:10.1063/1.868459 | Cd 1.35 | quoted in Marzouk, arXiv:2410.13892, Table III | secondary |

Table 7. References and the values used. "Secondary" means the original was not seen and the value is quoted from the named paper. Every value is also in `results/results.json`. The tests check the two fitted formulas against the quoted values.

Qu et al. (2013), Table 1, quote other 2-D results at Re = 100: Cd 1.318 to 1.336, St 0.164 to 0.166 and Cl' 0.222 to 0.235. Those originals were not checked. Henderson's 1.35, quoted secondhand, lies at the top of that range, and the earlier gate band of 1.33 to 1.37 rests on it. The issue cites Henderson as 1997, *Phys. Fluids* 9. His drag-curve paper is 1995, *Phys. Fluids* 7, as cited here. The issue's Cambridge link is Jiang, H., Cheng, L. (2017), *J. Fluid Mech.* 832, 170–188. Its abstract gives no value at Re = 100, so it is not used.

**Earlier result.** PR 1219 ran one 21 120-cell O-grid on OpenFOAM v2312 and gave Cd 1.344 and St 0.1655. That case is in `docs/api/cfd/cases/cylinder_re100/`. Its Cd matches the coarse grid here (1.345), and its St lies between this work's medium and fine values. It had no grid study and no domain check.

## 6. Use in the wind vortex-shedding check

The vortex-shedding check of the wind-load module (issue 4974) is not on main. It is in open PR 4976, `src/digitalmodel/wind/vortex.py`, and takes the Strouhal number as a sourced input (`shedding_frequency`, `critical_speed` and `vortex_check`). When that module merges, this run supports one input:

- **Laminar 2-D shedding from a smooth circular cylinder, Re ≈ 50 to 180.** Use St = 0.164 to 0.166. Cite this page or the Williamson fit (0.1643 at Re = 100). The value is grid-converged to 0.4 % and domain-checked to 0.9 %.
- **Chimneys, stacks, risers and towers in wind (Re 10⁴ to 10⁷).** This run does not support them. There St depends on the Reynolds-number regime, surface roughness and turbulence. It must come from the governing code (for example DNV-RP-C205 for a free-to-download source), entered as a sourced input, not from this laminar case.

This run is the solver validation under any later CFD of the shedding regime that matters for wind. It shows that `pimpleFoam` with these schemes reproduces the shedding frequency within 1 % and the drag within the domain-blockage effect.

## 7. Limits

- **Two-dimensional by design.** Above Re ≈ 190 the wake becomes three-dimensional, and a 2-D run is no longer a model of the real flow.
- **Blockage.** The domain is narrower than the H = 120 to 200 D of the best benchmarks. The 2.5 % blockage raises the coefficients by 1 to 2 % (Section 4). The H = 80 D run was made on the medium grid only.
- **Package builder.** `build_cylinder_case` in `src/digitalmodel/solvers/openfoam/validation/cylinder.py` still writes a plain box without the cylinder. The working case is the generator here. A generated case also runs through the package runner (`openfoam run <case> --no-vtk`), from a uniform start without the vortex seed.

## 8. Reproduce

```sh
python make_case.py <runs>/coarse --grid coarse --np 2 --run
python make_case.py <runs>/medium --grid medium --np 2 --run
python make_case.py <runs>/fine --grid fine --np 3 --run
python make_case.py <runs>/medium_wide --grid medium --wide --np 2 --run
python reduce.py <runs> results && python plot.py <runs> results
```

The generator writes the case, runs blockMesh, sets the starting field, then decomposes and runs. It records the mesh quality, Courant number, build and wall times in `manifest.json`. `results/runs.json` holds the set-up and manifest of every run. `results/history_<run>.csv` holds Cd and Cl every 0.05 D/U. Raw fields are not kept. The figures need only the fine run's final time, which the generator rebuilds in about 1.5 h on three cores.

`coarse_tight` (Section 4) is the coarse grid with `P_TOL = 1e-7` and `nNonOrthogonalCorrectors 1` in `make_case.py`, run to 300 D/U.

The tests in `tests/solvers/openfoam/validation/test_cylinder_re100_run_record.py` check the gate, the settled flags and the grid uncertainty. They also recompute the fine-grid mean Cd, Cl' and St from the committed history.
