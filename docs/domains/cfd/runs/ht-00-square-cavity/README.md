# HT-00: laminar square air cavity (de Vahl Davis 1983)

**Answer.** OpenFOAM v2606 reproduces the de Vahl Davis (1983) bench mark solution at Ra = 1e3, 1e4, 1e5 and 1e6 (Pr = 0.71). On the fine grid (160 x 160), every velocity maximum is within 0.6 % of the paper. Every position is within 0.0004 L. The mean Nusselt number on the hot wall is within 0.30 % of the paper's wall value Nu_0 and within 0.38 % of its cavity mean Nu-bar. Against the finer reference of Hortmann et al. (1990), it is within 0.09 % (0.01 % after Richardson extrapolation). The three-grid numerical uncertainty is at most 0.16 %.

Twenty-three of the 24 comparisons with the paper lie within the ASME V&V 20 validation uncertainty u_val = sqrt(u_num^2 + u_D^2), where u_D is the paper's own error estimate. The exception is Nu_0 at Ra = 1e4: it is 0.30 % above 2.238, and u_val is 0.20 %. The run itself balances heat to 0.001 % (hot wall against cold wall), and it matches both the paper's Nu-bar (2.243, +0.08 %) and Hortmann et al. (2.245, -0.01 %). The 0.22 % gap between the paper's own Nu_0 and Nu-bar therefore explains the miss, not this run. The paper itself rates its wall value as the less accurate one (p. 263).

| Ra | Quantity | de Vahl Davis (1983) | This work, 160 x 160 | Difference | u_num | u_val | abs(E) <= u_val |
|---|---|---:|---:|---:|---:|---:|---|
| 1e3 | Nu_0, hot wall mean | 1.117 | 1.1177 | +0.06 % | 0.003 % | 0.10 % | yes |
| 1e3 | u_max (y) | 3.649 (0.813) | 3.6489 (0.8132) | -0.00 % (+0.0002) | 0.025 % | 0.10 % | yes |
| 1e3 | v_max (x) | 3.697 (0.178) | 3.6969 (0.1783) | -0.00 % (+0.0003) | 0.027 % | 0.10 % | yes |
| 1e4 | Nu_0, hot wall mean | 2.238 | 2.2447 | +0.30 % | 0.002 % | 0.20 % | **no**; +0.08 % against Nu-bar 2.243 |
| 1e4 | u_max (y) | 16.178 (0.823) | 16.1837 (0.8232) | +0.04 % (+0.0002) | 0.048 % | 0.21 % | yes |
| 1e4 | v_max (x) | 19.617 (0.119) | 19.6267 (0.1189) | +0.05 % (-0.0001) | 0.016 % | 0.20 % | yes |
| 1e5 | Nu_0, hot wall mean | 4.509 | 4.5224 | +0.30 % | 0.024 % | 0.30 % | yes |
| 1e5 | u_max (y) | 34.73 (0.855) | 34.7591 (0.8546) | +0.08 % (-0.0004) | 0.062 % | 0.31 % | yes |
| 1e5 | v_max (x) | 68.59 (0.066) | 68.6306 (0.0659) | +0.06 % (-0.0001) | 0.162 % | 0.34 % | yes |
| 1e6 | Nu_0, hot wall mean | 8.817 | 8.8331 | +0.18 % | 0.123 % | 1.01 % | yes |
| 1e6 | u_max (y) | 64.63 (0.850) | 64.8917 (0.8500) | +0.40 % (-0.0000) | 0.150 % | 1.01 % | yes |
| 1e6 | v_max (x) | 219.36 (0.0379) | 220.6436 (0.0377) | +0.59 % (-0.0002) | 0.061 % | 1.00 % | yes |

Table 1. Fine-grid results against Table V of the paper. Velocities are in units of alpha/L and positions in units of L, measured from the lower hot corner. The position differences are in brackets, in units of L. The position checks against u_val all pass and are in [results.md](results.md), Table A. That table also gives the three-grid status and order of each quantity, and Table B gives the comparison with Hortmann et al.

Inputs: [case.yaml](case.yaml). Full numbers: [results.json](results.json), generated tables: [results.md](results.md).

## 1. Reference values and where they come from

| Quantity | Ra = 1e3 | 1e4 | 1e5 | 1e6 | Source |
|---|---:|---:|---:|---:|---|
| Nu_0, mean on the hot wall x = 0 | 1.117 | 2.238 | 4.509 | 8.817 | Paper, Table V, p. 256 |
| Nu-bar, mean over the cavity | 1.118 | 2.243 | 4.519 | 8.800 | Paper, Table V; also Gjesdal et al. (2003), Table 1 |
| u_max on x = 1/2, at y | 3.649 at 0.813 | 16.178 at 0.823 | 34.73 at 0.855 | 64.63 at 0.850 | Paper, Table V |
| v_max on y = 1/2 (the paper's w_max), at x | 3.697 at 0.178 | 19.617 at 0.119 | 68.59 at 0.066 | 219.36 at 0.0379 | Paper, Table V |
| Estimated error of the bench mark | 0.1 % | 0.2 % | 0.3 % | 1 % | Paper, Table VII, p. 261 |
| Nu, Hortmann et al. (1990) | not listed | 2.245 | 4.522 | 8.825 | Gjesdal et al. (2003), Table 1 |

Table 2. Reference values. The paper's values were read from a scanned copy of the original article, and the OCR text was checked against the page image. The paper calls the vertical coordinate z and the vertical velocity w. No figure was digitised.

The task asks for the mean Nusselt number on the hot wall, which is the paper's Nu_0. For a steady solution with adiabatic top and bottom, the wall value and the cavity mean are the same quantity. The paper's two values differ by 0.04 to 0.22 % through its own discretisation error, so both are compared.

## 2. Case

| Item | Value |
|---|---|
| Geometry | Square, L = 1 m, one cell deep (2-D, front and back `empty`) |
| Boundary conditions | Left wall hot, right wall cold, Delta T = 1 K; top and bottom adiabatic; no slip on all walls |
| Fluid | Boussinesq, beta = 1e-3 1/K, g = 9.81 m/s2, Pr = 0.71; nu set so that Ra = g beta Delta T L^3 / (nu alpha) exactly |
| Solver | `buoyantBoussinesqSimpleFoam`, OpenFOAM v2606, steady SIMPLE (consistent), laminar |
| Schemes | `linearUpwind` for U and T (second order), `Gauss linear corrected` Laplacian |
| Convergence | Initial residuals below 1e-7 (p_rgh) and 1e-8 (U, T); relaxation 0.7 on all three |
| Grids | 40 x 40, 80 x 80, 160 x 160; symmetric grading, middle cell 4 x the wall cell, refinement ratio 2 |

Table 3. Set-up, the same for every run. The fine grid's wall cell is 0.0029 L wide; at Ra = 1e6 the thermal boundary layer is about 0.03 L thick.

The post-processing uses the cell values of the final iteration only:

- wall Nusselt number: a one-sided second-order gradient through the wall temperature and the first two cell centres in each row, integrated over the wall with the cell heights (the paper also uses a second-order wall formula);
- u_max: the mean of the two columns either side of x = 1/2, which are equidistant because the grading is symmetric; the peak value and its position come from a parabola through the largest value and its two neighbours;
- v_max: the same along the two middle rows.

## 3. Mesh study and grid convergence index

The grid convergence index (GCI) follows Roache, with the procedure of Celik et al. (2008) adopted by ASME V&V 20. It uses refinement ratio r = 2, a representative size h = L/N and safety factor 1.25, through `htlib.gci` and `digitalmodel.verification.grid_convergence`. When an observed order is above the formal order 2, the uncertainty uses order 2, so that the uncertainty is not understated. When the three values do not converge monotonically (they oscillate, or the observed order is not positive), the uncertainty is three times the spread of the three values.

| Ra | Nu_0: p, GCI fine | u_max: p, GCI fine | v_max: p, GCI fine |
|---|---|---|---|
| 1e3 | 2.72, 0.001 % | 1.96, 0.025 % | 1.90, 0.027 % |
| 1e4 | 2.55, 0.002 % | no order: values within 0.02 %, u_num 0.048 % | 1.65, 0.016 % |
| 1e5 | 2.05, 0.023 % | 1.98, 0.062 % | oscillatory, values within 0.06 %, u_num 0.162 % |
| 1e6 | 2.20, 0.103 % | 1.60, 0.150 % | 2.51, 0.039 % |

Table 4. Observed order p and fine-grid GCI. The observed orders, 1.6 to 2.7, bracket the formal order 2 of the schemes. The two non-monotone triplets change by less than 0.06 % across all three grids, at the level of the peak fit.

The coarse grid (40 x 40) is already within 1.9 % of the paper on every value at every Rayleigh number. The largest coarse-grid difference is Nu_0 at Ra = 1e6, at +1.84 %; the medium grid (80 x 80) is within 0.73 %.

## 4. Run times

| Ra | Coarse, 1 600 cells | Medium, 6 400 cells | Fine, 25 600 cells |
|---|---:|---:|---:|
| 1e3 | 4.7 s (1 677 it.) | 58.9 s (6 058 it.) | 896.8 s (21 392 it.) |
| 1e4 | 3.1 s (1 105 it.) | 39.5 s (3 929 it.) | 624.0 s (13 927 it.) |
| 1e5 | 2.6 s (951 it.) | 31.8 s (3 233 it.) | 490.0 s (11 172 it.) |
| 1e6 | 2.2 s (796 it.) | 24.5 s (2 549 it.) | 362.0 s (8 529 it.) |

Table 5. Solver wall time and SIMPLE iterations to the residual targets: one core per run, four runs at a time, on an AMD Threadripper PRO 3955WX with 8 threads available to the job (CPU model in each `manifest` of results.json). The whole sweep of 12 runs took 15 min. Every run met the 15-minute limit. Ra = 1e3 on the fine grid came within 4 s of it, because SIMPLE converges slowly when buoyancy coupling is weak. The driver sends the solver the stop-and-write signal at 900 s, so a run cannot exceed the limit.

## 5. Limits

- 2-D, steady and laminar. These are the conditions of the bench mark. They are not those of a 3-D or turbulent enclosure.
- The comparison is with numerical bench marks, not with measurements. It establishes that the solver and its set-up solve the Boussinesq equations correctly. It does not establish that the Boussinesq model represents a real air cavity.
- One scheme set (`linearUpwind`) and one structured mesh family. The existing [mesh topology study](../../../../api/cfd/cases/mesh_topology/README.md) covers other mesh types at Ra = 1e5.
- The extrapolated positions in the paper carry a stated error (Table VII) but no separate one for positions. This record applies the Table VII percentage to positions as well.

## 6. Reproduce

```sh
alias py='uv run --no-project --python 3.12 --with numpy --with pyyaml python'
py scripts/cfd/heat_transfer/ht00_square_cavity.py all --jobs 4        # build, mesh, solve 12 runs, reduce
py scripts/cfd/heat_transfer/ht00_square_cavity.py reduce              # tables again from the stored runs
py scripts/cfd/heat_transfer/ht00_square_cavity.py run --ra 1e6 --grid fine
```

OpenFOAM is taken from `DM_OPENFOAM_DIR` (default `/usr/lib/openfoam/openfoam2606`). Raw fields go to `~/ws/_runs/cfd/ht-00` (`--root` changes this) and are not in git. The post-processing test `tests/cfd/test_ht00_square_cavity.py` runs in under a second on a stored 16 x 16 result (`tests/cfd/fixtures/ht00_square_cavity_ra1e5_n16`).

## References

1. G. de Vahl Davis (1983). Natural convection of air in a square cavity: a bench mark numerical solution. Int. J. Numer. Methods Fluids 3, 249-264. https://doi.org/10.1002/fld.1650030305
2. M. Hortmann, M. Peric, G. Scheuerer (1990). Finite volume multigrid prediction of laminar natural convection: bench-mark solutions. Int. J. Numer. Methods Fluids 11, 189-207. https://doi.org/10.1002/fld.1650110206. Values as tabulated in reference 3.
3. T. Gjesdal, C. E. Wasberg, O. Andreassen (2003). Spectral element simulations of buoyancy-driven flow. arXiv:physics/0305049, Table 1. https://arxiv.org/abs/physics/0305049
4. I. B. Celik, U. Ghia, P. J. Roache, C. J. Freitas, H. Coleman, P. E. Raad (2008). Procedure for estimation and reporting of uncertainty due to discretization in CFD applications. J. Fluids Eng. 130, 078001.
5. ASME V&V 20-2009 (R2021). Standard for Verification and Validation in Computational Fluid Dynamics and Heat Transfer.

## Continual improvement

- Ra = 1e3 on the fine grid used 897 s of the 900 s limit. Higher relaxation at low Ra, or starting from the medium-grid field (`mapFields`), should cut the fine-grid runs several times over. Either change should be checked against the stored values.
- Add HT-00 to the [benchmark registry](../../benchmark-registry.yaml) as the laminar natural-convection entry, with evidence checks on `results.json`. That changes a published status, so it needs its own review.
- Next rungs: a tall cavity at aspect ratio 8 (the Christon, Gresho and Sutton 2002 bench mark, unsteady), then a 3-D cubic cavity, then the turbulent HT-01 case, which still fails on peak velocity.
- Repeat the study with a second scheme (`limitedLinear`), to separate the scheme error from the grid error.
