# HT-00: laminar square air cavity (de Vahl Davis 1983)

**Answer.** OpenFOAM v2606 reproduces the de Vahl Davis (1983) bench mark solution at Ra = 1e3, 1e4, 1e5 and 1e6 (Pr = 0.71). On the fine grid (160 x 160), every velocity maximum is within 0.6 % of the paper (largest 0.59 %). Every position is within 0.0004 L (largest 0.00036 L). The mean Nusselt number on the hot wall is within 0.31 % of the paper's wall value Nu_0 (largest 0.301 %) and within 0.38 % of its cavity mean Nu-bar. Against the finer reference of Hortmann et al. (1990) it is within 0.1 % (largest 0.093 %), and within 0.011 % after Richardson extrapolation. The three-grid numerical uncertainty u_num is at most 0.17 % for the Nusselt numbers and speeds (largest 0.161 %, v_max at Ra = 1e5). For the positions it is at most 0.73 % of the value (x of v_max at Ra = 1e5, 0.00048 L) and at most 0.0011 L (y of u_max at Ra = 1e4, 0.125 % of 0.823).

Twenty-three of the 24 comparisons with the paper meet this project's verification criterion: abs(E) <= sqrt(u_num^2 + u_D^2), where E is this work minus the paper and u_D is the paper's own error estimate (Table VII). Both sides are numerical solutions, so this is a solution-verification check against a bench mark, not an ASME V&V 20 validation, which compares with an experiment and estimates model error. The paper gives u_D as an estimated accuracy, not as a statistical uncertainty, and the criterion uses it as a bound. For positions, u_D is the larger of the Table VII percentage of the value and half the last digit printed in Table V, which is the rounding bound of the printed value. The exception is Nu_0 at Ra = 1e4: it is 0.30 % above 2.238, and the allowance is 0.20 %. The run itself balances heat to 0.001 % (hot wall against cold wall), and it matches both the paper's Nu-bar (2.243, +0.08 %) and Hortmann et al. (2.245, -0.01 %). The paper's own Nu_0 and Nu-bar differ by 0.22 % at this Ra, and the paper rates its wall value as the less accurate one (pp. 262-263). That is consistent with the miss lying in the reference wall value; this record does not isolate the cause.

Only runs that converged, were not stopped at the time limit, exited cleanly and passed `checkMesh` enter the comparison. All 12 stored runs meet these conditions.

| Ra | Quantity | de Vahl Davis (1983) | This work, 160 x 160 | Difference | u_num | Allowance | abs(E) <= allowance |
|---|---|---:|---:|---:|---:|---:|---|
| 1e3 | Nu_0, hot wall mean | 1.117 | 1.1177 | +0.06 % | 0.003 % | 0.100 % | yes |
| 1e3 | u_max (y) | 3.649 (0.813) | 3.64889 (0.8132) | -0.00 % (+0.0002) | 0.024 % | 0.103 % | yes |
| 1e3 | v_max (x) | 3.697 (0.178) | 3.69689 (0.1783) | -0.00 % (+0.0003) | 0.027 % | 0.103 % | yes |
| 1e4 | Nu_0, hot wall mean | 2.238 | 2.24473 | +0.30 % | 0.003 % | 0.200 % | **no**; +0.08 % against Nu-bar 2.243 |
| 1e4 | u_max (y) | 16.178 (0.823) | 16.1837 (0.8232) | +0.04 % (+0.0002) | 0.048 % | 0.206 % | yes |
| 1e4 | v_max (x) | 19.617 (0.119) | 19.6267 (0.1189) | +0.05 % (-0.0001) | 0.016 % | 0.201 % | yes |
| 1e5 | Nu_0, hot wall mean | 4.509 | 4.52241 | +0.30 % | 0.024 % | 0.301 % | yes |
| 1e5 | u_max (y) | 34.73 (0.855) | 34.7591 (0.8546) | +0.08 % (-0.0004) | 0.062 % | 0.306 % | yes |
| 1e5 | v_max (x) | 68.59 (0.066) | 68.6306 (0.0659) | +0.06 % (-0.0001) | 0.161 % | 0.341 % | yes |
| 1e6 | Nu_0, hot wall mean | 8.817 | 8.83315 | +0.18 % | 0.123 % | 1.008 % | yes |
| 1e6 | u_max (y) | 64.63 (0.850) | 64.8917 (0.8500) | +0.40 % (-0.0000) | 0.150 % | 1.011 % | yes |
| 1e6 | v_max (x) | 219.36 (0.0379) | 220.644 (0.0377) | +0.59 % (-0.0002) | 0.061 % | 1.002 % | yes |

Table 1. Fine-grid results against Table V of the paper. Velocities are in units of alpha/L and positions in units of L, measured from the lower hot corner. The position differences are in brackets, in units of L. The position checks against the criterion all pass and are in [results.md](results.md), Table A. That table also gives the three-grid status and order of each quantity, and Table B gives the comparison with Hortmann et al.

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

The task asks for the mean Nusselt number on the hot wall, which is the paper's Nu_0. For a steady solution with adiabatic top and bottom, the wall value and the cavity mean are the same quantity. The paper's two values differ by 0.09 to 0.22 % (100 x abs(Nu_0 - Nu-bar) / Nu-bar from Table V: 0.089, 0.223, 0.221 and 0.193 % at Ra = 1e3 to 1e6) through its own discretisation error, so both are compared.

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

Table 3. Set-up, the same for every run. The fine grid's wall cell is 0.0029 L wide (`first_cell_from_wall` 0.00144 L is its centre). At Ra = 1e6 the thermal boundary layer is estimated, not measured, from the laminar scaling L Ra^(-1/4) = 0.032 L, about 11 wall-cell widths (0.0316 / 0.00288 = 11.0).

The post-processing uses the cell values of the final iteration only:

- wall Nusselt number: a one-sided second-order gradient through the wall temperature and the first two cell centres in each row, integrated over the wall with the cell heights (the paper also uses a second-order wall formula);
- u_max: the mean of the two columns either side of x = 1/2, which are equidistant because the grading is symmetric; the peak value and its position come from a parabola through the largest value and its two neighbours;
- v_max: the same along the two middle rows.

## 3. Mesh study and grid convergence index

The grid convergence index (GCI) follows Roache, with the procedure of Celik et al. (2008), the J. Fluids Eng. editorial policy. The order cap and the three-times-spread fallback below are this project's choices; no ASME basis is claimed for them. It uses refinement ratio r = 2, a representative size h = L/N and safety factor 1.25, through `htlib.gci` and `digitalmodel.verification.grid_convergence`. When an observed order is above the formal order 2, the uncertainty uses order 2, so that the uncertainty is not understated. When the three values oscillate, or change monotonically but with an observed order that is not positive (the increments grow towards the fine grid), the uncertainty is three times the spread of the three values. The orders below are computed from the six significant digits stored per run in results.json; the driver now stores 12.

| Ra | Nu_0: p, GCI fine | u_max: p, GCI fine | v_max: p, GCI fine |
|---|---|---|---|
| 1e3 | 2.75, 0.001 % | 1.97, 0.024 % | 1.90, 0.027 % |
| 1e4 | 2.46, 0.002 % | observed order not positive (p = log2 of a ratio below 1): values within 0.02 %, u_num 0.048 % | 1.63, 0.016 % |
| 1e5 | 2.05, 0.023 % | 1.98, 0.062 % | oscillatory, values within 0.06 %, u_num 0.161 % |
| 1e6 | 2.20, 0.103 % | 1.60, 0.150 % | 2.51, 0.039 % |

Table 4. Observed order p and fine-grid GCI. The observed orders, 1.60 to 2.75, bracket the formal order 2 of the schemes. The two triplets without a usable order, one oscillatory and one monotone with a negative order, change by less than 0.06 % across all three grids, at the level of the peak fit. At Ra = 1e4, u_max rises monotonically, 16.1811, 16.1821, 16.1837 from coarse to fine, but the increment grows from 0.0010 to 0.0016, so p = log2(0.0010/0.0016) = -0.678 and no positive order exists.

The coarse grid (40 x 40) is already within 1.9 % of the paper for Nu_0, both speeds and both positions at every Rayleigh number (largest +1.84 %, Nu_0 at Ra = 1e6). Against the paper's cavity mean Nu-bar the same coarse value is +2.04 % (8.97919 against 8.800), so across all six comparisons the coarse bound is 2.04 %. The medium grid (80 x 80) is within 0.74 % on all six (largest 0.733 %, v_max at Ra = 1e6).

## 4. Run times

| Ra | Coarse, 1 600 cells | Medium, 6 400 cells | Fine, 25 600 cells |
|---|---:|---:|---:|
| 1e3 | 4.7 s (1 677 it.) | 58.9 s (6 058 it.) | 896.8 s (21 392 it.) |
| 1e4 | 3.1 s (1 105 it.) | 39.5 s (3 929 it.) | 624.0 s (13 927 it.) |
| 1e5 | 2.6 s (951 it.) | 31.8 s (3 233 it.) | 490.0 s (11 172 it.) |
| 1e6 | 2.2 s (796 it.) | 24.5 s (2 549 it.) | 362.0 s (8 529 it.) |

Table 5. Solver wall time and SIMPLE iterations to the residual targets, from each run's `manifest` in results.json: one solver process per run (`ranks` 1) on an AMD Ryzen Threadripper PRO 3955WX (`cpu`). The manifests do not record how many runs shared the machine or the elapsed time of the sweep, so neither is stated; the 12 solver times sum to 2 540.1 s, which is not an elapsed time. Every run finished inside the 15-minute limit. Ra = 1e3 on the fine grid came within 3.2 s of it (896.8 s), because SIMPLE converges slowly when buoyancy coupling is weak. At 900 s the driver sends the solver the stop-and-write signal; a solver still running 60 s later (`stop_grace_s`) is killed, so a run is bounded by about 960 s. A stopped or killed run is recorded as such and is left out of the comparison.

## 5. Limits

- 2-D, steady and laminar. These are the conditions of the bench mark. They are not those of a 3-D or turbulent enclosure.
- The comparison is with numerical bench marks, not with measurements. It is a verification of the solver and its set-up against the Boussinesq bench mark, not a validation in the sense of ASME V&V 20. It does not establish that the Boussinesq model represents a real air cavity.
- One scheme set (`linearUpwind`) and one structured mesh family. The existing [mesh topology study](../../../../api/cfd/cases/mesh_topology/README.md) covers other mesh types at Ra = 1e5.
- The extrapolated positions in the paper carry a stated error (Table VII) but no separate one for positions. This record applies the Table VII percentage to positions as well.

## 6. Reproduce

```sh
alias py='uv run --no-project --python 3.12 --with numpy --with pyyaml python'
py scripts/cfd/heat_transfer/ht00_square_cavity.py all --jobs 4        # build, mesh, solve 12 runs, reduce
py scripts/cfd/heat_transfer/ht00_square_cavity.py reduce              # tables again from the raw fields in --root
py scripts/cfd/heat_transfer/ht00_square_cavity.py recompare           # comparison and tables from the runs in results.json
py scripts/cfd/heat_transfer/ht00_square_cavity.py run --ra 1e6 --grid fine
```

`run` accepts only the Rayleigh numbers and grids of case.yaml, each once; `--ra` or `--grid` given without a value is an error, and an omitted selector means every value. Before any job starts, `run` checks that each target directory is absent or holds the same Ra and grid (its case_setup.json), and stops untouched otherwise. `reduce` checks each case's saved Ra and cells per side and keeps the saved Ra with each run in results.json. The comparison checks each run's saved Ra, cells per side and manifest cell count against its place in case.yaml, so two runs of the same size swapped between Rayleigh numbers are refused; a run without a saved Ra is refused too. The 12 stored runs predate this field: their Ra was added once from the reviewed record. Grid sizes in case.yaml must be positive even integers (the centreline velocities average the two cell rows either side of the mid-plane; 160.0 is refused too), checked before any target is touched. `reduce` writes nothing when it finds no run. `reduce` and `recompare` replace the record only with all 12 runs, Ra = 1e3, 1e4, 1e5 and 1e6 on three distinct grids, whatever Rayleigh numbers case.yaml lists; anything less goes only to a folder given with `--out` that is not the record folder (by any path). `recompare --out DIR` writes there and leaves the record unchanged; `run` rejects `--out`. A run killed before it wrote a solution counts as missing. OpenFOAM is taken from `DM_OPENFOAM_DIR` (default `/usr/lib/openfoam/openfoam2606`). Raw fields go to `~/ws/_runs/cfd/ht-00` (`--root` changes this) and are not in git. The post-processing test `tests/cfd/test_ht00_square_cavity.py` runs in under a second on a stored 16 x 16 result (`tests/cfd/fixtures/ht00_square_cavity_ra1e5_n16`).

## References

1. G. de Vahl Davis (1983). Natural convection of air in a square cavity: a bench mark numerical solution. Int. J. Numer. Methods Fluids 3, 249-264. https://doi.org/10.1002/fld.1650030305
2. M. Hortmann, M. Peric, G. Scheuerer (1990). Finite volume multigrid prediction of laminar natural convection: bench-mark solutions. Int. J. Numer. Methods Fluids 11, 189-207. https://doi.org/10.1002/fld.1650110206. Values as tabulated in reference 3.
3. T. Gjesdal, C. E. Wasberg, O. Andreassen (2003). Spectral element simulations of buoyancy-driven flow. arXiv:physics/0305049, Table 1. https://arxiv.org/abs/physics/0305049
4. I. B. Celik, U. Ghia, P. J. Roache, C. J. Freitas, H. Coleman, P. E. Raad (2008). Procedure for estimation and reporting of uncertainty due to discretization in CFD applications. J. Fluids Eng. 130, 078001.

## Continual improvement

- Ra = 1e3 on the fine grid used 897 s of the 900 s limit. Higher relaxation at low Ra, or starting from the medium-grid field (`mapFields`), should cut the fine-grid runs several times over. Either change should be checked against the stored values.
- Add HT-00 to the [benchmark registry](../../benchmark-registry.yaml) as the laminar natural-convection entry, with evidence checks on `results.json`. That changes a published status, so it needs its own review.
- Next rungs: a tall cavity at aspect ratio 8 (the Christon, Gresho and Sutton 2002 bench mark, unsteady), then a 3-D cubic cavity, then the turbulent HT-01 case, which still fails on peak velocity.
- Repeat the study with a second scheme (`limitedLinear`), to separate the scheme error from the grid error.
