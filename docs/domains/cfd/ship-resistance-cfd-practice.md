# Calm-water ship resistance CFD: current practice

**Answer.** A credible calm-water resistance result from OpenFOAM rests on four things, all fixed before the target hull is run:

- **A benchmark hull validated against public tank data.** KCS, KVLCC2 or DTC, on the same code version, host class and settings as the production runs.
- **A systematic grid family with a stated uncertainty.** At least three grids at a constant refinement ratio near √2, with a GCI or least-squares uncertainty.
- **An iterative-convergence rule fixed in advance.** It covers forces, not only residuals, and is measured in whole oscillation cycles.
- **A near-wall treatment kept inside its valid range on every grid.** Either wall-resolved (y+ ≤ 1) or wall functions (30 < y+ < 100).

Done this way:

- RANS resistance agrees with tank data to about 2 % at design Froude number.
- Double-body form factors from independent codes scatter by 1 to 2.5 %.
- Under-resolved set-ups typically read 3 to 9 % low, and worse at low Froude number.

This page is the research basis for the [ship resistance CFD road map](roadmaps/ship-resistance-cfd.md). Reusable open-source cases, speed-ups judged against evidence, and libraries are in [open-source and speed-ups](open-source-and-speed-ups.md); how runs are executed is in the [rerun rules](rerun-rules.md). All sources were accessed on 2026-12-15. Items marked *not verified* were not read in a primary source.

## 1. The governing procedures

1. **ITTC 7.5-03-02-04, Practical Guidelines for Ship Resistance CFD (Rev 02, 2024) [3]**
   - **Domain.** About 1 L upstream, downstream and to the side, and more for blunt bodies, low Froude number or free-surface cases.
   - **Grid.** Wall stretching below 1.2; second-order convection; a compressive VoF scheme; systematic grid refinement "imperative" for at least one condition.
   - **Attitude and time.**
     - Sinkage and trim should be free (two degrees of freedom) when validating against free-model data.
     - First-order time is admissible for pseudo-steady runs. Genuinely unsteady flow needs second-order time.
   - **Form factor.**
     - Use a double body at the static draft (free surface replaced by a symmetry plane), with `(1+k) = C_T,DB / C_F,ITTC57`.
     - A deeply immersed transom "may be problematic" and needs a special procedure.
     - A bulb near the waterline can be problematic at low speed.
2. **ITTC 7.5-03-02-03, Practical Guidelines for Ship CFD Applications (Rev 02, 2024) [2]**
   - **Free surface.** At least 40 cells per shortest resolved wavelength with second-order schemes.
   - **Near wall.**
     - Wall-resolved: y+ ≤ 1, at least 3 points in the viscous sublayer and about 20 across the boundary layer.
     - Wall functions: 30 < y+ < 100, about 15 points.
   - **Time step.** Δt < 0.01 L/U for one- and two-equation models; at least 100 steps per period of a periodic phenomenon.
   - **Convergence.** Residuals should fall at least three orders. Where they oscillate, forces should be monitored and the iterative uncertainty estimated.
   - **Parallel.** 50 000 to 500 000 cells per core.
3. **ITTC 7.5-03-01-01, Uncertainty Analysis in CFD Verification and Validation (Rev 05, 2024) [1]**
   - **Convergence ratio.** R = ε21/ε32 classifies the grid behaviour:

     | R | Behaviour |
     |---|---|
     | 0 < R < 1 | monotonic convergence |
     | -1 < R < 0 | oscillatory convergence |
     | R > 1 | monotonic divergence |
     | R < -1 | oscillatory divergence |
   - **Uncertainty methods.** Stern-Xing (three grids, factor of safety from the ratio of observed to formal order) or Eça-Hoekstra least squares (four or more grids).
   - **Refinement ratio.** r = 2 is "too large in most cases"; r = √2 is recommended.
   - **Wall functions.** Keep the near-wall spacing constant across the grid set, inside the log layer.
   - **Validation.** E = D - S is compared with U_V = √(U_D² + U_SN²), where U_SN² = U_I² + U_G² + U_T² + U_P². Validation is achieved at the U_V level when |E| < U_V.
   - **Worked examples.**
     - JBC, five structured grids from 3.4 to 25 M points: U(C_T) 0.6 to 0.7 %.
     - KCS, unsystematic hex-dominant grids: U(C_T) 6.75 %, because the observed order fell below 0.5.
4. **ITTC 7.5-03-01-02, Quality Assurance in Ship CFD Application (Rev 02, 2021) [4]**
   - Each organisation should write a code-specific best-practice guideline and then demonstrate its quality.
   - The guideline covers version, turbulence model, wall treatment, domain, cell counts, y+, time step, convergence criterion and degrees of freedom.
5. **ITTC 7.5-02-02-01, Resistance Test (Rev 05, 2021) [6]**
   - The ITTC-57 line, `C_F = 0.075 / (log10 Re - 2)²`, is 1.12 times the Hughes flat-plate line, so it already contains a small form allowance.
   - A CFD flat plate that reproduces Hughes reads about 0.89 × C_F57 and is behaving correctly.
   - A ship hull should read at or above its own flat-plate friction.
   - The Prohaska form factor is not valid for a wetted transom.

## 2. Discretisation uncertainty

1. **Celik et al. (2008) procedure [7]**
   - **Grids.** Three grids with h = (V/N)^(1/3) and r > 1.3, refined systematically.
   - **Apparent order.** `p = |ln|ε32/ε21| + q(p)| / ln r21`, with `q(p) = ln[(r21^p - s)/(r32^p - s)]` and `s = sign(ε32/ε21)`.
   - **Extrapolated value.** `φ_ext = (r21^p φ1 - φ2) / (r21^p - 1)`.
   - **Fine-grid index.** `GCI_fine = 1.25 e_a / (r21^p - 1)`, with `e_a = |(φ1 - φ2)/φ1|`.
   - **Oscillatory convergence.** Signalled by `ε32/ε21 < 0`; it should be reported, not hidden.
   - **Iterative error.** Must be at least an order below the grid error.
2. **Roache GCI [7a, 7b].** The original index, with a factor of safety of 1.25 for three-grid studies and 3 for two grids. Bibliography *not verified*.
3. **Eça and Hoekstra (2014) [8]**
   - **Fit.** Least squares to `φ_i = φ0 + α h_i^p`, falling back to first-order, second-order or mixed error models when p is out of range.
   - **Factor of safety.** 1.25 when 0.5 ≤ p < 2.1 and the fit scatter is small; otherwise 3.
   - **Where it is preferred.** Unstructured, snappyHexMesh-type grids, where three-grid Richardson estimates are erratic.

## 3. Benchmark hulls with public data

| Hull | Scale | Condition | Measured value | Source |
|---|---|---|---|---|
| KCS | λ 31.6, L_pp 7.2786 m | Tokyo 2015 Case 2.1, free sinkage and trim, with rudder, Fr 0.26, Re 1.26 × 10⁷ (2.196 m/s × 7.2786 m / 1.27 × 10⁻⁶ m²/s) | C_T = 3.711 × 10⁻³; sinkage -1.394 × 10⁻² m; trim -0.169° | [16] |
| KCS | same | same case, Fr 0.108 / 0.152 / 0.195 / 0.227 / 0.282 | C_T × 10³ = 3.796 / 3.641 / 3.475 / 3.467 / 4.501 | [16] |
| KCS | same | Gothenburg 2010, fixed attitude, Fr 0.26 | C_T about 3.56 to 3.58 × 10⁻³ (*not verified*) | [12] |
| KVLCC2 | λ 58, L_pp 5.5172 m | Fr 0.142, Re 4.6 × 10⁶ | C_T = 4.110 × 10⁻³ ± 1 % (*not verified* in primary) | [13] |
| DTC | λ 59.407 | Fn 0.174 to 0.218 | C_T × 10³ = 3.661 to 3.670 (*not verified* in primary) | [14][17] |
| KCS, KVLCC2 | model | double-body form factor, multi-code mean | k = 0.117 (KCS, Fn 0.26); 0.223 (KVLCC2 design, Fn 0.142); 0.181 (KVLCC2 ballast) | [9] |

Table 1. Benchmark data for calm-water resistance.

**Workshop accuracy.**

- **Gothenburg 2010** [5]:
  - 33 groups took part.
  - The mean resistance comparison error was -0.1 % of the data, with a 2.1 % standard deviation (4.7 % in 2005).
  - About half the groups demonstrated grid convergence, mostly on structured grids.
  - Sinkage and trim scattered more: about 8 % standard deviation above Fr 0.2.
- **Tokyo 2015** [18]: 36 groups on KCS, the ONR tumblehome and JBC. Per-variable statistics are *not verified*.
- **The next workshop** was hosted by MARIN in 2025 [19]. No results had been found.

## 4. What OpenFOAM studies achieved

| Study | Code and method | Hull, condition | Grids | C_T error against tank data |
|---|---|---|---|---|
| Gatin, Jasak, Vukčević 2015 [11] | foam-extend Naval Hydro: ghost-fluid free surface, k-ω SST, pseudo-steady with 6-DoF sinkage and trim, outlet relaxation zone | KCS, Fr 0.108 to 0.282 | 0.6 to 4.6 M, r about 1.28 | -0.4 % at Fr 0.26; under 2 % for Fr ≥ 0.195; -4.6 % and -4.9 % at Fr 0.108 and 0.152; U_G < 3 % at three of the Froude numbers |
| Ge and Bensow 2017 [12] | OpenFOAM interFoam (MULES vanLeer, SuperBee, isoAdvector), wall functions at y+ 30 to 50, LTS or Euler | KCS, Fr 0.26 | 1.56 M (deliberately coarse) | fixed attitude -3.0 to -5.5 % (C_F about 3 % low); free attitude -3.5 % (vanLeer) and +0.9 % (SuperBee) |
| Ferro et al. 2024 [13] | OpenFOAM level-set solver, snappyHexMesh, wall functions | KVLCC2, Fr 0.142 | 2.4 / 3.2 / 5.5 M | +1.16 / -0.58 / -0.26 %; oscillatory grid convergence, U_G 1.3 % |
| Islam and Guedes Soares 2019 [20] | OpenFOAM, three grids at √2 and three time steps | KCS, DTC, KVLCC2, JBC | three grids | the convergence type varied with variable and Froude number; the two uncertainty methods differed "significantly" (numbers *not verified*) |
| Wu 2025 [15] | OpenFOAM v6 interFoam, LTS for static runs, 2-DoF | KVLCC2; KCS | 0.39 / 1.2 / 3.6 M | KVLCC2 -14.3 / -5.4 / -1.0 %; KCS about -5 % |
| Keramati et al. 2026 [14] | OpenFOAM v2412 interFoam automated pipeline, wall functions at y+ about 56, 64 cells per wavelength, sponge zone, fixed attitude | KCS; DTC | 3.5 M; 9.9 M | KCS +14.0 % (Fr 0.108) to -8.9 % (Fr 0.26); DTC -4.1 to -7.5 %; viscous part not grid-converged; the authors limit the method to ranking hulls |

Table 2. Published OpenFOAM calm-water resistance accuracy.

**Lessons from Table 2.**

1. **A careful set-up is within 2 % at design Froude number.** That means free attitude, a damping or relaxation zone, a systematic grid family and an outlet absorber. The error grows at low Froude number, where waves are short against a grid sized for design speed.
2. **Under-resolution reads low.** Coarse grids with wall functions and fixed attitude under-predict by 3 to 9 %. The viscous part is the first to go.
3. **Vendor tutorials are demonstrators, not validated guidelines.** The OpenFOAM `DTCHull` tutorials [21] use LTS (`localEuler`, maxCo 10), a rough wall function and a coarse half-domain. `DTCHullMoving` adds rigid-body sinkage and trim with transient time stepping. No official accuracy statement exists.
4. **LTS has known limits.** The OpenFOAM 2.0.0 release note states that LTS "clearly violates the physics" of transient conservation [22]. When the flow is unsteady (wetted transom, breaking bow wave, a bulb near the surface), an LTS answer is a non-physical average, and a transient run with second-order time is needed.

## 5. Settings that make results repeatable

| Item | Practice | Basis |
|---|---|---|
| Grid family | At least 3 grids (Stern-Xing), preferably 4 (Eça-Hoekstra), at r = √2 in h. Scale the background cell, refinement levels and layer thickness together so the local ratio stays constant | [1][7] |
| Near wall | Wall-resolved y+ ≤ 1 (average y+ ≤ 0.5 recommended for form factors [10]); or wall functions 30 < y+ < 100 on every grid. Never in the buffer layer (5 < y+ < 30). These are general ranges. The KCS Step 1 validation here is wall-resolved: the pinned policy `config/cfd/kcs_step1_qa.json` caps hull y+ at 2 for Case 2.1, and a wall-function KCS run needs a reviewed policy revision first ([road map](roadmaps/ship-resistance-cfd.md), Step 1) | [1][2][10] |
| Free surface | At least 40 cells per shortest wavelength (64 used in [14]); about 20 cells per wave height is common practice (*not verified*) | [2][14] |
| Wave damping | An outlet damping or relaxation zone; OpenFOAM `verticalDamping` and `isotropicDamping` fvModels, sized against the wave residence time [23]; 1 to 2 wavelengths is common practice (*not verified*) | [11][23] |
| Time step | Δt < 0.01 L/U for two-equation models; LTS only when the end state is genuinely steady | [2][22] |
| Iterative convergence | Residuals down three orders; force mean over whole oscillation cycles; U_I = half the range of the final cycle; budget set in cycles, not iterations | [1][2][11] |
| Determinism | OpenFOAM results are not bitwise reproducible across decompositions and rank counts; issue trackers show interFoam results changing with decomposition [26]. Fix version, decomposition method and rank count per study, and measure run-to-run spread as part of U_I | [26] |
| Attitude | Free sinkage and trim for validation against free-model tests; fixed against free changed KCS C_T by about 1 % at Fr 0.26 in one study | [3][14] |
| Form factor | Double body at static draft, model-scale Re, ITTC-57 normalisation; multi-code standard deviation of (1+k) 1.2 to 2.1 % with ITTC-57 [9]; check for laminar regions [10] | [3][9][10] |

Table 3. Settings for repeatable resistance CFD.

## 6. Other tools and cross-code evidence

- **Same mesh, two codes.** STAR-CCM+ and OpenFOAM agree on C_F to about 3 % and differ mainly in residuary resistance, depending on the interface scheme [12].
- **The form-factor round robin [9].**
  - Nine organisations and seven codes took part, including SHIPFLOW, ISIS-CFD, NAGISA, STAR-CCM+ and an OpenFOAM-family code.
  - Code dependence exceeded turbulence-model dependence.
  - Full-scale double-body form factors scattered more than model-scale ones with extrapolation, so model scale remains preferred.
  - CFD-based form factors improved speed-trial predictions across 78 trials [10].
- **foam-extend Naval Hydro** (ghost-fluid free surface, relaxation zones) produced the best OpenFOAM-family KCS result in Table 2 [11].
- **SU2:** no ship-resistance validation was found.

## 7. Form factor from double-body CFD

| Item | Value |
|---|---|
| Multi-code k against ITTC-57 [9] | KCS 0.102 (Fn 0.152) and 0.117 (Fn 0.26); KVLCC2 design 0.212 to 0.223; KVLCC2 ballast 0.175 to 0.181 |
| Typical range | about 0.1 for fine container hulls; about 0.2 for full tanker hulls |
| A computed (1+k) below 1.0 (k < 0) | non-physical for a displacement hull; indicates hull friction below the flat-plate level, usually from boundary-layer under-resolution, buffer-layer wall functions, laminar regions or too few prism layers |
| Reynolds-number dependence | k at KCS Fn 0.152 is 0.015 below Fn 0.26; numerical friction lines largely remove the dependence [9] |
| Wall treatment | wall functions gave a smaller interquartile range than wall-resolved, with a similar overall range; no dependence on cell count was seen across the participants [9] |
| Pitfalls | immersed or wetted transom; bulb near the waterline; dynamic trim not represented; appendages present in the mesh but excluded from the force integral, or the reverse |

Table 4. Double-body form factor: typical values and pitfalls.

## References

All URLs were accessed on 2026-12-15.

1. ITTC (2024). Uncertainty Analysis in CFD Verification and Validation, Methodology and Procedures. 7.5-03-01-01 Rev 05. http://www.ittc.info/media/11950/75-03-01-01.pdf
2. ITTC (2024). Practical Guidelines for Ship CFD Applications. 7.5-03-02-03 Rev 02. http://www.ittc.info/media/11958/75-03-02-03.pdf
3. ITTC (2024). Practical Guidelines for Ship Resistance CFD. 7.5-03-02-04 Rev 02. http://www.ittc.info/media/11960/75-03-02-04.pdf
4. ITTC (2021). Quality Assurance in Ship CFD Application. 7.5-03-01-02 Rev 02. http://www.ittc.info/media/11952/75-03-01-02.pdf
5. ITTC Specialist Committee on CFD in Marine Hydrodynamics (2014). Final Report, 27th ITTC. https://ittc.info/media/6097/sc-cfd.pdf
6. ITTC (2021). Resistance Test. 7.5-02-02-01 Rev 05. http://www.ittc.info/media/11780/75-02-02-01.pdf
7. Celik, I. B., Ghia, U., Roache, P. J., Freitas, C. J., Coleman, H., Raad, P. E. (2008). Procedure for estimation and reporting of uncertainty due to discretization in CFD applications. ASME Journal of Fluids Engineering 130(7):078001. https://doi.org/10.1115/1.2960953
   - 7a. Roache, P. J. (1994). Perspective: a method for uniform reporting of grid refinement studies. Journal of Fluids Engineering 116:405-413. *Not verified.*
   - 7b. Roache, P. J. (1998). Verification and Validation in Computational Science and Engineering. Hermosa. *Not verified.*
8. Eça, L., Hoekstra, M. (2014). A procedure for the estimation of the numerical uncertainty of CFD calculations based on grid refinement studies. Journal of Computational Physics 262:104-130. https://doi.org/10.1016/j.jcp.2014.01.006
9. Korkmaz, K. B. et al. (2021). CFD based form factor determination method. Ocean Engineering 220:108451. https://research.chalmers.se/publication/521721/file/521721_Fulltext.pdf
10. Korkmaz, K. B., Werner, S., Bensow, R. (2021). Verification and validation of CFD based form factors as a combined CFD/EFD method. Journal of Marine Science and Engineering 9(1):75. https://research.chalmers.se/publication/522281/file/522281_Fulltext.pdf
11. Gatin, I., Jasak, H., Vukčević, V. (2015). Validation and verification of steady resistance KCS simulations with sinkage and trim using embedded free surface method. Tokyo 2015 Workshop on CFD in Ship Hydrodynamics. https://cloudtowingtank.com/wp-content/uploads/2021/02/GatinEtAl_sinkageAndTrimTokyo2015_paper.pdf
12. Ge, J., Bensow, R. (2017). Comparison of free surface capturing approaches in OpenFOAM for ship resistance prediction. NuTTS 2017. https://web-test.research.chalmers.se/publication/504634/file/504634_Fulltext.pdf
13. Ferro, P. et al. (2024). Enhanced level-set method for free surface flow applications. arXiv:2405.20958. https://arxiv.org/html/2405.20958v2
14. Keramati, A. et al. (2026). Localized generative design of ship hulls with diffusion models and high-fidelity assessment. arXiv:2610.12870. https://arxiv.org/html/2610.12870v1
15. Wu (2025). A CFD-based correction for ship mass and longitudinal center of gravity to improve resistance simulation. Mathematics 13(11):1788. https://www.mdpi.com/2227-7390/13/11/1788
16. NMRI (2015). Tokyo 2015 Workshop, KCS Case 2.1 instructions and EFD data (vary_Fr_2-1.xls). https://t2015.nmri.go.jp/Instructions_KCS/Case_2.1/Case_2-1.html
17. el Moctar, O., Shigunov, V., Zorn, T. (2012). Duisburg Test Case: post-Panamax container ship for benchmarking. Ship Technology Research 59(3):50-65. *Cited through [21]; original not read.*
18. Hino, T., Stern, F., Larsson, L., Visonneau, M., Hirata, N., Kim, J. (eds.) (2021). Numerical Ship Hydrodynamics: An Assessment of the Tokyo 2015 Workshop. Springer. https://link.springer.com/10.1007/978-3-030-47572-7
19. MARIN (2024). Workshop on CFD in Ship Hydrodynamics (announcement). https://www.marin.nl/en/news/workshop-on-cfd-in-ship-hydrodynamics
20. Islam, H., Guedes Soares, C. (2019). Uncertainty analysis in ship resistance prediction using OpenFOAM. Ocean Engineering 191:105805. https://doi.org/10.1016/j.oceaneng.2019.02.033 (abstract only)
21. OpenFOAM Foundation. OpenFOAM-dev tutorials `incompressibleVoF/DTCHull` and `DTCHullMoving`. https://github.com/OpenFOAM/OpenFOAM-dev/tree/master/tutorials/incompressibleVoF/DTCHull
22. OpenFOAM Foundation (2011). Steady-state VoF, OpenFOAM 2.0.0 release notes. https://openfoam.org/release/2-0-0/steady-state-vof/
23. OpenFOAM Foundation. `verticalDamping` class source (dev). https://cpp.openfoam.org/dev/verticalDamping_8H_source.html
24. Roenby, J., Bredmose, H., Jasak, H. (2016). A computational method for sharp interface advection. Royal Society Open Science 3:160405. https://arxiv.org/pdf/1601.05392v2.pdf
25. Jasak, H., Vukčević, V., Gatin, I., Lalović, I. (2019). CFD validation and grid sensitivity studies of full scale ship self propulsion. International Journal of Naval Architecture and Ocean Engineering 11:33-43. https://doi.org/10.1016/j.ijnaoe.2017.12.004 (metadata only)
26. OpenFOAM issue trackers on decomposition-dependent results. https://develop.openfoam.com/Development/openfoam/-/issues/2470 and https://bugs.openfoam.org/view.php?id=2875 (search summaries only)
