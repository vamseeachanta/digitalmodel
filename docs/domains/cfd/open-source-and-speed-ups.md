# Calm-water resistance CFD: open-source cases, speed-ups and libraries

**Answer.**

1. **The open-source benchmark to reuse is the OpenFOAM `DTCHull` tutorial.** It ships with every OpenFOAM release. In ESI v2606 it is already a steady free-surface case with local time stepping (LTS) on a half domain, and the Duisburg Test Case has published tank data at the tutorial speed: C_T = 3.670 × 10⁻³ at Fn 0.218 [1][2][3]. No public, validated KCS, KVLCC2 or JBC OpenFOAM case set was found. Those hulls are built from the tutorial with the workshop geometry and data [4][5].
2. **Two speed-ups are proven and should be standard:**
   - LTS steady free surface on a half domain, at 1 to 4 M cells. It is 6 to 27 times faster than transient time stepping on KCS [6].
   - The double-body CFD form factor. Nine organisations scattered by only 1.5 to 2.5 % on (1+k), with no dependence on cell count [7].
3. **Fixed-attitude, wall-function OpenFOAM set-ups read low by 4 to 10 %** against tank C_T on DTC and KCS. The deficit is mostly friction, and published pipelines say they are fit for ranking hulls, not for absolute resistance [2][3]. A careful set-up gets within about 2 %: free attitude, a damping zone and a systematic grid family (see [practice](ship-resistance-cfd-practice.md), Table 2).
4. **Machine-learning surrogates are, for this purpose, hype.** None of the ship surrogates found is validated against tank resistance. The best published use is ranking candidate hulls before CFD [3][8][9].
5. **Call libraries; do not write them.**
   - foamlib (dictionary and case I/O) and fluidfoam (field reading) are maintained and GPL-3.0 [10][11].
   - pyvista reads the VTK snapshots [12].
   - No Holtrop-Mennen package exists on PyPI. The one in this repository (`naval_architecture/holtrop_mennen.py`) should be checked once against the published worked example and kept.

Companion pages: [current practice](ship-resistance-cfd-practice.md) (procedures, uncertainty, benchmark data), [CFD programme](cfd-programme-2026-12.md) (tools, machines and run plan for all case types), [rerun rules](rerun-rules.md) and the [road map](roadmaps/ship-resistance-cfd.md). All sources were accessed on 2026-12-16 unless stated. *Not verified* means the figure was not read in a primary source.

## 1. Open-source cases that can be reused

| Case | Licence | Last activity | What it validates | Verdict |
|---|---|---|---|---|
| ESI OpenFOAM `multiphase/interFoam/RAS/DTCHull` (v2606) | GPL-3.0 | ships with v2606 (June 2026) | DTC at 1:59.407, V = 1.668 m/s, Fn 0.218. interFoam, k-ω SST, rough wall function, LTS (`localEuler`, maxCo 10), half domain, 4 000 iterations. No accuracy statement is published with it | **Reuse** as the first benchmark |
| ESI `DTCHullMoving` | GPL-3.0 | as above | the same hull with rigid-body sinkage and trim, transient (maxCo 25, 35 s) | Reuse for the free-attitude check |
| OpenFOAM Foundation `incompressibleVoF/DTCHull`, `DTCHullMoving`, `DTCHullWave` [1] | GPL-3.0 | last commit to the path 2026-12-13 | same hull and mesh, `foamRun`; Foundation releases also ship the `verticalDamping` model | Reference; installing it is a software decision |
| Tokyo 2015 KCS Case 2.1 [4] | workshop data, no licence stated | site live | KCS, L_pp 7.2786 m, Fn 0.108 to 0.282, free sinkage and trim, tank C_T table | Reference data (cite, do not redistribute) |
| SIMMAN 2014 ship data [5] | not stated | site live | KCS and KVLCC2 geometry | Reference geometry |
| FOI JBC case, Figshare (Liefvendahl et al. 2021) [13] | CC BY 4.0 | 2021 | JBC transient OpenFOAM, 9.56 M cells, about 80 000 core-hours, C_T 11 % above tank | Reference only; a lesson in what not to pay for |
| SiggyF/openfoam-ships [14] | GPL-3.0 | 2026-02-01 | ESI v2506 Docker and Snakemake wrapper; DTC coarsened to 189 k cells, Wigley; no tank comparison | Reference for the container pattern only |
| GitHub search for KCS, KVLCC2 or JBC `snappyHexMeshDict` | | 2026-12-16 | no validated case found | none to reuse |

Table 1. Open-source resistance cases.

**The DTC tank target.**

- Model particulars [15]: L_pp 5.976 m, B 0.859 m, T 0.244 m, wetted surface S = 6.243 m², C_B 0.661.
- Tank C_T at Fn 0.218 is 3.670 × 10⁻³. These are SVA Potsdam tests in el Moctar et al. 2012, tabulated in [3]. The primary paper's table was not read (paywalled).
- R_T = ½ ρ V² S C_T = ½ × 998.8 × 1.668² × 6.243 × 3.670 × 10⁻³ = **31.8 N for the whole model, 15.9 N for the half model** (arithmetic for this page).
- Re = 9.14 × 10⁶ and the ITTC-57 C_F is 3.047 × 10⁻³.
- The tank model was free to sink and trim. The tutorial hull is fixed, which [3] puts at about 1 % of R_T.

**Published OpenFOAM results on this condition.**

| Source | Set-up | C_T at Fn 0.218 | Error |
|---|---|---|---|
| Keramati et al. 2026 [3] | ESI v2412 interFoam, SST wall functions at y+ about 56, 9.92 M cells, half domain, fixed attitude | 3.394 × 10⁻³ | -7.5 % (-4.1 to -7.5 % over Fn 0.174 to 0.218; viscous part not grid-convergent, no GCI) |
| Kınacı et al. 2018 [15] | OpenFOAM interFoam, fixed hull | 3.296 × 10⁻³ | about -10 % (authors place the deficit in friction) |

Table 2. Published OpenFOAM DTC results against tank data.

## 2. Speed-ups: what is proven and what is not

| Method | Verdict | Evidence | Ref |
|---|---|---|---|
| LTS (pseudo-time) steady free surface | **Proven for calm-water C_T** when the flow is steady | KCS on 15 cores: 6.4 times faster than transient on a structured mesh, 27 times on a snappy-type mesh; force settled in about 3 000 iterations. It cannot resolve unsteady stern flow, a breaking bow wave or a propeller, and it "knowingly violates conservation" of transients [6][16] | [6][16] |
| Half domain with a centreplane symmetry | **Proven** | standard in workshop submissions and the tutorials; halves the cells in calm water | [2][3] |
| One mesh per speed sweep, sized at the highest Fn | **Proven, with a limit** | used by [3]; lower speeds then run with fewer cells per wavelength, so check the 40-cell rule at the lowest speed | [3] |
| Coarse-to-fine mapping (`mapFields`), grid sequencing | **Partly**: common practice, not quantified | it shortens the start-up transient; no published accuracy study found | *not verified* |
| Wall functions at model scale, y+ 30 to 100 | **Partly** | -4 to -9 % C_T on KCS and DTC with the viscous part not grid-convergent [3]; ITTC warns wall functions are unreliable at the stern [17] | [3][17] |
| Full-scale CFD with wall functions | **Partly** | Lloyd's Register 2016 full-scale workshop: mean power error 13 %, 3 of 27 participants within 3 % at all speeds [18]; model scale plus a CFD form factor scatters less [7] | [7][18] |
| Double-body CFD form factor + ITTC-57 | **Proven** | nine organisations, seven codes: standard deviation 1.5 to 2.5 % of (1+k), no dependence on cell count (1 to 62 M); improves full-scale predictions [7][19] | [7][19] |
| Potential-flow wave resistance (Michell, Dawson, Rankine panel) | **Partly** | efficient, weak on full forms; no container-ship error figures found; not for absolute resistance on its own [20] | [20] |
| Holtrop-Mennen as a gate | **Proven as a gate**, not as an answer | the authors state accuracy is "insufficient for some classes of ships" [21]; a scatter of about 6 % SD is often quoted (*not verified*) | [21] |
| ML or generative surrogates (Ship-D, APPv2, diffusion design) | **Hype for absolute C_T** | ranking only; no tank validation; [3] found CFD caught a 45 to 50 % penalty that the screen missed | [3][8][9] |
| Commercial "physics AI" (PhysicsNeMo, PhysicsX, Neural Concept) | **Hype for ship resistance** | published cases are automotive and aerospace; no marine resistance case found | [22] |

Table 3. Speed-ups for calm-water resistance CFD.

**Cost of the honest route.**

- Workshop grids are 2 to 10 M cells [23].
- Pseudo-steady KCS on 4 cores (Naval Hydro, foam-extend; vendor slides, no tank comparison shown) [24]:

  | Cells | Wall time |
  |---|---|
  | 0.6 M | 19 min |
  | 1.6 M | 50 min |
  | 4.6 M | 7.7 h |

- A transient JBC at 9.56 M cells cost about 80 000 core-hours and still read 11 % high [13]. Pseudo-steady runs on 2 to 6 M cells are what make a three-grid study affordable in days.

## 3. Other open solvers

| Solver | Licence and activity | Use for calm-water resistance |
|---|---|---|
| foam-extend Naval Hydro pack | distributed to support-contract customers [25] | not open; skip |
| REEF3D [26] | GPL-3.0, release 26.12 on 2026-12-16 | coastal and wave modules; no ship-resistance validation found; skip |
| SU2 [27] | LGPL-2.1, v8.6.0 on 2026-10-30 | no VoF free surface in the main line (*not verified*); skip |
| DualSPHysics [28] | LGPL-2.1, active | SPH, not suited to steady displacement-hull resistance; skip |
| Capytaine [29] | Apache-2.0, v3.1.0 on 2026-11-30 | linear frequency-domain BEM. `forward_speed` corrects radiation and diffraction only. **It has no steady wave-resistance solver.** Skip for this purpose |
| Michell-integral codes (Michlet; a Python DTMB 5415 implementation) [30] | freeware closed source; or no licence | reference only; a Michell cross-check would be written here from the published integral |

Table 4. Other open solvers.

## 4. Libraries to call

| Library | Licence | Latest release | Use |
|---|---|---|---|
| foamlib [10] | GPL-3.0 | 1.10.7, 2026-12-01 | read and write dictionaries, run cases from Python; replaces hand-written dictionary edits |
| fluidfoam [11] | GPL-3.0+ | 0.3.1, 2026-10-10 | read fields and meshes into NumPy |
| pyvista [12] | MIT | 0.49.3, 2026-11-24 | read the VTK snapshots (free-surface iso-surface, hull pressure) and render figures |
| ParaView `pvpython` [31] | BSD-3 | 6.2.1 | scripted figures where ParaView is installed |
| PyFoam [32] | GPL | 2026.6, 2026-06-30 | reference; heavier and older |
| Ofpp | MIT | 0.12, 2023-08-24 | stale; skip |
| PyResis and GitHub Holtrop-Mennen scripts | MIT, GPL or none | 2018 to 2026 | method not stated, or no licence, or no validation; keep the implementation in this repository |

Table 5. Pre- and post-processing libraries.

Note on licences: calling a GPL library from an internal script is fine. Copying its code into this MIT-licensed repository is not.

## References

All accessed 2026-12-16.

1. OpenFOAM Foundation. OpenFOAM-dev tutorials `incompressibleVoF/DTCHull`. https://github.com/OpenFOAM/OpenFOAM-dev/tree/master/tutorials/incompressibleVoF/DTCHull
2. OpenCFD (ESI). OpenFOAM v2606 tutorial `multiphase/interFoam/RAS/DTCHull` and its README citing el Moctar, O., Shigunov, V., Zorn, T. (2012). Duisburg Test Case: post-Panamax container ship for benchmarking. Ship Technology Research 59(3):50-64. https://doi.org/10.1179/str.2012.59.3.004 (tutorial read locally; paper not read)
3. Keramati, A. et al. (2026). Localized generative design of ship hulls with diffusion models and high-fidelity assessment. arXiv:2610.12870, CC BY 4.0. https://arxiv.org/abs/2610.12870
4. NMRI (2015). Tokyo 2015 Workshop, KCS Case 2.1. https://t2015.nmri.go.jp/Instructions_KCS/Case_2.1/Case_2-1.html
5. SIMMAN 2014 ship data. https://simman2014.dk/ship-data/
6. Lee, Paik, Park (2017). Journal of the Society of Naval Architects of Korea 54(2):83-89 (LTS against transient on KCS in OpenFOAM). https://koreascience.kr/article/JAKO201715147251778.pdf
7. Korkmaz, K. B. et al. (2021). CFD based form factor determination method. Ocean Engineering 220:108451. https://research.chalmers.se/publication/521721/file/521721_Fulltext.pdf
8. Bagazinski, N., Ahmed, F. (2023). Ship-D: ship hull dataset for design optimization using machine learning. arXiv:2305.08279. https://arxiv.org/abs/2305.08279
9. Han et al. (2026). APPv2. arXiv:2612.11789. https://arxiv.org/abs/2612.11789
10. foamlib. https://github.com/gerlero/foamlib
11. fluidfoam. https://github.com/fluiddyn/fluidfoam
12. pyvista. https://github.com/pyvista/pyvista
13. Liefvendahl, M., Sjökvist, L., Winroth, M. (2021). MARINE 2021 (JBC in OpenFOAM, shared case on Figshare). https://journals.ed.ac.uk/MARINE2021/article/download/6825/9022
14. SiggyF/openfoam-ships. https://github.com/SiggyF/openfoam-ships
15. Kınacı, O. K. et al. (2018). Brodogradnja 69(4), Table 12. https://doi.org/10.21278/brod69403 ; https://hrcak.srce.hr/file/304387
16. Greenshields, C. (2011). Steady-state VoF, OpenFOAM 2.0.0 release notes. https://openfoam.org/release/2-0-0/steady-state-vof/
17. ITTC (2024). Practical Guidelines for Ship CFD Applications, 7.5-03-02-03. http://www.ittc.info/media/11958/75-03-02-03.pdf
18. Orych, M., Werner, S., Larsson, L. (2021). Re-analysis of the Lloyd's Register 2016 full-scale workshop. https://research.chalmers.se/publication/525892/file/525892_Fulltext.pdf
19. Korkmaz, K. B., Werner, S., Bensow, R. (2021). Journal of Marine Science and Engineering 9(1):75. https://research.chalmers.se/publication/522281/file/522281_Fulltext.pdf
20. National Academies Press, Naval Hydrodynamics proceedings, chapter on Dawson and RAPID methods. https://www.nap.edu/read/9223/chapter/5
21. Holtrop, J., Mennen, G. G. J. (1982); Holtrop, J. (1984). An approximate power prediction method; A statistical re-analysis. Copy read: https://moodle2.units.it/pluginfile.php/493107/mod_resource/content/0/Holtrop%20calcolo%20statistico%20resistenza.pdf
22. NVIDIA (2025). https://blogs.nvidia.com/blog/ai-physics-aerospace-automotive-design-engineering ; PhysicsX (2026). https://www.physicsx.ai/newsroom/physicsx-announces-advancement-to-open-standards-for-physics-ai-powered-by-nvidia
23. Zou, L., Larsson, L. (2014). Gothenburg 2010 verification and validation. https://research.chalmers.se/en/publication/552442
24. Jasak, H. (2016). ISPRAS Open, Naval Hydro pack slides. https://www.ispras.ru/conf/2016/pdf/Jasak.pdf
25. CFD Online (2017). Naval hydrodynamics pack announcement. https://www.cfd-online.com/Forums/openfoam-news-announcements-other/170183-cfd-naval-hydrodynamics-off-shore-wave-modelling-openfoam.html
26. REEF3D. https://github.com/REEF3D/REEF3D
27. SU2. https://github.com/su2code/SU2
28. DualSPHysics. https://github.com/DualSPHysics/DualSPHysics
29. Capytaine, problem set-up (forward speed). https://capytaine.org/stable/user_manual/problem_setup.html ; https://github.com/capytaine/capytaine
30. shaner06/Michell-Method-for-DTMB-5415-Hull-Types. https://github.com/shaner06/Michell-Method-for-DTMB-5415-Hull-Types
31. ParaView. https://github.com/Kitware/ParaView
32. PyFoam. http://openfoamwiki.net/index.php/Contrib/PyFoam
