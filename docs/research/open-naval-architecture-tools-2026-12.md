# Open naval architecture tools and digitalmodel gap map (December 2026)

Survey date 2026-12-18. The survey covers open-source and freely usable tools for hydrostatics and stability, resistance and powering, seakeeping and diffraction, mooring, structures, weight and CG control, and file formats. It then maps them against what `digitalmodel` already contains, so that typical consultancy jobs can be done in-house: stability reviews, hydrodynamic comparisons, mooring, weight control and fender design.

**Key findings.**

- **Stability is the biggest gap.** No open tool checks IMO IS Code 2008, SOLAS damage, 46 CFR 170–174 or ABS criteria end to end with published validation. `digitalmodel` already checks the criteria. However, its hydrostatic table and KN (cross-curve) values must be supplied from another program. Heeled hydrostatics computed from the hull geometry is the main blocker, because it frees stability reviews from a licensed stability program.
- **Hydrodynamic comparison is the strongest area.** Capytaine 3.1 (Apache-2.0) has published comparisons against WAMIT, NEMOH, HAMS, AQWA and OrcaWave [N3]. `digitalmodel` already wraps Capytaine, AQWA and OrcaWave. The remaining gap is narrow: a native reader for WAMIT-format output files.
- **Fender design is not blocked.** The in-repo fender and berthing modules are more complete than any open tool found. The only open berthing package located is a small MIT repository last changed in 2022 [N21].
- **Weight control must be built in-house.** No open weight-control (SWBS/SFI) tool was found. The code needed is small and well defined.

Tags: facts were read on the primary page, the GitHub/GitLab API or the PyPI JSON listed under [Sources read](#sources-read). Search-snippet facts are marked *(unverified)* and do not support a ranking.

## 1. Tool survey

Column meanings:
- **Maturity**: P = production use; R = research; A = abandoned or inactive.
- **Python**: N = native package; B = bindings or wrapper; F = file input/output only; – = none.

### 1.1 Hydrostatics and stability

| Tool | Licence | Latest release (date) | Maturity | Validation evidence | Python | Fit |
|---|---|---|---|---|---|---|
| Capytaine hydrostatics [N1][N4] | Apache-2.0 | 3.1.0 (2026-11-30) | P | Exact rigid-body stiffness formulas; no GZ validation | N | Upright hydrostatics only: displacement, centre of buoyancy, BM/GM, stiffness matrix. No GZ or criteria |
| NavalToolbox [N29][N30] | AGPL-3.0-or-later | 0.10.0 (2026-11-21) | R | The project states a GZ error under 3.5 cm on DTMB 5415 with no cited reference | N (Rust + PyO3) | Most complete open GZ engine: STL hull, tanks, free surface, downflooding, wind heel, criteria scripts. No damage module seen. AGPL applies if it is offered as a networked service |
| MeshMagick [N28] | GPL-3.0 | No releases; last push 2025-01-28 | R | None found | N (CLI + module) | Mesh conversion and free-floating equilibrium for a given mass and CoG |
| FreeCAD Ship workbench [N31] | LGPL-2.1 | No releases; last push 2025-07-04 | R | None found | B (FreeCAD) | Hydrostatics, GZ, tanks, load conditions; damage stability is on its roadmap only |
| FREE!ship [N32] | GPL-2.0 | Last update 2016-01-31 | A | None | – | Legacy hull modeller |
| FLARE [N33] | Proprietary, non-commercial | Unknown | R | STAB2021 paper | N | Flooding-risk work; the licence excludes consultancy use |

*Table 1. Open hydrostatics and stability tools.*

Searches of PyPI and GitHub for GZ, damage-stability and criteria packages found only student scripts. Two GitHub repositories created in December 2026 copy the names of commercial hull-design products and point to off-site installers. They were not used and are not linked.

### 1.2 Resistance and powering

| Tool | Licence | Latest release (date) | Maturity | Validation evidence | Python | Fit |
|---|---|---|---|---|---|---|
| Holtrop-Mennen scripts on GitHub | Mixed or none | No releases | R | None | Scripts | No maintained package exists. The in-repo implementation already has reference qualification |
| OpenPlaning [N46] | MIT | 0.4.9 (2026-09-11) | R | Not found | N | Savitsky planing hulls only |
| OpenFOAM (Foundation) [N34] | GPL-3.0 | v14 (2026-07-14) | P | Published, reproducible JBC resistance case at MARINE 2021 [N36] | F | Main open route for resistance CFD; already used in-repo for KCS |
| OpenFOAM (ESI) [N35] | GPL-3.0 *(unverified)* | v2606 | P | One 2016 presentation reports interFoam instability from spurious air velocities [N35] | F | Alternative distribution |
| REEF3D [N37] | GPL-3.0-or-later | 26.12 (2026-12-16) | R | No ship-resistance validation found | – | Waves and coastal flows; tracked separately in #4811 |
| DualSPHysics [N38] | LGPL-2.1 | v6.0 (README) | R | Planing-hull study only *(unverified)* | F | Slamming and green water, not resistance |
| SU2 [N47] | LGPL-2.1 *(unverified)* | 8.6.0 (2026-10-30) | P (aero) | No free-surface ship validation found | B | Not a ship-resistance tool |

*Table 2. Open resistance and powering tools.*

No maintained open package for B-series propellers or full ITTC-78 performance prediction was found. OpenProp needs MATLAB and its site was unreachable *(unverified)*.

### 1.3 Seakeeping and diffraction

| Tool | Licence | Latest release (date) | Maturity | Validation evidence | Python | Fit |
|---|---|---|---|---|---|---|
| Capytaine [N1][N2][N3] | Apache-2.0 from v3 | 3.1.0 (2026-11-30) | P | Documented comparison with WAMIT, NEMOH, HAMS, AQWA and OrcaWave on wave-energy, RoPax and floating-wind bodies, including mean drift [N3] | N | First choice for comparisons. Version 3.1 adds near-field and far-field mean drift, a difference-frequency QTF class, WAMIT .8/.9 export and lid fixes [N2]. The repo pins 3.1.0 (#4927) |
| NEMOH v3 [N6][N7][N8] | GPL-3.0-or-later | v3.0.3 (2026-06-10) | P/R | Kurnia and Ducrozet 2023 compare it with WAMIT, DIODORE and HydroStar [N8] | F | Only open code with a full QTF module [N7]; GPL matters only on redistribution |
| HAMS-MREL [N10] | Apache-2.0 (README; no licence file) | v2.3.4 | R | Multibody validation against WAMIT, Raghavan et al. 2024 [N10] | F | Multibody, irregular-frequency lid, no QTF |
| HAMS / pyHAMS [N9][N11] | Apache-2.0 | pyHAMS 1.3.1 (2025-09-19); HAMS last push 2024-06-03 | R (quiet) | Liu et al. 2018 [N9] | B | Superseded by HAMS-MREL |
| OpenFAST HydroDyn [N12][N13][N14] | Apache-2.0 | OpenFAST v5.0.0 (2026-03-12) | P | OC6 Phase 1 [N14] | F | Time domain; reads WAMIT-format first- and second-order files; does not solve BEM |
| WEC-Sim / BEMIO [N15] | Apache-2.0 | v7.1.0 (2026-06-30) | P (wave energy) | No BEMIO validation cited | – (MATLAB) | BEMIO reads WAMIT, NEMOH, AQWA and Capytaine output but needs MATLAB |
| PDStrip [N16] | MIT (listing) | rev27 (2015-08-02) | A | None found | – | Strip-theory cross-check only |

*Table 3. Open seakeeping and diffraction tools.*

### 1.4 Mooring and fenders

| Tool | Licence | Latest release (date) | Maturity | Validation evidence | Python | Fit |
|---|---|---|---|---|---|---|
| MoorDyn v2 [N17][N18] | BSD-3-Clause | 2.7.2 (2026-10-06) | P | Hall and Goupee 2015 against DeepCwind tank data [N18] | B (C API) | Lumped-mass line dynamics with rigid bodies; coupled to OpenFAST |
| MoorPy [N19][N20] | BSD-3-Clause | 1.3.0 (2026-03-30) | P/R | No validation on its docs; theory paper "in progress" [N20] | N | Quasi-static multi-line systems, equilibrium and stiffness matrices; already a pinned dependency |
| MAP++ (in OpenFAST) [N13] | Apache-2.0 *(unverified)* | Ships with OpenFAST | P (legacy) | *(unverified)* | B | MoorPy covers the same ground more simply |
| vesselberthing [N21] | MIT | No releases; last push 2022-10-09 | R | Tests, no benchmarks | N | Berthing energy per UFC 4-152-01 and PIANC 2002. No open PIANC WG145 implementation was found |

*Table 4. Open mooring and fender tools.*

### 1.5 Structural

| Tool | Licence | Latest release (date) | Maturity | Validation evidence | Python | Fit |
|---|---|---|---|---|---|---|
| Code_Aster [N23][N24] | GPL-3.0-only | 17.6.0 stable (2026-12-11) | P | About 4,600 verification tests [N24] | B (command files) | Strongest V&V base; steep learning curve |
| CalculiX [N22] | GPL-2.0-or-later | 2.24 | P | Example and test decks | F | Already chained in-repo |
| Pynite [N25] | MIT | 3.3.0 (2026-12-12) | P (small frames) | CI against textbook problems; pushover checked against McGuire, Gallagher and Ziemian | N | Best fit for 3-D frames, P-delta and plates |
| OpenSees / OpenSeesPy [N26] | Custom University of California licence (not OSI) | 3.8.0 (2026-02-18) | P/R | Large literature *(unverified)* | N | Nonlinear and pushover work for internal use only; the licence terms must be read before any commercial use or redistribution |
| sectionproperties [N27] | MIT | 3.10.2 (2026-01-24) | P | Examples checked against Pilkey and Peery | N | Section properties for frames and weight items |
| FEniCSx [N49] | LGPL-3.0 | 0.12.0 (2026-12-11) | R | Not a structural V&V suite | N | General framework with no beam or code-check layer |
| anaStruct [N50] | LGPL-3.0 (GitHub) / GPL-3.0-or-later (PyPI), conflicting | 1.7.1 (2026-10-31) | P (2-D) | Unit tests *(unverified)* | N | 2-D frames only |

*Table 5. Open structural tools.*

No open Python library for API RP 2A, ISO 19902 or AISC 360 member checks was found. The in-repo API RP 2A-WSD tubular checks are the nearest equivalent.

### 1.6 Weight and CG control

No open weight-control, SWBS/ESWBS/SFI grouping or lightship-estimation tool was found. Partial options are the FreeCAD Ship weights and load conditions [N31] and the NavalToolbox loading-condition objects [N29].

### 1.7 File formats

| Format | Open route | Licence | Status |
|---|---|---|---|
| GHS .gf/.gft | None open. Rhino (commercial) imports and exports it with hull and tank data [N39] | – | No open parser on GitHub or PyPI |
| Maxsurf .msd | None open. One MIT project drives an installed Maxsurf over COM and still needs a licence [N45] | – | No open parser |
| Rhino .3dm | rhino3dm 9.2.0 [N40] over openNURBS [N41] | MIT / permissive | Read and write without Rhino. The repo pins `<9.0.0` |
| IGES / STEP | OCP 8.0.1.2 / CadQuery [N43]; pythonocc-core 8.0.1.2 [N42]; FreeCAD 26.3 [N48]; gmsh 5.0.0 [N44] | Apache-2.0; LGPL-3.0; LGPL-2.1; GPL-2.0-or-later with exception (PyPI metadata conflicts) | Mature. The repo pins `cadquery-ocp<8.0` |
| Panel meshes (GDF, NEMOH, HAMS .pnl, HydroStar .hst) | Capytaine readers [N5]; meshio 5.3.5 [N51]; MeshMagick [N28] | Apache-2.0; MIT; GPL-3.0 | Mature; meshio has had no release since 2024-01-31 |

*Table 6. File-format routes.*

## 2. What digitalmodel already has

The map comes from reading `src/digitalmodel` and `docs/` at `ffbfc5968`.

| Job type | In-repo capability | Main limit |
|---|---|---|
| Stability review | `naval_architecture/vessel_stability_screening.py` checks a loading condition with free-surface correction, trim, GZ from KN, IMO IS 2008 Part A 2.2, the 46 CFR 170.170 weather GM formula, 46 CFR 173 crane heel and a max-KG table. `damage_stability_screening.py` checks added-weight flooding against 46 CFR 174 and MODU survival criteria. `inclining_experiment.py` reduces ASTM F1321 tests. `tank_gauging/` handles soundings from supplied calibration tables | The `HydrostaticTable` (draft, displacement, KM, LCB, LCF, MCT, TPC) and KN values must be supplied. `mesh_hydrostatics.py` and `trim_hydrostatics.py` work upright only: they give no heel, KM, MCT or TPC. The IMO Part A 2.3 weather criterion is excluded (`compliance.py`). There is no geometric compartment flooding, no probabilistic SOLAS damage stability and no tank tables generated from geometry. `solvers/ghs/` stages run files, but live runs are disabled (`runner.py`) |
| Hydrodynamic comparison | `hydrodynamics/diffraction/` (AQWA and OrcaWave backends, gmsh meshing, GDF/DAT/MSH checks, multi-solver comparator, cross-solver acceptance), `hydrodynamics/capytaine/` (solver, lid, RAO, benchmarks), `orcawave/` (mean drift, Newman, full-QTF slow drift), `bemrosetta/` (AQWA parsers) | Native WAMIT .1/.3/.4/.hst/.8/.9 reader and writer in `diffraction/wamit_files.py` (#4927), no OrcFxAPI. Capytaine pinned to 3.1.0 with far- and near-field mean drift (`capytaine/mean_drift.py`); the difference-frequency QTF class is not yet wrapped. HAMS and NEMOH appear only as metadata names |
| Mooring | `subsea/mooring_analysis/` (catenary, DYNMOOR statics, FPSO workflow, OrcaFlex generator, MoorPy single-line adapter), `marine_ops/.../catenary`, OrcaFlex mooring design, fatigue and resilience | Line dynamics need OrcaFlex. The MoorPy adapter solves a single line, not a moored-body system. No MoorDyn wrapper; the DYNMOOR time-domain path is a TODO |
| Weights | `weight_control.py` register (#4928): SWBS/SFI groups, status margins, revision growth, CG and gyradius roll-up, lightship check against an inclining, loading-condition export, CSV/XLSX; `mass_properties.py`, `gyradius.py`; inclining reduction | No parametric lightship estimate before items exist |
| Fender design | `hydrodynamics/fender_design.py` (multi-code energy methods with a source register, Brolsma velocities, abnormal factor, performance curves, sweeps), `berthing_energy.py` (PIANC WG33), `berth_mooring.py`, passing-ship forces, `tug/fendering.py` | Dynamic ship-to-ship fendering only |
| Structural | Hull girder (IACS UR S11, Smith method), panel and grillage buckling, API RP 2A-WSD tubular checks, `lifting_lug/`, CalculiX and MYSTRAN chains | No PyNite or OpenSees chain (#4180); no AISC 360 checks |
| Resistance | Holtrop-Mennen 1984 with reference qualification, ITTC-57, simplified ITTC-78, Prohaska, Wageningen B-series, OpenFOAM KCS case | No full ITTC-78 prediction (wake, thrust deduction, propeller–hull matching). Holtrop defect #2020 is open |
| File formats | Rhino .3dm ingest and trimmed-NURBS tessellation (`hull_ingest.py`, `brep_tessellate.py`), DXF, STL/OBJ, GDF/DAT/MSH meshes | No GHS or Maxsurf reader; STEP/IGES fail explicitly in `cad/reader.py` (#2903) |

*Table 7. In-repo capability by job type.*

## 3. Gaps ranked by value and effort

Value is the share of the listed job types a gap blocks. Effort is a rough size: S is up to 1 week, M is 1 to 3 weeks, L is over 3 weeks. Rank orders by value first, then by effort.

| Rank | Gap | Blocks | Value | Effort | Open route | Issue |
|---|---|---|---|---|---|---|
| 1 | Heeled hydrostatics from hull geometry: KN (cross curves), KM, MCT, TPC and LCF, written as the `HydrostaticTable` and KN table that `vessel_stability_screening` reads | Every independent stability review | High | M | Extend `mesh_clipping` to heel and free trim; NavalToolbox as cross-check only (AGPL) | #4925 |
| 2 | IMO IS 2008 Part A 2.3 severe wind and rolling (weather) criterion | Intact stability reviews of ships under the IS Code | High | S | In-house; criteria text only | #4926 |
| 3 | Native WAMIT-format reader (.1, .3, .4, .hst, .8, .9) and Capytaine 3.1 upgrade | Hydrodynamic comparisons against supplied third-party results without an OrcaFlex licence | High | S | Capytaine 3.1 [N2]; HydroDyn reads the same format [N12] | #4927 |
| 4 | Weight-control register: SWBS/SFI groups, margins, VCG/LCG/TCG roll-up, status, export to a loading condition | Weight and CG control jobs | High | S | None open; in-house | #4928 |
| 5 | Geometric compartment flooding (lost buoyancy) and tank capacity tables from geometry | Damage stability reviews; tank tables | High | M–L (needs rank 1) | In-house on the same clipper; `compartment_flooding.py` and `tank_capacity.py` (#4929) | #4929 |
| 6 | Moored-body system statics and line dynamics without OrcaFlex (MoorPy system, MoorDyn wrapper) | Independent mooring checks | Medium–high | M | MoorPy [N19], MoorDyn [N17] | #174 |
| 7 | STEP/IGES reading in `cad/` via OCP | Client geometry intake | Medium | S–M | OCP [N43] | #2903 |
| 8 | Frame analysis chain plus AISC 360 member checks | Small structural jobs | Medium | M | Pynite [N25], sectionproperties [N27] | #4180 |
| 9 | GHS .gf reader | Reuse of GHS models | Medium | L, format undocumented | Rhino export [N39] | #2089 (run adapter) |
| 10 | Full ITTC-78 powering prediction and Holtrop defect | Powering estimates | Medium | M | In-house | #2020, #1682 |
| 11 | Probabilistic SOLAS II-1 damage stability | Cargo and passenger ship damage reviews | Low for offshore and barge work | L | None open | – |
| 12 | Dynamic ship-to-ship fendering | Ship-to-ship operations | Low | M | In-house on `fender_design` | – |

*Table 8. Gap ranking. Ranks 1–5 had no open issue and were raised as #4925–#4929; ranks 6–10 link existing issues.*

**Order of work.** Rank 1 comes first because ranks 2 and 5 feed from it. Rank 2 is the cheapest to land and needs no geometry. With ranks 1, 2 and 5 in place, a stability review needs only a hull file and a loading condition, and GHS or Maxsurf results become cross-checks instead of inputs. Ranks 3 and 4 are independent and small.

## 4. Adoption notes

- **Licences.** Apache-2.0, MIT and BSD-3-Clause tools (Capytaine, MoorPy, MoorDyn, Pynite, sectionproperties, rhino3dm, OCP) can be pinned as optional dependencies. GPL tools (NEMOH, MeshMagick, Code_Aster, CalculiX, OpenFOAM) should be run as external programs. NavalToolbox (AGPL) should remain an external cross-check. OpenSees terms should be read before any commercial use.
- **Validation.** A tool's own validation does not cover a new hull. Each new capability should carry a known-answer case: a box or Wigley hull for hydrostatics and KN, and a published Capytaine or NEMOH comparison case for hydrodynamic readers.

## Sources read

- [N1] Capytaine repository and release metadata https://github.com/capytaine/capytaine
- [N2] Capytaine changelog (3.0 and 3.1) https://capytaine.org/stable/changelog.html
- [N3] Capytaine validation page https://capytaine.org/stable/validation.html
- [N4] Capytaine hydrostatics manual https://capytaine.org/stable/user_manual/hydrostatics.html
- [N5] Capytaine mesh manual https://capytaine.org/stable/user_manual/mesh.html
- [N6] NEMOH v3 repository https://gitlab.com/lheea/Nemoh
- [N7] NEMOH v3 documentation https://lheea.gitlab.io/Nemoh/
- [N8] Kurnia and Ducrozet 2023, NEMOH v3 (Computer Physics Communications 292:108885) https://zenodo.org/records/10362436
- [N9] HAMS repository https://github.com/YingyiLiu/HAMS
- [N10] HAMS-MREL repository https://github.com/Marine-Renewable-Energies-Lab/HAMS-MREL
- [N11] pyHAMS repository https://github.com/NLRWindSystems/pyHAMS
- [N12] OpenFAST HydroDyn user guide https://openfast.readthedocs.io/en/main/source/user/hydrodyn/index.html
- [N13] OpenFAST repository https://github.com/OpenFAST/openfast
- [N14] OC6 Phase 1 record (Robertson et al. 2020) https://www.osti.gov/biblio/1670151
- [N15] WEC-Sim repository https://github.com/WEC-Sim/WEC-Sim
- [N16] PDStrip project page https://sourceforge.net/projects/pdstrip/
- [N17] MoorDyn repository https://github.com/FloatingArrayDesign/MoorDyn
- [N18] MoorDyn references https://moordyn.readthedocs.io/en/latest/references.html
- [N19] MoorPy repository https://github.com/NatLabRockies/MoorPy
- [N20] MoorPy documentation https://moorpy.readthedocs.io/en/latest/
- [N21] vesselberthing repository https://github.com/ajfortie/vesselberthing
- [N22] CalculiX home page http://www.calculix.de/
- [N23] Code_Aster source repository https://gitlab.com/codeaster/src
- [N24] Code_Aster home page https://www.code-aster.org/
- [N25] Pynite repository https://github.com/JWock82/Pynite
- [N26] OpenSees repository and licence https://github.com/OpenSees/OpenSees
- [N27] sectionproperties repository https://github.com/robbievanleeuwen/section-properties
- [N28] MeshMagick repository https://github.com/LHEEA/meshmagick
- [N29] NavalToolbox repository https://github.com/NavalToolbox/navaltoolbox-lib
- [N30] NavalToolbox documentation https://navaltoolbox.github.io/navaltoolbox-lib/
- [N31] FreeCAD Ship workbench https://github.com/FreeCAD/freecad.ship
- [N32] FREE!ship project page https://sourceforge.net/projects/freeship/
- [N33] FLARE paper (STAB2021) https://strathprints.strath.ac.uk/84492/
- [N34] OpenFOAM Foundation download page https://openfoam.org/download/
- [N35] Jasak 2016 presentation https://www.ispras.ru/conf/2016/pdf/Jasak.pdf
- [N36] MARINE 2021 JBC resistance paper https://journals.ed.ac.uk/MARINE2021/article/download/6825/9022
- [N37] REEF3D repository https://github.com/REEF3D/REEF3D
- [N38] DualSPHysics repository https://github.com/DualSPHysics/DualSPHysics
- [N39] Rhino GHS geometry import and export help https://docs.mcneel.com/rhino/8/help/en-us/fileio/ghs_geometry_gf_gft_import_export.htm
- [N40] rhino3dm on PyPI https://pypi.org/project/rhino3dm/
- [N41] openNURBS repository https://github.com/mcneel/opennurbs
- [N42] pythonocc-core repository https://github.com/tpaviot/pythonocc-core
- [N43] OCP repository https://github.com/CadQuery/OCP
- [N44] gmsh home page https://gmsh.info/
- [N45] maxsurf-mcp repository https://github.com/ishakkicelik/maxsurf-mcp
- [N46] OpenPlaning repository https://github.com/elcf/python-openplaning
- [N47] SU2 repository https://github.com/su2code/SU2
- [N48] FreeCAD repository https://github.com/FreeCAD/FreeCAD
- [N49] FEniCSx dolfinx repository https://github.com/FEniCS/dolfinx
- [N50] anaStruct repository https://github.com/anastruct/anaStruct
- [N51] meshio repository https://github.com/nschloe/meshio
