# Open-source landscape: FEA and structural

Scout batch c134, 22 Dec 2026. Scope: plates and shells, nozzle and local
stress checks (mesh convergence, stress linearization, nozzle utilisation
curves), beam frames and tubular joints.

## Answer

1. **ADD PyNite (MIT) as an optional frame and plate cross-check.** The pilot
   reproduces the in-house portal frame and three-span beam examples to a
   relative difference of 1.0e-5 or less, and its MITC4 plate gives the
   simply supported square plate centre deflection within 0.13 % of the
   0.00406 Navier coefficient. It adds 3D frames, inclined members, P-delta
   and plates, which `structural/fe/model_builder.py` refuses (+x members
   only). It does not replace the closed forms in `beam_cases.py`, which are
   about 100 times faster and carry the sourced coefficients. Existing issue
   #4180 already tracks a `solvers/pynite/` chain.
2. **ADD scikit-fem (BSD-3-Clause) as an independent check of stress
   linearization.** No open-source tool linearizes stresses along a
   classification line outside a commercial pre-processor, so
   `solvers/calculix/stress_linearization.py` stays. A pure-Python
   axisymmetric solve with a closed-form comparator (Lamé thick cylinder)
   would give that module a second solver that is not CalculiX.
3. **Hold Gmsh below 5.0 in the `slope-seepage` extra.** The PyPI wheel for
   Gmsh 5.0.0 (18 Dec 2026) declares AGPL-3.0-or-later because it bundles
   AGPL contrib modules. Gmsh 4.15.1 declares GPL-2.0-or-later. The
   `solvers` extra caps Gmsh below 5 and the `cfd` extra pins 4.15.1, but
   `slope-seepage` asks for `gmsh>=4.15`, so a fresh install now resolves to
   the AGPL wheel. The fix is a cap; it does not need a new issue.

No candidate qualifies for ADOPT (replace ours). CalculiX remains the solver
for shells, solids and nozzle ladders. The repo's linearization, nozzle
utilisation curves and tubular joint checks (API RP 2A-WSD and Efthymiou
SCFs) have no maintained open-source equivalent; that finding is the reason
to keep them.

## 1. What the repo does today

- `solvers/calculix/`: INP writer, beam connectivity and B32 checks, `.dat`
  and `.frd` result parser, `fem_chain.py`, `nozzle.py` and
  `stress_linearization.py` (membrane, bending and peak along straight
  stress classification lines). About 25 test files in `tests/solvers/calculix/`.
- `solvers/mystran/`: BDF writer, chain and parser for a second Nastran-format
  solver.
- `fea/mesh_machine/`: Gmsh-meshed plate, plate-with-hole, nozzle and
  tension-patch components, mesh ladders and a convergence assessment,
  square-plate benchmarks against Navier and clamped coefficients, nozzle
  pressure studies and nozzle utilisation curves.
- `examples/calculix/`: nozzle on a vessel, nozzle corner, nozzle fatigue,
  nozzle curves and figures, shell patch; `examples/fea/nozzle_pilot.py`.
- `structural/structural_analysis/`: closed-form beam cases, continuous beams
  (three-moment equation), pinned portal frames, plate and grillage buckling,
  connection SCFs (DNV-RP-C203 including Efthymiou).
- `structural/beam_on_supports.py` and `structural/fe/`: a numpy 2-node
  Euler-Bernoulli beam model; the workflow builder accepts only members along +x.
- `structural/jacket_topside/joint_checks.py`: tubular joint strength to
  API RP 2A-WSD section 4.3.
- `structural/plate_capacity/`: elastic bending and buckling of plates.
- Library use already in place: Gmsh (meshing), meshio (mesh conversion),
  sectionproperties (section properties).

## 2. Candidates

Data checked on 22 Dec 2026 from PyPI JSON, project repositories and their
licence files. Commit counts cover 22 Jun to 22 Dec 2026, from shallow
clones, and include merges. "n.v." means not verified in this pass.

| Package | URL | Licence (SPDX) | Maintainer | Latest release | Commits 6 mo | Stars | API / install | Validation evidence | How it would plug in | Replaces or adds |
|---|---|---|---|---|---:|---:|---|---|---|---|
| CalculiX ccx | github.com/Dhondtguido/CalculiX | GPL-2.0-only | G. Dhondt | 2.24, Nov 2026 | ~74 | ~270 | C/Fortran executable | 645 `.inp` test decks | already a subprocess | in use |
| Code_Aster | gitlab.com/codeaster/src | GPL-3.0-or-later | EDF | 18.2.1, Dec 2026 | ~970 | n.v. | Python command files, no PyPI | ~4,350 `astest` verification cases | subprocess, container | second shell/solid solver for nozzles; crack J (#2178) |
| FEniCSx dolfinx | github.com/FEniCS/dolfinx | LGPL-3.0-or-later | FEniCS Project | 0.12.0, Dec 2026 | ~400 | ~1.3k | Python/C++, conda or Docker only | unit and demo tests, papers | optional adapter (conda) | custom PDE formulations |
| scikit-fem | github.com/kinnala/scikit-fem | BSD-3-Clause | T. Gustafsson | 12.0.2, Jun 2026 | ~65 | ~690 | pure Python, pip | JOSS paper, CI tests | optional adapter | independent axisymmetric/solid check for linearization |
| PyNite (PyNiteFEA) | github.com/JWock82/Pynite | MIT | D. C. Brinck | 3.3.0, Dec 2026 | ~107 | ~810 | pure Python, pip | textbook benchmarks in CI | optional adapter | 3D frames, P-delta, plates; cross-check of beam cases |
| OpenSeesPy | github.com/zhuminjie/OpenSeesPy | LicenseRef-OpenSeesPy (non-commercial redistribution) | M. Zhu | 3.8.0.0, Mar 2026 | ~250 | ~300 | pip wheels | OpenSees literature and examples | internal use only | nonlinear frames, p-y piles |
| OpenSees core | github.com/OpenSees/OpenSees | LicenseRef-OpenSees-UC-Berkeley | UC Berkeley | 3.8.0, Feb 2026 | ~300 | ~880 | C++/Tcl | examples, literature | internal use only | as above |
| anaStruct | github.com/ritchie46/anaStruct | LGPL-3.0 (repo) vs GPL-3.0-or-later (PyPI): conflict | R. Vink | 1.7.1, Oct 2026 | ~51 | ~480 | pip, 2D frames | unit tests | none | subset of PyNite |
| sectionproperties | github.com/robbievanleeuwen/section-properties | MIT | R. van Leeuwen | 3.10.2, Jan 2026 | 0 | ~580 | pip | JOSS paper | dependency | in use |
| Elmer FEM | github.com/ElmerCSC/elmerfem | GPL-2.0 / LGPL-2.1 (solver library) | CSC Finland | 26.2.1, Apr 2026 | ~870 | ~1.8k | Fortran, no Python API | ~1,190 test cases | subprocess | multiphysics; no structural gap |
| MOOSE | github.com/idaholab/moose | LGPL-2.1 | Idaho National Laboratory | rolling | ~5,000 | ~2.5k | C++, conda | ~1,460 test specs | subprocess | framework; no structural gap |
| Gmsh | gitlab.onelab.info/gmsh/gmsh | GPL-2.0-or-later (4.15.1); AGPL-3.0-or-later (5.0.0 wheel) | C. Geuzaine, J.-F. Remacle | 5.0.0, Dec 2026 | n.v. | n.v. | pip, Python API | n.v. | dependency | in use; cap below 5 |
| Netgen / NGSolve | github.com/NGSolve/ngsolve | LGPL-2.1-only | TU Wien | 6.2.2608, Oct 2026 | ~1,100 | ~600 | pip wheels | tutorials, papers | optional adapter | shell (HHJ/TDNNS) formulations, mesher |
| meshio | github.com/nschloe/meshio | MIT | N. Schlömer | 5.3.5, Jan 2024 | 0 | ~2.4k | pip | round-trip tests | dependency | in use; stalled upstream |
| pygmsh | github.com/nschloe/pygmsh | GPL-3.0-or-later | N. Schlömer | 7.1.17, Jan 2022 | 0 | ~980 | pip | none found | none | stale |
| Kratos (structural) | github.com/KratosMultiphysics/Kratos | BSD-4-Clause | CIMNE | 10.4.4, Sep 2026 | ~1,700 | ~1.4k | pip wheels | benchmark tests, papers | optional adapter | shells; heavy API |
| FreeCAD FEM | github.com/FreeCAD/FreeCAD | LGPL-2.1 | FreeCAD project | weekly builds | ~2,470 | ~37k | GUI with Python scripting | FEM test suite | none | GUI front end to CalculiX/Elmer |
| ccx2paraview | github.com/calculix/ccx2paraview | GPL-3.0 | I. Mirzov | 3.2.0, Dec 2024 | 1 | ~130 | pip, CLI | none found | subprocess | `.frd` to VTK only |
| pyccx / pycalculix | github.com/drlukeparry/pyccx | BSD-3-Clause / Apache-2.0 | individuals | 2025 / 2019 | 0 | n.v. | pip | none found | none | stale CalculiX wrappers |

Table 1. Candidate packages for the FEA and structural domain.

No maintained open-source package was found that linearizes stresses along a
classification line on general solver output; the one match runs only inside
a commercial pre-processor. No code repository for parametric tubular joint
SCFs (Efthymiou, ISO 19902) was found.

## 3. Scores

Scores are 1 (poor) to 5 (good). Licence: 5 for MIT/BSD/Apache, 4 for LGPL or
MPL dependencies, 3 for GPL used only as a subprocess, 1 for terms that
restrict commercial redistribution or conflict.

| Package | Fit | Maturity | Licence | Validation | Effort (5 = low) | Recommendation |
|---|---:|---:|---:|---:|---:|---|
| PyNite | 5 | 4 | 5 | 3 | 5 | ADD |
| scikit-fem | 3 | 4 | 5 | 3 | 3 | ADD |
| Code_Aster | 4 | 5 | 3 | 5 | 2 | WATCH (#253, #2178) |
| CalculiX | 5 | 4 | 3 | 4 | 5 | keep (in use) |
| NGSolve / Netgen | 3 | 4 | 4 | 3 | 2 | WATCH |
| FEniCSx dolfinx | 3 | 5 | 4 | 4 | 2 | WATCH |
| Kratos | 3 | 4 | 3 | 3 | 2 | WATCH |
| OpenSeesPy | 4 | 5 | 1 | 4 | 4 | SKIP as dependency; owner decision for internal use |
| Gmsh | 5 | 5 | 3 | 3 | 5 | keep, cap below 5.0 |
| sectionproperties | 5 | 4 | 5 | 4 | 5 | keep (in use) |
| meshio | 4 | 3 | 5 | 3 | 5 | keep, WATCH upstream |
| anaStruct | 2 | 3 | 1 | 2 | 4 | SKIP |
| Elmer FEM | 2 | 4 | 3 | 4 | 2 | SKIP |
| MOOSE | 1 | 5 | 4 | 5 | 1 | SKIP |
| FreeCAD FEM | 1 | 4 | 4 | 3 | 2 | SKIP |
| pygmsh, ccx2paraview, pyccx, pycalculix | 1 | 1 | 2 | 1 | 4 | SKIP |

Table 2. Scores and recommendations.

## 4. Pilot: PyNite 3.3.0 on two in-house worked examples

Script: `scripts/oss_pilots/pynite_frame_pilot.py`. Test:
`tests/scripts/test_pynite_frame_pilot.py` (skips when PyNite is absent).
The cases are the ones pinned in
`tests/structural/structural_analysis/test_beam_cases.py`: the pinned portal
of Griffel (1970) case 73 and the three-span continuous beam. PyNite members
carry a large area (1e9 with E = 1) so that axial shortening, which the
in-house model omits, does not enter. Units are those of the examples
(consistent force and length).

| Case | Quantity | In-house | PyNite | Relative difference |
|---|---|---:|---:|---:|
| portal | horizontal thrust | 7.2 | 7.2 | 6.0e-07 |
| portal | midspan deflection | 0.0234 | 0.0234002 | 9.8e-06 |
| portal | knee moment | -43.2 | -43.2 | 6.0e-07 |
| portal | midspan moment | 64.8 | 64.8 | 4.0e-07 |
| portal | column sway at z = 3 | -0.0054 | -0.00539998 | 4.6e-06 |
| three-span | support moment M1 | -30.7368 | -30.7368 | 1.2e-16 |
| three-span | support moment M2 | -8.31579 | -8.31579 | 1.5e-15 |
| three-span | reaction R0 | 30.8772 | 30.8772 | 0 |
| three-span | reaction R1 | 43.9254 | 43.9254 | 0 |
| three-span | sum of reactions | 136 | 136 | 0 |

Table 3. Frame results. The portal residual comes from the finite axial area.

| Case | In-house (ms) | PyNite (ms) |
|---|---:|---:|
| portal | 0.02 | 2.82 |
| three-span | 0.06 | 3.11 |

Table 4. Run time, best of five, model build and solve, in this sandbox.

A third case checks PyNite plates against the comparator used by
`plate_capacity.elastic_bending.square_bending`: simply supported square
plate, a = 1000 mm, t = 10.000 mm, E = 200000 MPa, nu = 0.3, q = 0.01 MPa,
centre deflection 0.00406 q a^4 / D = 2.2168 mm.

| Element | Divisions | w PyNite (mm) | Ratio to 2.2168 mm | Solve (ms) |
|---|---:|---:|---:|---:|
| Quad (MITC4) | 8 | 2.2177 | 1.0004 | 107 |
| Quad (MITC4) | 16 | 2.2189 | 1.0010 | 331 |
| Quad (MITC4) | 24 | 2.2196 | 1.0013 | 737 |
| Rect (Kirchhoff) | 8 | 2.2546 | 1.0171 | 57 |
| Rect (Kirchhoff) | 16 | 2.2272 | 1.0047 | 195 |
| Rect (Kirchhoff) | 24 | 2.2221 | 1.0024 | 355 |

Table 5. Square plate centre deflection, PyNite against the Navier coefficient.

The comparator coefficient is rounded (0.00406), and MITC4 includes transverse
shear, so the MITC4 ratio settling slightly above 1 is expected; the
shear-free Rect element converges from above towards 1. This is a
representation check of PyNite against a closed form. It is not a
cross-solver validation of the CalculiX S8R plate ladder; that comparison is
not established because `ccx` is not installed in this sandbox.

No existing engineering number changes. The pilot only adds files.

## 5. Recommendation and risks

- **PyNite, ADD.** First step: promote the pilot to `solvers/pynite/` behind
  an optional extra, as #4180 describes, and add one 3D frame with an
  inclined member that the in-house beam builder refuses, compared with the
  CalculiX B31/B32 beam chain. Risks: single principal maintainer; plates
  only (no curved shells), so it does not cover nozzles; sign conventions
  differ from `beam_cases.py` (PyNite reports sagging `Mz` as negative and
  column local `dy` along global -X) and an adapter has to own that mapping.
- **scikit-fem, ADD.** First step: an axisymmetric thick cylinder under
  internal pressure in scikit-fem, linearized with
  `solvers/calculix/stress_linearization.linearize` and compared with the
  Lamé closed form and the CalculiX result. Risks: the user supplies the weak
  form, so each element formulation needs its own verification in this repo; small maintainer
  team.
- **Gmsh licence.** Cap `slope-seepage` at `gmsh<5`, as the `solvers` extra
  already does, until the licence of the 5.x wheel is reviewed.
  Distributing the 5.0.0 wheel brings AGPL-3.0-or-later terms.
- **OpenSeesPy.** #4180 records "add a chain, second". Its licence permits
  research, education and internal use, and commercial redistribution needs a
  licence from UC Berkeley. It is not OSI open source. It should not become a
  dependency of this MIT package; any internal use needs an owner decision.
- **Code_Aster.** Strongest verification base (about 4,350 cases) and a real
  second shell/solid solver for nozzle ladders, but it is a new install
  outside pip. It stays under #253 and #2178 until an owner decision on the
  container.
- **Kept in-house:** stress linearization, nozzle utilisation curves, mesh
  convergence assessment, API RP 2A-WSD joint strength and Efthymiou SCFs. No
  maintained open-source equivalent was found.

Not verified in this pass: Gmsh activity and stars (project host blocked from
the sandbox), Code_Aster and Netgen stars, and whether any candidate publishes
NAFEMS benchmark results.
