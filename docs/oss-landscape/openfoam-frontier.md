# OpenFOAM cutting edge: open-source landscape and safety capabilities

Scout batch c139, snapshot 22 December 2026. Sources were read on that date through web search, PyPI JSON and the GitHub search API. Items marked *not verified* were not confirmed in a primary source; openfoam.com and foamlib.readthedocs.io could not be opened from the research sandbox.

## Answer

1. **ADD pyGCS (MIT) as an optional, independent cross-check of the three-grid GCI.** The pilot runs it next to `digitalmodel.verification.grid_convergence` inside a convergence guard (mesh and time-step ratio, Courant limit, order-capped GCI, implementation agreement). On the NASA NPARC example and on the four VS-01 cylinder triplets the two implementations agree to 3 × 10⁻¹⁶ relative where the guard admits them. On a manufactured triplet with unequal refinement ratios pyGCS 1.1.1 returns p = 1.765 against the exact 1.700, so the guard reports `NOT_ESTABLISHED`. The cross-check is therefore a safety net, not a replacement: pyGCS is the comparator, the repository code stays the calculator.
2. **ADD SALib (MIT) as an optional sensitivity-screening adapter** for set-up inputs (time step, damping-zone length, turbulence-model constants) on cheap 2-D or coarse cases, ahead of the grid triplet.
3. **WATCH the GPU and release frontier and join through the Marine SIG and the OpenFOAM Workshop.** ESI v2606 ships the first GPU offload (C++ `std::execution`, separate build track, merge planned for v2612; not bit-identical to CPU). Foundation OpenFOAM 14 (July 2026) continues the modular `foamRun` solver. OGL (Ginkgo) and petsc4Foam remain linear-solver plug-ins that need no wrapper change beyond `fvSolution`. None of these is ready to be a production dependency for digitalmodel today.

## 1. What digitalmodel already does

- `src/digitalmodel/solvers/openfoam/` (87 modules) drives OpenFOAM as an external program by subprocess: case building (`case_builder`, `block_mesh`, `domain_builder`, hull cases), the `runner` and detached-run polling, `doctor`, `mpi_placement` and `decomposition_record`.
- Gmsh bridge: `gmsh_bridge.py` and `poly_mesh_contract.py`, tested in `tests/solvers/openfoam/test_gmsh_bridge.py` and `test_runner_prebuilt.py` (102 test files under `tests/solvers/openfoam/`).
- Marine solvers wrapped: interFoam/foamRun free surface, overset (`overInterDyMFoam`), ESI wave models, double-body form factor, sloshing sweeps, wave cut, beach damping, KCS actuator disk.
- Verification already present: three-grid Richardson/GCI (`digitalmodel.verification`, `solvers/openfoam/grid_convergence.py`), Eça–Hoekstra least-squares uncertainty, settled-window and repeat-run uncertainty (`verification_uncertainty.py`), residual and balance monitor (`heat_run_monitor.py`), force-cycle settling (`convergence_audit.py`), near-wall acceptance, ladder mesh gate, phase-volume gate.
- Validation cases: flat plate, cylinder, square cylinder, dam break, Kleefsman, sloshing 2-D, ship resistance, double-body form factor, KCS step 1, JBC reference (`solvers/openfoam/validation/`), and run records in `docs/domains/cfd/runs/` (VS-01 cylinder Re 100, HT-01 to HT-07).
- Documented gap (agent pack, `solvers/openfoam/docs/agent-pack.md`): time-step refinement, a unified residual/mass/force/mesh/y+ gate and an independent check of the GCI path are "issue pending". The pilot below addresses the last item and part of the time-step item.
- Existing scouting: `docs/domains/cfd/open-source-and-speed-ups.md` (cases, LTS, foamlib/fluidfoam) and `docs/domains/cfd/reef3d-26-12-evaluation.md` (REEF3D, issue #4811).

## 2. The frontier

### 2.1 Releases and development branches

| Line | Latest (date) | Licence | Frontier content | Effect on digitalmodel |
|---|---|---|---|---|
| ESI/OpenCFD (Keysight), openfoam.com; source moved to gitlab.com/openfoam on 1 Nov 2025 | v2606 (June 2026); v2512 (22 Dec 2025); v2612 not announced at snapshot | GPL-3.0-or-later | v2606: first GPU offload track, GEKO RANS, pybFoam Python bindings, VTK-HDF output, overset stencil robustness. v2512: expression templates, memory pool, AMI caching, "Research" plug-in repository | Runner already targets ESI; add v2606 to the tested matrix when the GPU track merges |
| OpenFOAM Foundation, openfoam.org; OpenFOAM-dev on GitHub (2,393 stars, pushed 22 Dec 2026) | OpenFOAM 14 (14 Jul 2026, patch 20260724); 13 (Jul 2025) | GPL-3.0 | Modular `foamRun -solver`, units as input, field functions, `functionalFixedValue`, new Lagrangian framework | `foamRun` already handled (22 matches in `src/`) |
| foam-extend (Wikki/community) | 5.0 (20 Sep 2022) | GPL-3.0 | Block-coupled solvers; low activity | SKIP |

Table 1. Release lines.

### 2.2 Candidates scored

Scores 1 (poor) to 5 (good). Licence: 5 = MIT/BSD/Apache/MPL; 4 = LGPL (dependency allowed); 2 = GPL, external program only; 1 = unusable.

| Candidate | URL | SPDX | Activity (latest release; stars; last push) | Language / API | Validation evidence | Plug-in route | Replaces / adds | Fit | Mat. | Lic. | Val. | Effort | Verdict |
|---|---|---|---|---|---|---|---|---:|---:|---:|---:|---:|---|
| pyGCS | github.com/tomrobin-teschner/pyGCS | MIT | 1.1.1 (1 Jul 2022); 15; 24 Oct 2025 | Python, `GCI(...)` | Celik et al. 2008 procedure; reproduces NASA NPARC example (pilot) | Optional cross-check adapter | Adds independent comparator to the GCI path | 4 | 2 | 5 | 3 | 5 | **ADD** |
| SALib | github.com/SALib/SALib | MIT | 1.6.0 (19 Sep 2026); 1,042; 16 Dec 2026 | Python | Published Sobol/Morris test functions | Optional adapter | Adds set-up sensitivity screening | 3 | 5 | 5 | 4 | 4 | **ADD** |
| OpenTURNS | github.com/openturns/openturns | LGPL-3.0-or-later | 1.28 (19 Nov 2026); 364; 22 Dec 2026 | C++/Python | Large reliability test suite | Optional dependency | Adds full UQ / reliability | 3 | 5 | 4 | 4 | 2 | WATCH |
| chaospy | github.com/jonathf/chaospy | MIT | 4.3.21 (29 Aug 2025); 482 | Python | PCE test suite | Optional dependency | Adds polynomial chaos | 2 | 4 | 5 | 3 | 3 | WATCH |
| EasyVVUQ (VECMA) | github.com/UCL-CCS/EasyVVUQ | LGPL-3.0 AND GPL-3.0 | 1.3 (15 Jul 2025); 106 | Python | VECMA campaigns; no OpenFOAM example found | External | Campaign management | 2 | 3 | 2 | 3 | 2 | SKIP |
| Dakota | github.com/snl-dakota/dakota | LGPL-2.1 (*not verified*) | 6.24 (May 2026); 160 | C++, analysis driver | Sandia V&V use | External program | UQ/optimisation driver | 2 | 5 | 4 | 5 | 2 | WATCH |
| foamlib | github.com/gerlero/foamlib | GPL-3.0-only | 1.10.7 (1 Dec 2026); 239; 21 Dec 2026 | Python, FoamFile parser, async runner | Own test suite | External only (GPL) | Would replace dictionary I/O and runner | 4 | 4 | 2 | 3 | 2 | WATCH |
| PyFoam | pypi.org/project/PyFoam | GPL (*version not verified*) | 2026.6 (30 Jun 2026) | Python CLI | Long community use | External CLI | Overlaps residual monitor | 2 | 4 | 2 | 3 | 3 | SKIP |
| fluidfoam | github.com/fluiddyn/fluidfoam | GPL-3.0-or-later | 0.3.1 (10 Oct 2026); 205 | Python readers | Tests | External | Field reading | 2 | 3 | 2 | 3 | 3 | SKIP |
| pybFoam | github.com/HenningScheufler/pybFoam | GPL-3.0-or-later | 0.8.1; 56; 14 Dec 2026 | Python bindings in OpenFOAM | v2606 plug-in listing (*not verified*) | External (in-process GPL) | In-run field access for guards | 3 | 2 | 2 | 2 | 2 | WATCH |
| OGL (Ginkgo) | github.com/hpsim/OGL | not stated on GitHub (*not verified*) | 0.5.3 (Mar 2024); 43; 11 Nov 2026 | C++ library, `fvSolution` | arXiv 2509.16081; gains mainly where pressure solve dominates | OpenFOAM library | GPU linear solver | 2 | 3 | 2 | 3 | 3 | WATCH |
| petsc4Foam | ESI modules/external-solver | GPL-3.0 | Module since v1912 | C++, `solver petsc` | HPC TC papers; arXiv 2209.06105 | OpenFOAM library | GPU/CPU linear solver | 2 | 4 | 2 | 3 | 2 | WATCH |
| AmgX / foam2CSR / amgx4Foam | github.com/NVIDIA/AMGX | BSD-3-Clause (AMGX, *not verified*); foam2csr MIT | AMGX pushed 9 Jul 2026; amgx4Foam dormant since 2023 | C++ | arXiv 2403.07882 | OpenFOAM library | GPU AMG | 1 | 2 | 2 | 3 | 2 | SKIP |
| exaFOAM results / HPC TC benchmarks | cordis.europa.eu/project/id/956416; OHC-1 on GitHub | mixed | Project ended 31 Mar 2024 | Cases | 524,288-core run; grand challenges | Benchmark cases | Performance regression targets | 2 | 4 | 2 | 4 | 3 | WATCH |
| preCICE + pyprecice + openfoam-adapter | github.com/precice/precice | LGPL-3.0 (lib, pyprecice); GPL-3.0 (adapter) | v3.5.0 (Nov 2026); 1,014; adapter v1.4.0 (14 Sep 2026, up to v2606) | C++/Python | preCICE tutorials and test cases | External adapter + optional `pyprecice` | FSI (elastic tank sloshing, flexible risers) | 3 | 5 | 4 | 4 | 1 | WATCH |
| SmartSim / openfoam-smartsim | github.com/CrayLabs/SmartSim | BSD-2-Clause; adapter GPL-3.0-or-later | 0.8.0 (Sep 2024); adapter pushed Sep 2025 | Python + function object | Maric et al. 2024 (arXiv 2402.16196) | External | Online ML coupling | 1 | 2 | 2 | 2 | 1 | SKIP |
| PyTorch in OpenFOAM (of_pytorch_docker, ml-cfd-lecture) | github.com/AndreWeiner | MIT / GPL-3.0 | No releases; pushed Oct–Dec 2026 | C++ libtorch | Course material | Container | In-solver inference | 1 | 2 | 3 | 1 | 2 | SKIP |
| TensorFlowFoam / PythonFOAM | github.com/argonne-lcf | MIT / NOASSERTION | TensorFlowFoam dormant since Feb 2023 | C++ | Papers | External | ML closures | 1 | 1 | 3 | 2 | 1 | SKIP |
| drlfoam | github.com/OFDataCommittee/drlfoam | GPL-3.0 | No release; inactive since May 2025 | Python + OpenFOAM | Cylinder flow control | External | DRL control | 1 | 2 | 2 | 2 | 2 | SKIP |
| flowTorch | github.com/AndreWeiner/flowtorch | GPL-3.0 | git only; 185; 8 Dec 2026 | Python | Examples | External | POD/DMD post-processing | 2 | 3 | 2 | 2 | 3 | WATCH |
| DAFoam | github.com/mdolab/dafoam | GPL-3.0 | v5.2.2 (15 Dec 2026); 376; 22 Dec 2026 | Python/OpenMDAO | Many published hull/wing optimisations | External program | Discrete-adjoint hull optimisation | 3 | 4 | 2 | 4 | 1 | WATCH |
| adjointOptimisationFoam (ESI) | openfoam.com | GPL-3.0 | Ships with v2606 | Solver | ESI tutorials | External solver | Continuous adjoint | 2 | 4 | 2 | 3 | 2 | WATCH |
| pyOptSparse | github.com/mdolab/pyoptsparse | LGPL-3.0 | v2.17.3 (20 Dec 2026); 272 | Python | Test suite | Optional dependency (conda/git) | Optimiser wrapper | 1 | 4 | 4 | 3 | 3 | SKIP |
| ESI waveModels + overset | openfoam.com | GPL-3.0 | In v2606 | Solver dictionaries | ESI tutorials | Already used | — | 5 | 5 | 2 | 3 | 5 | in use |
| Foundation waves library | cfd.direct/openfoam/free-software/waves | GPL-3.0 | OpenFOAM 14 | Solver dictionaries | CFD Direct examples | External solver | v14 wave route | 3 | 4 | 2 | 3 | 3 | WATCH |
| olaFlow | github.com/phicau/olaFlow | GPL-3.0 (*no LICENSE file detected*) | No tags; 98; 20 Aug 2026 | Solver + BCs | Higuera et al. papers | External solver | Active absorption alternative | 2 | 3 | 2 | 4 | 3 | WATCH |
| waves2Foam | github.com/ogoe/waves2Foam (mirror) | not stated (*not verified*) | 55; 18 Dec 2023 | foam-extend/OpenFOAM library | Jacobsen et al. 2012 | External | Relaxation zones | 2 | 2 | 2 | 4 | 2 | SKIP |
| IHFOAM | github.com/IHCantabria/ihFOAM | none listed | Dormant since 2018 | Solver | Papers | — | Superseded by olaFlow / ESI waveModels | 1 | 1 | 1 | 3 | 1 | SKIP |

Table 2. Scored candidates. "Mat." is maturity; "Val." is validation evidence. Stars and push dates are from the GitHub search API; release dates from PyPI or project release pages.

No maintained Python package implementing the Eça–Hoekstra least-squares procedure was found, so `verification_uncertainty.least_squares_uncertainty` has no open-source comparator; its check remains the published ITTC worked examples in `docs/domains/cfd/numerical-uncertainty.md`.

## 3. Pilot: convergence guard with a pyGCS cross-check

Module: `src/digitalmodel/solvers/openfoam/convergence_guard.py` (#5769), called by `grid_convergence.gci_report` (key `guard`); test `tests/solvers/openfoam/test_convergence_guard.py`. pyGCS is used only at version 1.1.1 and only when installed; install it with the optional extra `gci` (`uv sync --extra gci`), which pins it at that version. Script: `scripts/oss_pilots/openfoam_pygcs_crosscheck.py`. Test: `tests/scripts/test_openfoam_pygcs_crosscheck.py` (the pyGCS-dependent tests skip when the package is absent). pyGCS is not a required dependency of digitalmodel. Reproduce with:

```bash
uv venv /tmp/pilot && uv pip install --python /tmp/pilot/bin/python pyGCS==1.1.1 numpy
PYTHONPATH=src /tmp/pilot/bin/python scripts/oss_pilots/openfoam_pygcs_crosscheck.py
```

The guard checks, per triplet: (1) the time-step refinement ratio matches the mesh ratio within 2 % when space and time are refined together; (2) every run's maximum Courant number is at most the stated limit (1.0 for VS-01, its fixed-time-step design value); (3) oscillatory triplets get no order-based GCI; (4) repository GCI and pyGCS agree to 10⁻⁶ relative; (5) the governing GCI is the order-capped one (pyGCS Oberkampf–Roy option: order clipped to [0.5, 2], safety factor 3 when the observed order departs from the formal order by more than 10 %), compared against a target when one is given.

| Case | p, digitalmodel | p, pyGCS | f_ext, digitalmodel | f_ext, pyGCS | GCI fine %, digitalmodel | GCI fine %, pyGCS | Governing GCI % (order-capped, Fs 3) | Max rel. difference | Verdict |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---|
| NASA NPARC example, h = 1, 2, 4 (published p 1.786170, f_ext 0.97130, GCI 0.103083 %) | 1.7862 | 1.7862 | 0.971300 | 0.971300 | 0.1031 | 0.1031 | 0.2474 | 3.1e-16 | PASS |
| Manufactured f = 1 + 0.2 h^1.7, h = 1, 1.5, 3 (exact p 1.7, f_ext 1) | 1.7000 | 1.7646 | 1.000000 | 1.010121 | 20.8333 | 19.7791 | 47.4698 | 6.2e-02 | NOT_ESTABLISHED |
| VS-01 cylinder Re 100, mean Cd | 4.5770 | 4.5770 | 1.349673 | 1.349673 | 0.0103 | 0.0103 | 0.1071 | 1.6e-16 | PASS |
| VS-01, Cl' (rms) | 9.6020 | 9.6020 | 0.237285 | 0.237285 | 0.0007 | 0.0007 | 0.0643 | 1.2e-16 | PASS |
| VS-01, St | 2.4914 | 2.4914 | 0.166308 | 0.166308 | 0.2799 | 0.2799 | 0.9385 | 0.0 | PASS |
| VS-01, Cd half range (oscillatory) | 1.5230 | not applied | 0.009648 | not applied | 1.2080 (diagnostic) | not applied | none | — | NOT_ESTABLISHED |

Table 3. Pilot results, run on 22 December 2026 (Python 3.12, pyGCS 1.1.1). VS-01 inputs: `docs/domains/cfd/runs/vs-01-cylinder-re100/results/results.json`; mesh ratio 1.5 from cell counts, time-step ratios 1.500 and 1.500, maximum Courant number 0.994 (limit 1.0).

| Measure | digitalmodel | pyGCS 1.1.1 |
|---|---:|---:|
| Time per triplet (mean of 2,000 calls, NPARC example) | 5.3 µs | 7.9 µs |
| Whole pilot script, six triplets plus I/O | 0.13 s wall | (included) |
| Unequal refinement ratios | bisection, exact to 1e-9 | fixed point stops when the residual changes sign; p off by 3.8 % on the manufactured case |
| Oscillatory triplets, unequal ratios | Celik s = −1 | sign of a negative ratio mapped to 0 |

Table 4. Run time and behaviour.

Findings:

- On equal-ratio triplets the two implementations are the same equations; agreement to round-off shows the repository GCI is not miscoded, which is the purpose of an independent comparator.
- The order-capped GCI from pyGCS uses Fs 3 where the run record uses Fs 1.25, so it is 3/1.25 = 2.4 times the recorded value: VS-01 St 0.39 % (run record, order capped at 2, Fs 1.25) becomes 0.94 %. The run record states that the coarse grid is outside the asymptotic range for Cd and Cl' (observed orders 4.6 and 9.6); the Oberkampf–Roy option quantifies that statement and is the stricter reading.
- pyGCS 1.1.1 has two defects (stopping test without an absolute value; `sign` of a negative number returns 0). The guard therefore treats pyGCS as comparator only and refuses a result where they disagree.
- The pilot changes no engineering number in the repository; it adds a script and a test.

Issues opened: pyGCS [#5769](https://github.com/vamseeachanta/digitalmodel/issues/5769), SALib [#5770](https://github.com/vamseeachanta/digitalmodel/issues/5770).

SALib matched cases against closed-form Sobol and exact Morris-grid values: [salib-matched-cases.md](salib-matched-cases.md).

## 4. Recommendation and risks

| Rank | Action | Verdict | Risk | Mitigation |
|---|---|---|---|---|
| 1 | Promote the pilot guard into `solvers/openfoam` as `convergence_guard`, with pyGCS as an optional extra (`[verify-oss]`) used only for cross-check | ADD | pyGCS unmaintained since 2022 and has the two defects above | Pin 1.1.1; guard reports disagreement instead of averaging; repository code stays authoritative |
| 2 | Optional SALib adapter for Morris screening of set-up inputs on 2-D/coarse cases | ADD | Screening on coarse cases may not transfer to production grids | Screen only ranking, never absolute values; confirm the top inputs on the grid triplet |
| 3 | Add v2606 (and v2612 when released) and Foundation 14 to the runner test matrix; evaluate the v2606 GPU track and OGL on the DTCHull tutorial | WATCH | GPU results are not bit-identical to CPU | Compare through the same guard (settled window plus GCI) rather than bitwise |
| 4 | foamlib as an external helper for dictionary I/O | WATCH | GPL-3.0-only: may not be imported by this MIT package | Use only from a separate process, or keep the in-house parser |
| 5 | preCICE for elastic-tank sloshing FSI; DAFoam for hull optimisation | WATCH | High effort; GPL adapters | Revisit when a project needs FSI or adjoint optimisation |

Table 5. Recommendations.

## 5. How to join

No contact has been made and no sign-up done; joining is the owner's decision.

| Group | Where beta work is shared | Entry route | What digitalmodel would contribute |
|---|---|---|---|
| ESI OpenFOAM Governance: Marine SIG (chair K. Maki, *not verified as current*) | SIG meetings; gitlab.com/openfoam | Contact the SIG chair through openfoam.com/governance; contribute cases by merge request | Scripted marine verification cases with GCI and settled-window evidence (VS-01 style records, DTCHull, sloshing) |
| ESI Data-Driven Modelling SIG (OFDataCommittee on GitHub) | drlfoam, openfoam-smartsim repositories | Issues and pull requests on its GitHub repositories; SIG meetings via governance page | Uncertainty and convergence-guard tooling for ML training data (a guard result per training run) |
| ESI HPC Technical Committee | HPC benchmark repository; OHC-1 challenge (github.com/OpenFOAM-HPC-Challenge/OHC1) | Submit benchmark results or cases by merge request; contact the committee chair | GPU vs CPU result-equivalence checks through the convergence guard on benchmark cases |
| ESI Numerics and Optimisation Technical Committees | Committee repositories on gitlab.com/openfoam | Contact chair; merge requests | Verification cases (manufactured solutions, order-of-accuracy tests) |
| OpenFOAM Foundation | github.com/OpenFOAM/OpenFOAM-dev issue tracker; Maintenance funding (Silver €5k per year, published on openfoam.org/maintenance) | Bug reports with minimal cases; code needs the Foundation Contributor Agreement; funding by subscription | Minimal reproducing cases for defects found by the guard on v14 |
| OpenFOAM Workshop (OFW21 Guimarães, 29 Jun–3 Jul 2026, held; OFW22 28 Jun–2 Jul 2027, venue *not verified*) | Talks, training sessions, Ship Hydrodynamics SIG session | Submit an abstract or training proposal by the call deadline | Talk: "Automatic convergence guards and numerical uncertainty around OpenFOAM marine runs" |
| preCICE community | github.com/precice; preCICE workshop | Discourse forum, issues, pull requests | Sloshing FSI tutorial case if preCICE is adopted later |
| CFD Online OpenFOAM forums | cfd-online.com/Forums/openfoam | Open registration | Answers and release testing reports |

Table 6. Groups and entry routes. No 2026 ESI/Keysight OpenFOAM Conference was found (*not verified*).

## References

- OpenFOAM v2606 and v2512 release notes, openfoam.com/news/main-news (read through search summaries).
- OpenFOAM 14 release notes, openfoam.org/release/14.
- exaFOAM project, cordis.europa.eu/project/id/956416.
- I. B. Celik et al. (2008), "Procedure for estimation and reporting of uncertainty due to discretization in CFD applications", J. Fluids Eng. 130(7), 078001.
- NASA NPARC, "Examining Spatial (Grid) Convergence", www.grc.nasa.gov/www/wind/valid/tutorial/spatconv.html.
- W. L. Oberkampf and C. J. Roy (2010), *Verification and Validation in Scientific Computing*, Cambridge University Press, Chapter 8.
- G. Olenik et al., OGL, arXiv 2509.16081; amgxCoupled4Foam, arXiv 2403.07882; petsc4Foam, arXiv 2209.06105; Maric et al. 2024, arXiv 2402.16196.

## Update 24 December 2026 (CFD scout, Thursday)

### Answer

1. **ADD pymbar (MIT) as an optional comparator for the standard error of a settled force mean** ([#6821](https://github.com/vamseeachanta/digitalmodel/issues/6821)). `pymbar.timeseries.statistical_inefficiency` is applied to the window chosen by `force_cycle_average.central_value`. On noise-dominated histories it reproduces the exact AR(1) statistical inefficiency within 2.0 %, and its 2-standard-error interval covers the true mean in 93.7 % of 300 replicates (repository half-period blocks: 88.0 %). On deterministic vortex shedding (VS-01 mean Cd) it overstates the standard error by a factor of 61 to 109, so the comparator reports `NOT_ESTABLISHED` there. pymbar is the comparator only, and the repository code remains the calculator.
2. **Do not use `pymbar.timeseries.detect_equilibration` for the transient cut.** On the VS-01 medium and fine histories it keeps the start-up transient from t = 0 and biases mean Cd low by 0.78 % and 0.73 %.
3. **No release changes since 22 December.** ESI v2612 is not announced in any source found (*not verified*: openfoam.com could not be opened). foamlib, fluidfoam, pybFoam, pyprecice, SALib and OpenTURNS have no new PyPI release since that report. **WATCH brae** (AGPL-3.0, CUDA port of OpenFOAM solvers including interFoam), as an external program only.

### New candidates scored

Scales as in Table 2.

| Candidate | URL | SPDX | Activity (latest release; stars; last push) | Validation evidence | Plug-in route | Fit | Mat. | Lic. | Val. | Effort | Verdict |
|---|---|---|---|---|---|---:|---:|---:|---:|---:|---|
| pymbar `timeseries` | github.com/choderalab/pymbar | MIT | 4.0.3 (21 Mar 2024, PyPI); 321; 12 Feb 2026. Documentation lists 4.1 and 4.2 (*not verified* on conda-forge) | Chodera et al. 2007 and Chodera 2016; own test suite; pilot below | Optional comparator script | 3 | 4 | 5 | 3 | 5 | **ADD** |
| pyblock | github.com/jsspencer/pyblock | BSD-3-Clause (PyPI) | 0.7.2 (14 Dec 2026); 46 | Flyvbjerg–Petersen blocking | Optional comparator | 3 | 2 | 5 | 3 | 4 | WATCH (alternative to pymbar) |
| pymser | github.com/IBM/pymser | BSD-3-Clause | 1.0.22 (8 May 2025) | MSER equilibration detection | Optional dependency | 2 | 2 | 5 | 2 | 3 | SKIP: requires torch and statsmodels |
| emcee `autocorr` | github.com/dfm/emcee | MIT | 3.1.6 (19 Apr 2024); 1,610 | Goodman–Weare/Sokal windowing | Optional comparator | 2 | 4 | 5 | 3 | 4 | WATCH |
| brae | github.com/simd-ai/brae | AGPL-3.0 | No tags; created 2 Jul 2026; pushed 24 Dec 2026 | Field-by-field gates against serial OpenFOAM v2412; interFoam stepped 2 to 520 steps, none to end time; its benchmarks compare 1 GH200 with 72 Grace CPU cores, not "GPU-accelerated OpenFOAM" | External program on a case directory | 3 | 2 | 2 | 2 | 3 | WATCH |
| XCALibre.jl | github.com/mberto79/XCALibre.jl | MPL-2.0 | 65; 24 Dec 2026 | Not established: no marine VoF case found | External (Julia) | 1 | 2 | 5 | 2 | 2 | SKIP |
| NeoFOAM | github.com/exasim-project/NeoFOAM | none listed | 77; 24 Dec 2026 | — | — | 1 | 2 | 1 | 1 | 1 | SKIP: no licence |
| Foam-Agent, OpenReynolds | github.com/csml-rpi/Foam-Agent, github.com/InviscidAI/OpenReynolds | MIT | 420 and 227 stars; pushed Dec 2026 | Foam-Agent: CMAME paper; OpenReynolds claims 88 published experiments (*not verified*) | External LLM case generators | 1 | 2 | 5 | 2 | 2 | WATCH: no convergence or uncertainty gate is evident in either |
| solids4foam | github.com/solids4foam/solids4foam | GPL-3.0 | 122; 24 Dec 2026 | Published FSI benchmarks | External solver | 2 | 4 | 2 | 4 | 1 | WATCH with preCICE for sloshing FSI |

Table 7. Candidates new since 22 December 2026. Stars and push dates come from the GitHub search API, and release dates from PyPI.

### Pilot: pymbar standard error beside the half-period block standard error

Script: `scripts/oss_pilots/openfoam_pymbar_settled_mean.py`. Test: `tests/scripts/test_openfoam_pymbar_settled_mean.py` (tests that need pymbar skip when it is absent). The comparator reports AGREE when the two standard errors are within a factor of 2, otherwise `NOT_ESTABLISHED` with the reason. Reproduce with:

```bash
uv venv /tmp/pilot && uv pip install --python /tmp/pilot/bin/python pymbar==4.0.3 numpy scipy loguru pyyaml pydantic
PYTHONPATH=src /tmp/pilot/bin/python scripts/oss_pilots/openfoam_pymbar_settled_mean.py --reps 300
```

| Grid | Mean Cd, central value | Mean Cd, run record (20 cycles) | Difference | SE, half-period blocks | SE, pymbar same window (g) | Ratio | Verdict | detect_equilibration t0 / mean Cd |
|---|---:|---:|---:|---:|---:|---:|---|---|
| coarse | 1.345100 | 1.345107 | 7.2 × 10⁻⁶ | 1.56 × 10⁻⁵ | 1.34 × 10⁻³ (19.2) | 86.0 | NOT_ESTABLISHED | 45.5 / 1.344621 |
| medium | 1.348946 | 1.348959 | 1.35 × 10⁻⁵ | 2.24 × 10⁻⁵ | 1.36 × 10⁻³ (18.9) | 60.8 | NOT_ESTABLISHED | **0.0** / 1.338422 (−0.78 %) |
| fine | 1.349556 | 1.349561 | 4.9 × 10⁻⁶ | 1.25 × 10⁻⁵ | 1.36 × 10⁻³ (19.1) | 109.1 | NOT_ESTABLISHED | **0.0** / 1.339749 (−0.73 %) |

Table 8. VS-01 cylinder Re 100, mean Cd from `docs/domains/cfd/runs/vs-01-cylinder-re100/results/history_*.csv`. Period is the shedding period 1/St, and the repository transient end is 34.3 to 34.6 time units. The run-record window is independent of the four-period central window, and the two means differ by less than the repository standard error on every grid.

| Synthetic history (300 replicates, P 400, 8,000 samples, transient 5 e^(−t/600)) | RMS error of mean | Mean SE, blocks | Coverage ±2 SE, blocks | Mean SE, pymbar | Coverage ±2 SE, pymbar |
|---|---:|---:|---:|---:|---:|
| AR(1) noise, phi 0.9, sigma 0.05 | 0.0126 | 0.0114 | 0.880 | 0.0125 | 0.937 |
| AR(1) noise, phi 0.99, sigma 0.02 (integrated correlation time 199 samples, window 1,600) | 0.0496 | 0.0331 | 0.797 | 0.0383 | 0.833 |
| Sinusoid A 0.2 at the stated period + AR(1) phi 0.9 | 0.0126 | 0.0328 | 0.987 | 0.0405 | 1.000 |
| Sinusoid A 0.2 at the stated period + white noise sigma 10⁻⁴ | 9.4 × 10⁻⁵ | 0.0303 | 1.000 | 0.0394 | 1.000 |

Table 9. Monte Carlo against the exact mean 1. Python 3.12, pymbar 4.0.3, run 24 December 2026, 4.6 s wall.

Findings:

- On noise the two estimators agree within a factor of 1.1, and pymbar's coverage is closer to the nominal 95 %. The 88.0 % coverage of the block estimate is consistent with eight blocks (seven degrees of freedom): a coverage factor of 2 gives about 91 % for Student t with 7 degrees of freedom. A 95 % statement from eight blocks therefore needs a coverage factor of 2.365, not 2. This observation is recorded only, and no repository number changes.
- When the record is short relative to the correlation time (phi 0.99), both estimators understate the error (coverage 0.80 and 0.83). Neither tool removes the need for a longer run.
- When a deterministic oscillation has a fundamental at the stated period, the half-period block standard error is about 320 times the actual RMS error of the mean (0.0303 against 9.4 × 10⁻⁵). The estimate is large, not small, so coverage remains 100 %. Mean Cd in VS-01 does not show this because Cd oscillates at twice the shedding frequency, so each half-period block contains a whole Cd cycle. For the LTS hull-force wobble, whose period is the stated period, the reported standard error is therefore an upper bound and not an estimate. The settled-window half range should be quoted alongside it.
- pymbar applies a noise model to every signal. A disagreement of more than a factor of 2 therefore identifies a deterministic oscillation or a short record, and in both cases the standard error is `not established` by either tool alone.
- pymbar's import prints a JAX banner and a timeseries warning to the console. The pilot suppresses both.

## Update 31 December 2026 (CFD scout, Thursday)

### Answer

1. **ADD cfdverify 0.0.3 (MIT, ORNL) as an optional comparator for the Eça–Hoekstra least-squares uncertainty** ([#9688](https://github.com/vamseeachanta/digitalmodel/issues/9688)). The 22 December report found no open-source comparator for `verification_uncertainty.least_squares_uncertainty`. cfdverify is the first one found. Its finest-grid uncertainty agrees with the repository within 5 % on 4 of 7 grid families: both manufactured families, the ITTC JBC friction family and the committed five-grid sloshing record. It disagrees by 14.4 % on the JBC total-resistance family and by 5.4 to 6.3 % on the two KCS families. In those three cases the comparator reports `NOT_ESTABLISHED`. The repository code stays the calculator, as with pyGCS.
2. **cfdverify 0.0.3 has three defects that a comparator has to work around.** Its docstring states that the model "has not been fully verified against the original work".
   - The weighted fits multiply the residual by w instead of √w. The weighted standard deviation is then about 5 times smaller than the Appendix B value of the same fit. Weighted fits therefore win the selection, which explains the JBC total difference.
   - The result depends on the unit of h. On KCS friction, h = N^(−1/3) gives U = 0.106 and h/h_finest gives U = 0.285, because the optimiser stops after two evaluations on the weighted h + h² fit.
   - One standard deviation is shared by all quantities passed together.

   The pilot therefore divides h by the finest size and passes one quantity per call.
3. **ESI OpenFOAM v2612 was released on 16 December 2026**, according to openfoam.com (Current Release and Release history pages). The two earlier reports wrote "not announced" because openfoam.com could not be opened from the research sandbox. The release is source-only. Binary packages and Apptainer images are listed for January 2027.
   - GPU offload is now in the main code base, built on C++17 `<execution>` with GCC 13 or later.
   - Offloaded: linear solvers (GAMG with the twoStageGaussSeidel smoother), field algebra and most finite-volume discretisation.
   - New aDILU and aDIC preconditioners, tested on AMD MI300A and NVIDIA.
   - GPU results are not guaranteed bit-identical to CPU, and no benchmark numbers are published.

   **WATCH the new `valueConfidence` function object** (GPL, inside OpenFOAM, so external program only). It is described as detecting the initial transient and estimating the statistical error of a time-averaged signal from its bandwidth (Mockett, Knacke and Thiele, ETMM8, 2010). In file mode it is a third comparator for the settled force mean, beside `force_cycle_average` and pymbar (24 December). It was not run here: no OpenFOAM installation in the sandbox.
4. **No other release changes since 24 December** for the PyPI packages named in this file. The one exception is chaospy 4.3.22 (29 Dec 2026, MIT), a routine release that needs no decision; chaospy stays WATCH.

### New candidates scored

Scales as in Table 2.

| Candidate | URL | SPDX | Activity (latest release; stars; last push) | Validation evidence | Plug-in route | Fit | Mat. | Lic. | Val. | Effort | Verdict |
|---|---|---|---|---|---|---:|---:|---:|---:|---:|---|
| cfdverify | github.com/ORNL/cfd-verify | MIT | 0.0.3 (19 Aug 2026, PyPI); 7 stars, 12 commits on main, 12 open issues (GitHub page, 31 Dec 2026) | Own regression test on data digitised from Eça and Hoekstra (2014) Fig. 9; ASME VVUQ 2025 paper (DOI 10.1115/VVUQ2025-151463, *not read*); pilot below | Optional comparator script | 4 | 1 | 5 | 2 | 5 | **ADD** |
| convergence | github.com/Data-Only-Greater/convergence | not stated on PyPI (*not verified*) | 0.6.7 (20 Nov 2024) | Port of NASA NPARC `verify.f90` (three grids) | — | 1 | 2 | 2 | 3 | 4 | SKIP: duplicates pyGCS |
| OpenFOAM v2612 `valueConfidence` | openfoam.com/news/main-news/openfoam-v2612/post-processing | GPL-3.0-or-later | v2612 (16 Dec 2026) | Mockett et al. 2010; DrivAer drag example | External program, file mode on `forceCoeffs` output | 3 | 3 | 2 | 3 | 3 | WATCH |
| OpenFOAM v2612 GPU offload | openfoam.com/news/main-news/openfoam-v2612/infrastructure | GPL-3.0-or-later | v2612 (16 Dec 2026) | No published benchmark; "automatic GPU testing in QA is planned" | Build option of the external solver | 2 | 2 | 2 | 1 | 2 | WATCH |
| SPUMA (GPU port of OpenFOAM) | arXiv 2512.22215 | not established | Paper, December 2025 | Paper benchmarks (*not read*) | External | 1 | 1 | 1 | 2 | 1 | SKIP: superseded by the v2612 offload |

Table 10. Candidates new since 24 December 2026. Release dates come from PyPI and openfoam.com.

### Pilot: cfdverify beside `least_squares_uncertainty`

Script: `scripts/oss_pilots/openfoam_cfdverify_eh_crosscheck.py`. Test: `tests/scripts/test_openfoam_cfdverify_eh_crosscheck.py`. The tests that need cfdverify skip when it is absent or not at version 0.0.3. Reproduce with:

```bash
uv venv /tmp/pilot && uv pip install --python /tmp/pilot/bin/python cfdverify==0.0.3 numpy scipy pandas loguru pyyaml pydantic
PYTHONPATH=src /tmp/pilot/bin/python scripts/oss_pilots/openfoam_cfdverify_eh_crosscheck.py
```

| Grid family | Published U (ITTC arithmetic) | Repository: fit, p, Fs, U | cfdverify (h/h_finest): fit, p, U | cfdverify, h as given: U | Difference | Verdict |
|---|---:|---|---|---:|---:|---|
| ITTC JBC friction × 10³, 5 grids | 0.0118 | weighted p, 1.750, 1.25, 0.01158 | p, 1.710, 0.01171 | 0.01171 | 1.1 % | AGREE |
| ITTC JBC total × 10³, 5 grids | 0.0286 | p, 0.760, 1.25, 0.02713 | p, 0.670, 0.03102 | 0.03102 | 14.4 % | NOT_ESTABLISHED |
| ITTC KCS friction × 10³, 6 grids | 0.1186 | h + h², none, 3, 0.2686 | h + h², 0.0004, 0.2854 | **0.1064** | 6.3 % | NOT_ESTABLISHED |
| ITTC KCS total × 10³, 6 grids | 0.2067 | h + h², none, 3, 0.5006 | h + h², 0.112, 0.4738 | **0.2614** | 5.4 % | NOT_ESTABLISHED |
| Sloshing frequency (Hz), 5 grids, `sloshing-convergence.json` | — | h + h², 0.164, 3, 0.000398 | h + h², 0.156, 0.000410 | 0.000410 | 3.1 % | AGREE |
| Manufactured f = 1 + 0.05 h^1.6, h = 1 to 2.5 | 0.0625 exact (1.25 × error) | p, 1.600, 1.25, 0.06250 | p, 1.600, 0.06250 | 0.06250 | 0.0 % | AGREE |
| Manufactured f = 1 + 0.02 h + 0.01 h², h = 1 to 2.5 | — | weighted p, 1.621, 1.25, 0.03030 | p, 1.616, 0.03032 | 0.03032 | 0.1 % | AGREE |

Table 11. Finest-grid uncertainty from the two implementations. Agreement means a relative difference of 5 % or less. Run on 31 December 2026 with Python 3.12, cfdverify 0.0.3, NumPy and SciPy current; 3.2 s wall for the whole script. ITTC inputs are those of `tests/verification/test_verification_uncertainty.py`. "Published U" for the KCS families uses Fs 1.25, against the rules (see `docs/domains/cfd/numerical-uncertainty.md`, Section 3).

| Diagnostic | Value | Consequence |
|---|---:|---|
| Weighted free-order fit, Appendix B σ ÷ cfdverify σ, same fit: JBC friction, JBC total, sloshing | 5.23, 4.69, 4.98 | Weighted fits are favoured in the selection. On JBC total this alone moves p from 0.760 to 0.670 and U by 14.4 % |
| KCS friction U, h = N^(−1/3) against h/h_finest | 0.1064 against 0.2854 (factor 2.68) | The error model chosen depends on the unit of h. The comparator normalises h |
| JBC friction U alone against passed together with JBC total | 0.011706 against 0.011774 (0.6 %) | σ is shared across quantities. The comparator passes one quantity per call |

Table 12. cfdverify 0.0.3 defects found by the pilot.

Findings:

- Exact power-law data agree to round-off, so where the two implementations make the same selection, the procedure is coded alike in both. The repository has the published ITTC checks; cfdverify adds an independent code path, which is the purpose of a comparator.
- Every disagreement comes from the selection between weighted and unweighted fits, and that selection is where cfdverify departs from Appendix B. A disagreement is therefore reported, never averaged. A disagreement does not by itself show the repository to be wrong: on JBC total the repository U (0.0271) is nearer the ITTC value (0.0286) than cfdverify's normalised U (0.0310) is.
- cfdverify has no oscillation test and searches the order without bounds from p = 1. The repository's bounded order search and oscillation rule therefore have no comparator in either package.
- The pilot changes no engineering number in the repository. It adds a script and a test.
- The defects are recorded here only. No report has been made to the project (scout rule: no contact).
