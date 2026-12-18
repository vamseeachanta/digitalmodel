# OpenCFD runtime and release review

Use the newest installed OpenCFD release for a new run. See the
[CFD rerun rules](../../../scripts/cfd/README.md#cfd-rerun-rules) for commands.
The [OpenCFD release history](https://www.openfoam.com/download/release-history)
places v2512 between v2506 and v2606, so this review covers all five releases
after the v2312 baseline through v2606.

## Runtime selection and records

[`resolve_openfoam`](../../../src/digitalmodel/solvers/openfoam_runtime.py)
uses `OPENFOAM_VERSION` first. An explicit `NNNN`, `vNNNN` or `openfoamNNNN`
must identify an installed tree. Without an override it takes the greatest
four-digit suffix under `/usr/lib/openfoam` with a readable `etc/bashrc`.
[`cfd_load_openfoam`](../../../scripts/cfd/lib/cfd_chain.sh) calls the same
Python file in a checkout or deployed package. Both check the loaded
`WM_PROJECT_DIR` and `WM_PROJECT_VERSION`. Remote dispatch selects on the
execution host. Provisioning queries the package index before installation.

The runner writes `openfoam_version` and `openfoam_path` into `run_manifest.json`
or the detached launch record. The shell chain also records benchmark variants,
mapped solves, each continuation and each angle of attack. Keep the mesh and
timing logs with detached records. Sweep reductions carry the producing run's
metadata. Legacy runs without a recorded version stay unattributed unless a
retained solver banner identifies it. Use fresh work directories on upgrades.

## Changes that matter here

| Release and OpenCFD notes | Effect on repository cases |
| --- | --- |
| [v2406 mesh preparation](https://www.openfoam.com/news/main-news/openfoam-v2406/pre-processing) | `snappyHexMesh` corrected parallel refinement with `nCellsBetweenLevels > 1` and boundary-cell detection. All three hull templates use 3. Regenerate the mesh and compare cell counts and quality. The benchmark mesh cache now includes the release. The additional `renumberMesh` options are optional. |
| [v2412 reporting](https://www.openfoam.com/news/main-news/openfoam-v2412/post-processing) | `foamReport` and `graphFunctionObject` appear in the [v2606 motorBike tutorial](https://gitlab.com/openfoam/core/openfoam/-/blob/OpenFOAM-v2606/tutorials/incompressible/simpleFoam/motorBike/system/controlDict). The report expects a live `log.simpleFoam`. The benchmark writes its captured log after the solver exits. Strip the report, graph and supporting `solverInfo` includes during preparation and keep `forceCoeffs`. |
| [v2412 wall distance](https://www.openfoam.com/news/main-news/openfoam-v2412/numerics) | Cells touching several wall patches can see different near-wall distances. Recheck hull `yPlus` and drag before comparing to old runs. |
| [v2412 mesh preparation](https://www.openfoam.com/news/main-news/openfoam-v2412/pre-processing) and [solvers](https://www.openfoam.com/news/main-news/openfoam-v2412/solvers-and-physics) | Pre-snap buffer layers are optional. `simpleFoam` can now read `dynamicMeshDict`. Keep steady cases free of stale motion dictionaries. |
| [v2506 refinement](https://www.openfoam.com/news/main-news/openfoam-v2506/pre-processing) and [group selection](https://www.openfoam.com/news/main-news/openfoam-v2506/usability) | `refineMesh` adds user coordinates. Our `coordinateSystem global` remains valid. The `foamToVTK` calls use no affected patch-group filters. |
| [v2512 patches](https://www.openfoam.com/news/main-news/openfoam-v2512/pre-processing), [field mapping](https://www.openfoam.com/news/main-news/openfoam-v2512/post-processing) and [parallel I/O](https://www.openfoam.com/news/main-news/openfoam-v2512/parallel) | The extra `createPatch` field controls and collated I/O options are optional. The `mapFields` function object changes leave `setup_fine.sh`'s `mapFieldsPar` utility call intact. |
| [v2606 overset interpolation](https://www.openfoam.com/news/main-news/openfoam-v2606/numerics) | `inverseDistance` guards against fringe donor chains and empty donor stencils. Recheck `wave_excited_body` motion and loads on the new build. The interpolation keyword stays valid. |
| [v2606 surface handling](https://www.openfoam.com/news/main-news/openfoam-v2606/pre-processing) and [conversion](https://www.openfoam.com/news/main-news/openfoam-v2606/post-processing) | The hull templates use `triSurfaceMesh`. Distributed surface changes require no edits. VTK conversion now merges points across processor boundaries. Compare fields by coordinates. The new `-base-name` flag is optional. |

## Source and startup checks

The [OpenCFD v2606 source archive](https://dl.openfoam.com/source/v2606/OpenFOAM-v2606.tgz)
retains `interFoam`, `overInterDyMFoam`, `pimpleFoam`, `simpleFoam`, `icoFoam`,
`surfaceFeatureExtract`, `snappyHexMesh`, `changeDictionary`, `mapFieldsPar`,
`moveDynamicMesh` and `postProcess`. No `foamRun` migration or utility rename
was required. The function objects used for forces, `yPlus`, `interfaceHeight`,
`patchProbes` and `runTimeControl` remain available.

Compared the v2312 and [v2606 VoF sources](https://gitlab.com/openfoam/core/openfoam/-/tree/OpenFOAM-v2606/applications/solvers/multiphase/VoF).
`localEuler` reads `maxCo`, `maxAlphaCo` and `maxDeltaT` from `PIMPLE`.
Adaptive global stepping reads them from `controlDict`. The time-control
checker accepts recorded OpenCFD releases and still requires matching
before/after identities. The existing alpha and interface controls remain valid.

Two compatibility fixes also apply to the original release. A native
`pimpleFoam` start required `div((nuEff*dev2(T(grad(U)))))` under `default none`.
The single-phase builder now matches the
[v2606 momentum scheme](https://gitlab.com/openfoam/core/openfoam/-/blob/OpenFOAM-v2606/tutorials/incompressible/simpleFoam/motorBike/system/fvSchemes).
The generic and flat-plate `blockMeshDict` writers use `scale` following the
native warning about the legacy `convertToMeters` spelling. Neither change
is attributed to a new removal.

[Parallel mesh preparation](https://www.openfoam.com/news/main-news/openfoam-v2406/pre-processing)
still uses `renumberMesh`. A native check reproduced a launch failure when
the benchmark invoked `renumberMesh -parallel` as a single process. The
benchmark now launches the decomposed mesh with `mpirun -np` at the chosen
rank count and uses a serial invocation for a single rank. This fixes the
launcher independently of release.

## Verification

The final targeted run covered the changed test files, the shell mass-balance
gate, CI registration and report reproduction. It passed 937 tests. Three
ShellCheck tests skipped because the executable was absent and one retained
data check skipped because its store was unavailable. A broader offline run
passed 3,605 tests with 20 skips. The 20 process-supervision tests passed
separately under a Python build with Linux pidfd support. The CI bridge lint,
shell syntax checks and committed smoke-evidence validation passed.

* The host changed from v2312 to v2606 during verification. Running the same
  9,600-cell `interFoam` probe again selected the new tree without an override.
  The native v2606 package was `2606.0~rc2-1`, build `_481094f-20260618`.
  The release review also used the published v2606 source archive.
* The v2606 build ran the 400-cell `icoFoam` cavity with VTK conversion and
  a 12,800-cell `pimpleFoam` startup probe. The latter used a shortened
  end time and validates startup only. The minimal mesh lacks a cylinder.
* `foamDictionary` parsed all 27 generated hull dictionaries. The DTCHull
  comparison ignores only the release banner line and checks the project's
  declared tighter boundary skewness limit. The warm-start `changeDictionary`
  test and a two-rank benchmark preparation passed. The official motorBike
  tutorial preparation retained `forceCoeffs`.
* The separate 10,368-cell dam-break validation completed the solve on both
  builds. Each yielded a relative volume drift of 1.60 × 10⁻⁷ and the same
  shifted mean front deviation of 2.88%. The interface-width diagnostic
  rejected saved water fractions outside [0, 1] on both builds, with a
  minimum of −5.57 × 10⁻⁶ and maximum of 1.00002. The bounds check remains
  strict. The end-to-end dam-break test therefore fails on both builds.

## Inventory before migration

The scan of `71131dc1e` found releases in paths, package builds, wrapper
commands, case headers, documentation, test data and stored results.
The list includes unversioned bashrc detection and guards, source links,
older versioned manuals and names of version-specific tests. File names
below are relative to each directory heading.

* Active selections included `openfoam2312`, `2312.260127-2`, the absolute
  `/usr/lib/openfoam/openfoam2312/etc/bashrc`, a cavity `/opt` fallback,
  a v2406 setup recipe, `WM_BASHRC` overrides and a documented
  `openfoam2312 -c` wrapper. These now use the common loader or runner.
* The v2306 builder headers and v2312 hull headers now identify OpenCFD.
  The `FoamFile` format version remains 2.0.
* Historical logs, checked-in results, archived plans, source citations and
  versioned regression inputs retain their original identifiers. For example,
  `run_cost_benchmarks.yml` identifies the solver that produced the timings.
* No CI job selected a specific OpenFOAM release. The
  [mesh workflow](../../../.github/workflows/gmsh-meshing-tests.yml) now
  exercises the shared resolver and watches loader changes.

### Matches and related checks in 308 files

- `atlases/legacy-evidence/blobs/` — `3bb10aa9cfc37dc4f09a6fcb699e31be53649b7b32a18a7f127bbab6db844695`, `580b2f1d9cd642faa7d94d9ecde25d6bf3fc33456ee69cc8b0966cf69bc2025c`
- `data/cfd/calm_water_study/` — `manifest.json`
- `docs/` — `STRUCTURE.md`, `structure.yaml`
- `docs/api/cfd/` — `cfd-runtime-estimator.html`, `cylinder-re100-verification.html`, `dam-break-verification.html`, `flat-plate-blasius-verification.html`, `floating-body-decay-verification.html`, `index.html`, `kleefsman-impact-verification.html`, `maccamy-fuchs-cylinder-verification.html`, `naca0012-airfoil-verification.html`, `single-tank-amplitude-findings.md`, `sloshing-3d-benchmark-8-core-workstation.json`, `sloshing-3d-benchmark.json`, `sloshing-cfd-study.html`, `sloshing-compute.json`, `sloshing-convergence.json`, `sloshing-shallow-refine.json`, `sloshing-shallow.json`, `sloshing-spheric.json`, `synthetic-l-tank-smoke.json`, `tank-sloshing-verification.html`, `turbulent-flat-plate-verification.html`, `wave-excited-body-decay-verification.html`, `wave-excited-body-rao-verification.html`, `wave-excited-body-verification.html`, `wave-tank-verification.html`
- `docs/api/cfd/cases/cylinder_re100/` — `README.md`
- `docs/api/cfd/cases/dam_break/` — `README.md`, `provenance.json`
- `docs/api/cfd/cases/flat_plate_blasius/` — `README.md`
- `docs/api/cfd/cases/floating_body_decay/` — `README.md`, `provenance.json`
- `docs/api/cfd/cases/maccamy_fuchs/` — `README.md`
- `docs/api/cfd/cases/naca0012_polar/` — `README.md`, `run_polar.sh`
- `docs/api/cfd/cases/turbulent_flat_plate/` — `README.md`
- `docs/api/cfd/cases/wave_excited_body/` — `README.md`, `provenance.json`
- `docs/api/cfd/cases/wave_tank/` — `README.md`, `provenance.json`
- `docs/api/cfd/report_build/` — `README.md`, `build_dam_break.py`, `build_decay_report.py`, `build_floating_body.py`, `build_kleefsman.py`, `build_maccamy_fuchs.py`, `build_wave_excited_body.py`, `build_wave_excited_body_rao.py`, `build_wave_tank.py`
- `docs/api/structural/` — `sloshing-backbone.json`, `sloshing-cfd-benchmark.json`, `sloshing-ega.json`, `sloshing-explorer.html`, `sloshing-explorer.json`, `sloshing-forced-response.json`
- `docs/capability-map/` — `capability-cards.json`
- `docs/domains/openfoam/` — `beach_damping.md`, `benchmark_metrics.md`, `calm-water-resistance-study.html`, `closed_wall_boundaries.md`, `effective-time-controls.md`, `mesh_store_case_layout.md`, `new_lane_onboarding_prompt.md`, `pimple_loop_cost_v2312.md`, `resonant_vent_hold.md`, `wall-treatment.md`, `warm_start.md`, `wave-scaled-refinement.md`
- `docs/domains/openfoam/case_studies/kcs_self_propulsion/` — `README.md`
- `docs/domains/openfoam/user_manual/` — `openFOAM.md`
- `docs/plans/` — `2026-05-05-issue-470-openfoam-seakeeping.md`, `2026-06-29-cfd-environment-spec.md`, `2026-07-10-issue-662-gmsh-openfoam-bridge.md`, `2026-08-04-issue-1959-interfoam-runnable-case.md`, `2026-08-05-issue-1968-mpi-resume-decomposition-validation.md`
- `docs/registry/` — `implementation-map.yaml`
- `docs/reports/` — `2026-08-04-issue-1959-solver-start-evidence.html`, `2026-08-19-calc-AE-CFD-1173-kcs-hull-resistance.html`
- `docs/reports/2026-10-09-compute-program/` — `build_reports.py`, `openfoam-baseline-dev-primary.html`, `openfoam-known-answer-rerun.html`
- `docs/reports/issue-1173-kcs-paused-runs/` — `PAUSED-kcs_fine.as-found.md`, `PAUSED-kcs_prod_yplus.as-found.md`, `README.md`
- `docs/reports/issue-1173-kcs-paused-runs/kcs_prod_yplus-mesh-logs/` — `log.blockMesh`, `log.checkMesh`, `log.refineMesh.1`, `log.refineMesh.2`, `log.refineMesh.3`, `log.refineMesh.4`, `log.refineMesh.5`, `log.refineMesh.6`, `log.snappyHexMesh`, `log.topoSet.1`, `log.topoSet.2`, `log.topoSet.3`, `log.topoSet.4`, `log.topoSet.5`, `log.topoSet.6`
- `docs/reports/issue-1528-outlet-vent/` — `README.md`, `driver-run.log`, `log.interFoam.baseline_full_height_outlet.excerpt`, `log.interFoam.vent_top.excerpt`, `manifest-dryrun.json`, `manifest-run.json`
- `docs/reports/issue-1528-outlet-vent/confirmation-shipped-default/` — `driver-run.log`, `manifest-run.json`, `p_rgh.baseline_full_height_outlet`, `p_rgh.vent_top`
- `docs/reports/issue-1959-solver-start/` — `log.blockMesh`, `log.interFoam.fixed`, `log.interFoam.mainline`, `log.setFields`
- `docs/validation/gmsh-tank/` — `acceptance.html`, `bridge-manifest.json`, `mesh-check.txt`, `solver-log.txt`
- `examples/hydrodynamics/oc4-semisub/` — `linux-test-diagnostics.txt`
- `examples/openfoam/cavity-v2312/` — `README.md`
- `examples/report-evals/issue-001-sloshing-frequency/` — `PROMPT.md`, `results.json`
- `scripts/capabilities/` — `build_onepagers.py`, `build_sloshing_cfd_showcase.py`
- `scripts/cfd/` — `README.md`, `bench_prep.sh`, `bench_run.sh`, `build_calm_water_study.py`, `collect_compute_stats.py`, `continue_case.sh`, `domain_mass_balance.py`, `fs_gate.sh`, `gate_case.sh`, `generate-kcs-verification.py`, `ittc_watch.sh`, `mesh_store.sh`, `run_sloshing_3d_benchmark.py`, `run_sloshing_backbone.py`, `run_sloshing_benchmark.py`, `run_sloshing_convergence.py`, `run_sloshing_ega_sweep.py`, `run_sloshing_response_sweep.py`, `run_sloshing_shallow_refine.py`, `run_sloshing_shallow_sweep.py`, `run_spheric_test10.py`, `run_synthetic_tank_3d_smoke.py`, `setup_fine.sh`, `stage1_dtchull.sh`, `stage45_driver.sh`, `yplus_after.sh`
- `scripts/cfd/lib/` — `bench_metrics.py`, `cfd_chain.sh`, `cfd_continue_worker.sh`
- `scripts/enforcement/` — `check-no-abs-paths.sh`
- `scripts/review/results/` — `2026-07-10-plan-662-codex-engineering-r1.md`, `2026-07-10-plan-662-codex-engineering-r2.md`
- `scripts/setup/` — `README-cfd-box.md`, `dispatch-cfd-run.py`, `provision-cfd-box.sh`, `verify-cfd-box.sh`
- `src/digitalmodel/ansys/docs/` — `agent-pack.md`
- `src/digitalmodel/hydrodynamics/aqwa/docs/` — `agent-pack.md`
- `src/digitalmodel/hydrodynamics/diffraction/docs/` — `agent-pack.md`
- `src/digitalmodel/solvers/benchmark/` — `cases.py`, `solvers.py`
- `src/digitalmodel/solvers/openfoam/` — `beach_damping.py`, `block_mesh.py`, `case_builder.py`, `case_coupling.py`, `doctor.py`, `effective_time_controls.py`, `gmsh_bridge.py`, `hull_case_physics.py`, `hull_domain.py`, `hull_face_resolution.py`, `hull_refinement_edges.py`, `hull_wave_extent.py`, `initial_fields.py`, `kcs_actuator_disk.py`, `motion.py`, `near_wall_acceptance.py`, `post_processing.py`, `smoke_evidence.py`, `solver_contracts.py`, `wall_treatment.py`
- `src/digitalmodel/solvers/openfoam/data/` — `run_cost_benchmarks.yml`
- `src/digitalmodel/solvers/openfoam/docs/` — `agent-pack.md`
- `src/digitalmodel/solvers/openfoam/templates/` — `__init__.py`
- `src/digitalmodel/solvers/openfoam/templates/beach/` — `limitBeachRates.H`
- `src/digitalmodel/solvers/openfoam/templates/hull_double_body/0.orig/` — `U`, `k`, `nut`, `omega`, `p`
- `src/digitalmodel/solvers/openfoam/templates/hull_double_body/constant/` — `transportProperties`, `turbulenceProperties`
- `src/digitalmodel/solvers/openfoam/templates/hull_double_body/system/` — `blockMeshDict`, `controlDict`, `decomposeParDict`, `fvSchemes`, `fvSolution`, `meshQualityDict`, `refineMeshDict`, `snappyHexMeshDict`, `surfaceFeatureExtractDict`, `topoSetDict.1`, `topoSetDict.2`, `topoSetDict.3`, `topoSetDict.4`, `topoSetDict.5`, `topoSetDict.6`
- `src/digitalmodel/solvers/openfoam/templates/hull_resistance/0.orig/` — `U`, `alpha.water`, `k`, `nut`, `omega`, `p_rgh`, `pointDisplacement`
- `src/digitalmodel/solvers/openfoam/templates/hull_resistance/constant/` — `g`, `hRef`, `transportProperties`, `turbulenceProperties`
- `src/digitalmodel/solvers/openfoam/templates/hull_resistance/system/` — `blockMeshDict`, `controlDict`, `decomposeParDict`, `fvSchemes`, `fvSolution`, `meshQualityDict`, `refineMeshDict`, `setFieldsDict`, `snappyHexMeshDict`, `surfaceFeatureExtractDict`, `topoSetDict.1`, `topoSetDict.2`, `topoSetDict.3`, `topoSetDict.4`, `topoSetDict.5`, `topoSetDict.6`
- `src/digitalmodel/solvers/openfoam/templates/ship_resistance/0.orig/` — `U`, `alpha.water`, `k`, `nut`, `omega`, `p_rgh`, `pointDisplacement`
- `src/digitalmodel/solvers/openfoam/templates/ship_resistance/constant/` — `g`, `hRef`, `transportProperties`, `turbulenceProperties`
- `src/digitalmodel/solvers/openfoam/templates/ship_resistance/system/` — `blockMeshDict`, `controlDict`, `decomposeParDict`, `fvSchemes`, `fvSolution`, `meshQualityDict`, `refineMeshDict`, `setFieldsDict`, `snappyHexMeshDict`, `surfaceFeatureExtractDict`, `topoSetDict.1`, `topoSetDict.2`, `topoSetDict.3`, `topoSetDict.4`, `topoSetDict.5`, `topoSetDict.6`
- `src/digitalmodel/solvers/openfoam/validation/` — `__init__.py`, `dam_break.py`, `floating_body.py`, `maccamy_fuchs.py`, `sloshing_2d.py`, `sloshing_2d_analysis.py`, `wave_excited_body.py`, `wave_tank.py`
- `src/digitalmodel/solvers/openfoam/warm_start/` — `fields.py`
- `src/digitalmodel/solvers/orcaflex/docs/` — `agent-pack.md`
- `src/digitalmodel/solvers/orcaflex/modular_generator/docs/` — `agent-pack.md`
- `tests/scripts/` — `test_cfd_case_construction_guards.py`, `test_cfd_continue_case.py`, `test_cfd_python_install.py`, `test_cfd_solve_chain_guards.py`, `test_cfd_supervision_guards.py`, `test_dispatch_cfd_run.py`, `test_domain_mass_balance.py`, `test_face_resolution_standalone.py`, `test_synthetic_tank_3d_smoke.py`
- `tests/solvers/benchmark/` — `test_report.py`
- `tests/solvers/openfoam/` — `test_bench_metrics.py`, `test_calm_water_study_committed_data.py`, `test_case_builder.py`, `test_case_coupling.py`, `test_cfd_queue_bench_tools.py`, `test_closed_wall_boundaries.py`, `test_doctor.py`, `test_effective_time_controls.py`, `test_gmsh_bridge.py`, `test_hull_cell_scales.py`, `test_hull_refinement_edges.py`, `test_kcs_actuator_disk.py`, `test_motion.py`, `test_poly_mesh_contract.py`, `test_runner_prebuilt.py`, `test_smoke.py`, `test_solver_contracts.py`, `test_warm_start.py`
- `tests/solvers/openfoam/validation/` — `test_sloshing_2d.py`

### Additional integration and test files

- `./` — `README.md`
- `.github/workflows/` — `gmsh-meshing-tests.yml`
- `docs/api/cfd/report_build/` — `house.py`
- `examples/openfoam/cavity/` — `README.md`
- `scripts/cfd/` — `run_outlet_vent_study.py`, `run_sloshing_3d_check.py`, `solve_case.sh`
- `src/digitalmodel/solvers/` — `openfoam_runtime.py`
- `src/digitalmodel/solvers/benchmark/` — `runner.py`
- `src/digitalmodel/solvers/openfoam/` — `mesh_store.py`, `prebuilt_mesh.py`, `runner.py`, `workflow.py`
- `src/digitalmodel/solvers/openfoam/validation/` — `flat_plate.py`, `sloshing_sweep.py`
- `tests/solvers/benchmark/` — `test_cases.py`
- `tests/solvers/openfoam/` — `conftest.py`, `test_case_runnable.py`, `test_mesh_store.py`, `test_outlet_vent_study.py`, `test_runner.py`, `test_runner_detached_execution.py`, `test_runtime.py`
- `tests/solvers/openfoam/validation/` — `test_ship_resistance.py`, `test_sloshing_3d.py`, `test_sloshing_3d_check_script.py`, `test_sloshing_response_sweep_script.py`
