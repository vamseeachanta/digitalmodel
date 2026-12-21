# Slowest tests of the full suite, 20 Dec 2026 (PRO-133, #5108)

**Answer:** with the changes on branch `pro/PRO-133-test-speed`, the full suite runs in 1,044 s and
1,083 s, against 1,439 s and 1,331 s on main. It still runs the same 93,432 tests with the same
outcomes. The nine changed test files take 238 s and 249 s, against 667 s and 676 s. No assertion
was weakened, no test was skipped or removed, and no source file under `src/` changed.

Measured on main `7156e0b7`: `make full-check FULL_ARGS=--all` (`scripts/ci/full_suite.py`, one
pytest process per core), two runs before and two after, one run at a time with nothing else
running. Python 3.12, 4 cores, 15 GB, assetutilities v0.2.1. Test times are the JUnit times the
runner writes (setup, call and teardown); a module fixture is charged to the first test that uses it.

| Measure | Main run 1 | Main run 2 | After run 1 | After run 2 |
|---|---|---|---|---|
| Wall time, 4 processes (s) | 1,439 | 1,331 | 1,044 | 1,083 |
| Sum of test times (s) | 4,279 | 4,165 | 3,568 | 3,736 |
| Tests | 93,432 | 93,432 | 93,432 | 93,432 |
| Passed / skipped | 91,943 / 1,343 | 91,943 / 1,343 | 91,942 / 1,343 | 91,942 / 1,343 |
| Failed / errors | 81 / 65 | 81 / 65 | 82 / 65 | 82 / 65 |

Table 1: full-suite totals before and after.

The failures and errors on main are the same in both runs; #5109 tracks them. The one more failure
after the change is `tests/field_development/test_api.py::TestAnalogs::test_unavailable_returns_structured_response`.
It is an order dependency that exists on main: `tests/field_development/test_economics.py` adds a
sibling `worldenergydata` checkout to `sys.path` and imports it while it is collected. The runner
balances its processes by file size, so the edited files moved `test_api.py` into the process that
also collects `test_economics.py`. `pytest tests/field_development/test_api.py tests/field_development/test_economics.py`
fails the same way on main when a sibling `worldenergydata` checkout exists. CI checks out no
sibling, so CI does not see it.

| File | Main run 1 (s) | Main run 2 (s) | After run 1 (s) | After run 2 (s) |
|---|---|---|---|---|
| `tests/test_solver_benchmarks.py` | 158.6 | 174.7 | 0.5 | 0.4 |
| `tests/scripts/test_coverage_gate.py` | 139.6 | 143.6 | 27.5 | 27.2 |
| `tests/hydrodynamics/diffraction/test_vessel_deck_builder.py` | 71.3 | 70.6 | 17.4 | 18.5 |
| `tests/hydrodynamics/diffraction/test_column_pontoon_deck.py` | 83.5 | 80.0 | 53.5 | 56.6 |
| `tests/scripts/test_detect_touched_domains.py` | 70.4 | 69.1 | 42.9 | 45.2 |
| `tests/parametric/test_historical_provenance.py` | 57.4 | 50.3 | 39.1 | 42.1 |
| `tests/floating_wind/test_fowt_oc4.py` | 46.3 | 48.1 | 33.1 | 34.2 |
| `tests/floating_wind/test_fowt_iea15_packages.py` | 28.4 | 27.7 | 21.4 | 22.9 |
| `tests/solvers/openfoam/test_runner_detached_execution.py` | 11.9 | 11.9 | 2.1 | 2.1 |
| Total | 667.3 | 675.9 | 237.6 | 249.1 |

Table 2: time of each changed file in the full runs.

## What changed

- **Garbage collection (solver benchmarks).** `BenchmarkExecutor` calls `gc.collect()` before every
  iteration. Late in a full run each call walked every object the earlier modules left alive:
  `test_config_manager_operations` took 41 s and 54 s there and 0.03 s with its file alone. A
  module fixture now collects once and freezes what is alive, as `tests/conftest.py` already does
  for the collected items. With 6,000,000 live objects made after collection, the file took 471 s
  on main and 8.7 s with the fixture.
- **Clones of a shallow checkout (coverage gate, historical provenance).** `git clone --shared` from
  a shallow repository cannot hard-link the source objects and writes a new pack: 10 s and 368 MB
  for every test that cloned. GitHub Actions checks out shallow by default. Each module now clones
  once; each test copies that clone with its read-only pack files hard-linked, so it starts from
  the same files as a fresh clone.
- **Repeated model builds.** The four drilling semi-submersible symmetry cases of
  `test_exported_flags_determine_declaration` built the same column-and-pontoon mesh (17 s) and
  then replaced its export. The mesh is now built once per module and deep-copied for each case.
  The column-and-pontoon volume check shares the first build of the repeatability test, whose
  second build stays independent. The OC4 and IEA 15 MW package tests share their first write. The
  rerun test regenerates over a copy of it, so it starts from the files a first write leaves.
  The touched-domain tests read the HEAD record pins and routes once per module.
- **Unreaped child (OpenFOAM detached run).** The budget test held its killed child as a zombie
  until after the poll. The poller's liveness probe counts a zombie as alive, so SIGTERM and SIGKILL
  each waited their full 5 s. The child is now reaped in a thread, as the launching session does in
  use. With the poller's kill removed, the test still fails.

## Left as they are

- Real sleeps in `tests/infrastructure/performance/test_load_testing.py` (#10, #18, #45). The load
  windows set the sample behind each throughput, p95 and recovery assertion; a shorter window would
  weaken them.
- Repeatability checks that build twice on purpose (#1, #17, #19), regeneration checks (#5) and
  whole-tree scans (#2, #6, #9, #15, #16, #22, #40). Their cost is the check itself.
- The model catalogue build (#1) spends 40 s of its 43 s in `yaml.load` of 541 OrcaFlex files.
  The column-and-pontoon generator (#3, #11, #14, #20) spends 28 s of 38 s in quad meshing, edge
  flips and refinement. Both feed byte-pinned committed pages, so a faster parser or mesher needs
  its own change with byte-identical output.
- `test_usage_stats_from_spec_files` (#32) parses the whole OrcaFlex library for a type assertion.
  A small folder would do, but it is the only run over the real library: a desk decision.
- `test_followup_record_native_comparators_and_correction` (#49) and the other readers of
  `scripts/reporting/build_generic_riser_tension_followup.py` parse 77 OrcaFlex files with the
  pure-Python YAML loader. The C loader the model catalogue already uses would cut most of the
  35 s; that is a script change, not a test change.

## The 50 slowest tests

Ranked by the sum of the two main runs.

| # | Test | Main run 1 (s) | Main run 2 (s) | After run 1 (s) | After run 2 (s) | Why it is slow | Change |
|---|---|---|---|---|---|---|---|
| 1 | `solvers.orcaflex.test_model_catalogue::test_committed_page_is_fresh` | 116.4 | 105.8 | 77.8 | 98.5 | repeated model build: parses 541 committed OrcaFlex YAML files per build and builds twice | kept: the second build is the repeatability check |
| 2 | `solvers.orcaflex.test_legacy_library_preparation::test_committed_records_cover_models_and_match_manifest_digests` | 61.4 | 61.3 | 59.4 | 62.0 | disk: reads and hashes every committed round-trip record and its sources | kept |
| 3 | `hydrodynamics.diffraction.test_column_pontoon_deck::test_assumed_geometry_labels_and_repeatable_outputs` | 55.8 | 53.3 | 26.8 | 28.0 | repeated model build: two column-and-pontoon meshes | first build shared with #11; the second build stays independent |
| 4 | `test_solver_benchmarks.TestConfigurationBenchmarks::test_config_manager_operations` | 41.2 | 53.6 | 0.0 | 0.0 | garbage collection: `gc.collect()` before each benchmark iteration walks every object earlier modules left | module fixture collects and freezes once |
| 5 | `capabilities.test_generated_html_freshness::test_every_registered_page_is_byte_identical_to_its_generator` | 44.3 | 43.6 | 43.3 | 44.6 | repeated model build: regenerates every registered page (module fixture, charged to the first test) | kept: the regeneration is the check |
| 6 | `scripts.test_check_include_targets::test_real_tree_matches_baseline` | 40.6 | 42.9 | 41.8 | 41.0 | disk: scans the tracked tree in a child process | kept |
| 7 | `test_solver_benchmarks.TestConfigurationBenchmarks::test_config_benchmarks_summary` | 39.6 | 34.9 | 0.0 | 0.0 | garbage collection, as #4 | as #4 |
| 8 | `test_solver_benchmarks.TestConfigurationBenchmarks::test_nested_config_access` | 30.9 | 33.9 | 0.0 | 0.0 | garbage collection, as #4 | as #4 |
| 9 | `repo_structure.test_personal_name_hygiene::test_tracked_text_contains_no_personal_name` | 31.4 | 29.5 | 22.7 | 26.4 | disk: reads every tracked file | kept |
| 10 | `infrastructure.performance.test_load_testing.TestStressTestScenarios::test_sustained_load` | 30.1 | 30.1 | 30.1 | 30.1 | real sleep: 30 s load window | kept: the window length is what the test checks |
| 11 | `hydrodynamics.diffraction.test_column_pontoon_deck::test_column_deck_gdf_preserves_volume` | 27.8 | 26.8 | 26.7 | 28.6 | model build: one column-and-pontoon mesh | shares the first build of #3 |
| 12 | `scripts.test_coverage_gate::test_collect` | 25.9 | 27.2 | 1.7 | 1.7 | disk: two clones of this repository (368 MB each from a shallow checkout) and a child pytest | one clone per module; pack files hard-linked |
| 13 | `floating_wind.test_fowt_oc4::test_run_package_rerun_keeps_saved_results` | 25.2 | 27.8 | 14.3 | 13.2 | repeated model build: writes the five run packages three times | first write shared with #27 and copied |
| 14 | `hydrodynamics.diffraction.test_fleet_decks::test_generate_fleet_decks_builds_and_skips` | 22.9 | 22.6 | 21.5 | 21.6 | model build: four decks with one column-and-pontoon mesh, already one module fixture | kept |
| 15 | `test_public_name_hygiene::test_tracked_public_names` | 22.3 | 22.9 | 19.2 | 21.1 | disk: reads every tracked file | kept |
| 16 | `docs.test_implementation_map::test_implementation_map_references` | 22.1 | 22.0 | 25.1 | 27.3 | disk: checks every mapped source symbol | kept |
| 17 | `drilling_riser.test_generic_campaign.GenericCampaignTests::test_generated_models_and_repeatability` | 21.2 | 19.0 | 22.5 | 26.6 | repeated model build: 48 models built twice; the specification parse is already cached | kept: the second build is the repeatability check |
| 18 | `infrastructure.performance.test_load_testing.TestBasicLoadScenarios::test_computational_load` | 20.1 | 20.1 | 20.1 | 20.1 | real sleep: four 5 s load windows | kept: each window sets the throughput and p95 sample |
| 19 | `hydrodynamics.berth_mooring.test_report::test_reproducible_example_build` | 21.9 | 17.0 | 23.3 | 19.2 | repeated model build: the example is written twice | kept: the second write is the repeatability check |
| 20 | `hydrodynamics.hull_library.test_column_pontoon_form::test_rounded_columns_and_pontoons[1]` | 19.6 | 19.1 | 18.5 | 19.2 | model build: one column-and-pontoon mesh per corner radius | kept: each case is a different geometry |
| 21 | `test_solver_benchmarks.TestSolverBenchmarks::test_solver_metadata_benchmark` | 18.1 | 20.5 | 0.0 | 0.0 | garbage collection, as #4 | as #4 |
| 22 | `scripts.test_unit_borders::test_every_unit_change_at_a_call_border_is_reviewed` | 19.9 | 18.6 | 18.1 | 17.2 | disk: AST scan of every call border in src | kept |
| 23 | `docs.test_implementation_map_families::test_supplemental_family_is_required[second-order-slow-drift-response]` | 19.4 | 17.1 | 21.8 | 22.5 | disk: the module fixtures (map document, source index) run in the first case | kept |
| 24 | `docs.test_jumper_analysis_skill::test_worked_example` | 18.5 | 17.8 | 17.1 | 18.9 | child processes: runs the skill's Python block and two CLI conversions | kept |
| 25 | `scripts.test_detect_touched_domains::test_real_manifest_pins_exist_and_select_contracts` | 18.3 | 17.9 | 6.8 | 7.2 | disk: reads every committed record at HEAD and routes it to its readers | HEAD pins and routes read once per module |
| 26 | `hydrodynamics.diffraction.test_vessel_deck_builder::test_exported_flags_determine_declaration[drilling semi-submersible-xz-0 1]` | 18.3 | 17.3 | 0.0 | 0.0 | repeated model build: the same column-and-pontoon mesh in each of four symmetry cases, then discarded (the export is replaced) | mesh built once per module, deep-copied per case |
| 27 | `floating_wind.test_fowt_oc4::test_run_packages_written` | 17.9 | 17.3 | 16.1 | 17.9 | repeated model build, as #13 | as #13 |
| 28 | `hydrodynamics.diffraction.test_vessel_deck_builder::test_exported_flags_determine_declaration[drilling semi-submersible-yz-1 0]` | 17.6 | 17.6 | 0.0 | 0.0 | as #26 | as #26 |
| 29 | `hydrodynamics.diffraction.test_vessel_deck_builder::test_exported_flags_determine_declaration[drilling semi-submersible-none-0 0]` | 17.3 | 17.7 | 16.8 | 17.8 | as #26 | as #26 |
| 30 | `hydrodynamics.diffraction.test_vessel_deck_builder::test_exported_flags_determine_declaration[drilling semi-submersible-xz+yz-1 1]` | 17.5 | 17.3 | 0.0 | 0.0 | as #26 | as #26 |
| 31 | `drilling_riser.test_operability_atlas::test_interpolated_verdict_is_never_operable_where_the_exact_run_fails` | 15.6 | 17.0 | 17.6 | 16.6 | oversized grid: 2,706 exact envelope runs | kept: the grid four times finer than the knots is the assertion |
| 32 | `scripts.test_extract_property_inventory.TestBuildInventory::test_usage_stats_from_spec_files` | 16.4 | 14.2 | 14.6 | 14.9 | disk: parses the whole OrcaFlex library for a dict-type assertion | kept; could use a small folder, but it is also the only run over the real library (desk decision) |
| 33 | `scripts.test_detect_touched_domains::test_all_domain_path_mappings_have_regression_coverage` | 15.6 | 14.7 | 13.6 | 14.4 | disk: one git repository per domain mapping | kept |
| 34 | `scripts.test_coverage_gate::test_collect_screens_config_early_stop[stopped-on-failure]` | 14.4 | 15.5 | 11.9 | 12.6 | disk, as #12 | as #12 |
| 35 | `scripts.test_coverage_gate::test_collect_screens_config_early_stop[all-passed]` | 14.2 | 14.2 | 1.4 | 1.3 | disk, as #12 | as #12 |
| 36 | `parametric.test_historical_provenance::test_checkout_metadata_ignores_remote_tracking_refs[False]` | 16.1 | 12.2 | 12.4 | 12.6 | disk: one clone of this repository from a shallow checkout | one clone per module, copied with hard-linked packs |
| 37 | `scripts.test_coverage_gate::test_collect_native_phase_evidence[skip-error-False]` | 13.7 | 14.2 | 1.4 | 1.3 | disk, as #12 | as #12 |
| 38 | `scripts.test_coverage_gate::test_collect_native_phase_evidence[skip-True]` | 13.6 | 14.0 | 1.5 | 1.3 | disk, as #12 | as #12 |
| 39 | `scripts.test_coverage_gate::test_collect_native_phase_evidence[skip-error-True]` | 13.7 | 13.7 | 1.6 | 1.5 | disk, as #12 | as #12 |
| 40 | `contracts.test_runtime_dependencies::test_deferred_runtime_entries_are_declared_and_still_deferred` | 13.7 | 13.5 | 13.3 | 13.9 | disk: parses the AST of every source file twice | kept |
| 41 | `scripts.test_coverage_gate::test_collect_native_phase_evidence[error-False]` | 13.1 | 14.0 | 1.4 | 1.5 | disk, as #12 | as #12 |
| 42 | `drilling_riser.test_generic_report_builder.ReportTests::test_synthetic_report_and_incomplete_rejection` | 13.5 | 13.5 | 13.1 | 14.1 | model build: the synthetic campaign report | kept |
| 43 | `scripts.test_coverage_gate::test_collect_native_phase_evidence[skip-False]` | 13.6 | 13.3 | 1.6 | 1.4 | disk, as #12 | as #12 |
| 44 | `scripts.test_coverage_gate::test_collect_native_phase_evidence[error-True]` | 13.0 | 13.4 | 1.4 | 1.4 | disk, as #12 | as #12 |
| 45 | `infrastructure.performance.test_load_testing.TestChaosEngineeringScenarios::test_resource_exhaustion_recovery` | 12.1 | 12.1 | 12.1 | 12.1 | real sleep: two 5 s load windows and a 2 s rest | kept: the rest and the second window are the recovery check |
| 46 | `floating_wind.test_fowt_iea15_packages::test_run_package_rerun_keeps_saved_results` | 11.8 | 11.7 | 6.9 | 7.2 | repeated model build: writes the eight run packages three times | first write shared and copied |
| 47 | `hydrodynamics.hull_library.test_hull_surface_brep::test_catalog_both_and_legacy_yaml` | 11.7 | 11.6 | 12.0 | 12.1 | model build: B-rep surface and curvature of a ship hull | kept |
| 48 | `parametric.test_historical_provenance::test_checkout_metadata_ignores_remote_tracking_refs[True]` | 11.5 | 11.8 | 0.1 | 0.1 | disk, as #36 | as #36 |
| 49 | `drilling_riser.test_generic_tension::test_followup_record_native_comparators_and_correction` | 11.3 | 11.6 | 11.3 | 12.1 | disk: rebuilds the record from 77 OrcaFlex YAML files with the pure-Python `yaml.safe_load` (35 s of 36 s profiled) | kept; the C loader is a separate script change |
| 50 | `solvers.openfoam.test_runner_detached_execution::test_poll_terminates_detached_run_past_declared_budget` | 11.2 | 11.2 | 1.5 | 1.5 | real sleep: the unreaped child counts as alive, so each of two signals waits its full 5 s grace | child reaped in a thread, as the launching session does in use |

Table 3: the 50 slowest tests on main, with their times after the change. A shared module fixture
is charged to the first test that uses it: #11 now carries the mesh build that #3 carried, and
the first coverage-gate test carries the module clone.

Re-measure with `make full-check FULL_ARGS=--all`; the runner writes JUnit files to `reports/full-suite/`.
