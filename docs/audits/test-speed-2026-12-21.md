# Test speed on 21 December 2026 (#5108)

The default run fell from 183.7 to 104.5 seconds, under the 120-second target.
The run with nightly cases fell from 1,479.5 to 823.5 seconds. The platform
input sweep alone took 539.2 seconds after the change. The 732-second figure
from 19 December was an interrupted run.

## Measurement

The baseline was `cc8351ede5` on a shared Linux machine. Both configurations
used Python 3.12.15, pytest 8.4.2, pytest-asyncio 1.5.0, the assetutilities
v0.2.1 Git pin, warm bytecode and four workers. Each worker used one BLAS
thread. The shell timed the Python runner, including the separate serial
group and excluding environment setup. The machine load varied. A repeatable
margin on a dedicated four-core host is not established.

```sh
time python scripts/ci/full_suite.py run --workers 4 -- --durations=50
time python scripts/ci/full_suite.py run --workers 4 --all -- --durations=50
```

The runs also used a temporary pytest timing hook on the outer workers.
The tables exclude a diagnostic run whose environment options affected
nested pytest invocations and an interrupted run whose shared environment
was removed. The completed measurements used the same dependency versions.

| Run | Wall (s) | Outcomes | Passed | Failed | Skipped | Xfailed | Xpassed | Deselected |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| Default, before | 183.7 | 88,383 | 86,920 | 12 | 1,345 | 105 | 1 | 5,626 |
| Default, after | 104.5 | 88,383 | 86,920 | 12 | 1,345 | 105 | 1 | 5,627 |
| All, before | 1,479.5 | 94,917 | 93,302 | 62 | 1,431 | 121 | 1 | 212 |
| All, after | 823.5 | 94,918 | 93,305 | 60 | 1,431 | 121 | 1 | 212 |

Table 1. One run per configuration. Outcomes include collection skips. Deselections exclude files omitted before collection.

The full run retained every baseline JUnit ID and added one passing check
that refreshing the nightly weights leaves the default selection intact.
All 60 remaining failures also failed before. The list validation and the
installed command help test went from failing to passing. The reason for the
help test change is not established. The normal solver opt-in rule stayed
in force.

The default run exchanged one passing history rebuild for the new runner
test. It retained 12 failures. The list check passed after applying the
removal of six obsolete selectors from #5568. The file monitor's observer
delivery check failed in the new default run and both full runs. It passed
in isolation with its module, where the stop-and-restart check still timed
out. The changed files recorded 298 passes and 22 skips in the full run.
All 131 smoke tests passed separately.

## Collection

A single `python -m pytest tests --collect-only -q -p no:randomly -p no:sugar`
reported 19.77 seconds before and 13.86 seconds after, with no collection
errors. Collection found 95,112 then 95,113 tests, with 212 solver cases
deselected each time. Pytest also reports 17 collection skips in JUnit.

| Run | Worker 1 | Worker 2 | Worker 3 | Worker 4 | Serial |
|---|---:|---:|---:|---:|---:|
| Default, before | 6.19 | 8.13 | 8.09 | 8.16 | 1.67 |
| Default, after | 5.93 | 7.26 | 7.90 | 8.03 | 1.69 |
| All, before | 5.78 | 5.62 | 6.46 | 6.24 | 1.86 |
| All, after | 1.69 | 11.49 | 11.23 | 12.85 | 1.57 |

Table 2. Collection seconds from pytest session start through collection finish. Workers overlap. The serial group starts after they finish.

| Module | Before (s) | After (s) |
|---|---:|---:|
| `tests/workflows/test_durable_workflows.py` | 0.522 | 0.457 |
| `tests/code_checks/test_code_check_workflow.py` | 0.511 | 0.487 |
| `tests/asset_integrity/test_pipeline_defect_screen.py` | 0.360 | 0.273 |
| `tests/ansys/test_analysis_csv_readiness.py` | 0.349 | 0.346 |
| `tests/common/test_validate.py` | 0.340 | 0.431 |
| `tests/common/test_exact_limit_field.py` | 0.340 | 0.263 |
| `tests/engineering_validation/pipe_sizing/test_property_based.py` | 0.338 | 0.004 |
| `tests/common/test_exact_limit_subsea.py` | 0.338 | 0.352 |

Table 3. Longest module collections in the full baseline. The first module to import a library pays its initial cost. The order changes with the file assignments.

## Where the time went

The default run marks just the riser repository-history rebuild as slow
through `scripts/ci/slow_tests.txt`. It cost 96.4 seconds on the default
baseline. The synthetic provenance cases still run by default.

The full runner had balanced the workers using times that excluded nightly
cases. The workflow sweep then ran at the end of a busy worker. With measured
full-file times, the sweep starts on its own worker. Worker times ranged
from 485.2 to 1,459.3 seconds before and 728.9 to 806.9 seconds after.
Peak worker collection rose from 6.46 to 12.85 seconds as the other three
workers took more files. To refresh the full weights after a run with
`--all`, use `python scripts/ci/full_suite.py refresh --all reports/full-suite`.
The one-second threshold controls which file weights are recorded. It has no
effect on selection.

The workflow audit imports the engine once before forking and shares its
reference list. Each input still gets a separate process. The large YAML
checks freeze earlier objects before parsing. The drilling-riser checks
share the case table and parsed links, copy mutable specifications and still
compare independent model builds. The report builder reads the template once
and hashes each input once per case. The fender tests reuse the report for
the same method. Registry and import checks share source scans, the atlas
tracer resolves each source path once, and the dispatcher test reaps its
child while the real termination check runs.

| Test module | Before (s) | After (s) |
|---|---:|---:|
| `workflows/test_unused_inputs_sweep_nightly.py` | 786.09 | 726.68 |
| `riser_capability/test_orcaflex_riser_provenance_evidence.py` | 107.12 | 66.54 |
| `solvers/orcaflex/test_model_catalogue.py` | 58.70 | 30.72 |
| `drilling_riser/test_generic_campaign.py` | 21.66 | 18.78 |
| `drilling_riser/test_generic_tension.py` | 17.28 | 3.81 |
| `contracts/test_runtime_dependencies.py` | 18.35 | 6.55 |
| `code_sensitivity/test_registry_coverage.py` | 8.45 | 4.66 |
| `parametric/test_atlas_source_trace.py` | 7.99 | 1.11 |
| `hydrodynamics/fender_design/test_report_every_method.py` | 16.62 | 15.72 |
| `scripts/test_dispatch_cfd_run.py` | 10.13 | 0.38 |

Table 4. Sum of setup, call and teardown times per changed test module in the run with nightly cases.

## Twenty slowest tests including nightly cases

| Test | Before (s) | After (s) |
|---|---:|---:|
| `workflows.test_unused_inputs_sweep_nightly::test_no_new_silent_input[platform-screen]` | 521.892 | 539.154 |
| `riser_capability.test_orcaflex_riser_provenance_evidence::test_repository_rows_matches_and_input_bytes_are_reproducible` | 106.425 | 66.080 |
| `solvers.orcaflex.test_model_catalogue::test_committed_page_is_fresh` | 58.626 | 30.634 |
| `solvers.orcaflex.test_legacy_library_preparation::test_committed_records_cover_models_and_match_manifest_digests` | 43.045 | 38.385 |
| `infrastructure.performance.test_load_testing.TestStressTestScenarios::test_sustained_load` | 30.055 | 30.053 |
| `scripts.test_check_include_targets::test_real_tree_matches_baseline` | 26.989 | 28.206 |
| `infrastructure.performance.test_load_testing.TestBasicLoadScenarios::test_computational_load` | 20.048 | 20.047 |
| `capabilities.test_generated_html_freshness::test_every_registered_page_is_byte_identical_to_its_generator` | 18.789 | 18.792 |
| `hydrodynamics.diffraction.test_column_pontoon_deck::test_assumed_geometry_labels_and_repeatable_outputs` | 18.766 | 17.443 |
| `docs.test_implementation_map::test_implementation_map_references` | 17.941 | 16.169 |
| `hydrodynamics.diffraction.test_column_pontoon_deck::test_column_deck_gdf_preserves_volume` | 17.449 | 17.668 |
| `test_public_name_hygiene::test_tracked_public_names` | 16.291 | 15.411 |
| `repo_structure.test_personal_name_hygiene::test_tracked_text_contains_no_personal_name` | 15.853 | 16.630 |
| `hydrodynamics.berth_mooring.test_report::test_reproducible_example_build` | 14.922 | 9.825 |
| `hydrodynamics.diffraction.test_fleet_decks::test_generate_fleet_decks_builds_and_skips` | 14.870 | 14.235 |
| `drilling_riser.test_generic_campaign.GenericCampaignTests::test_generated_models_and_repeatability` | 14.483 | 15.257 |
| `docs.test_implementation_map_families::test_supplemental_family_is_required[second-order-slow-drift-response]` | 14.458 | 14.555 |
| `hydrodynamics.hull_library.test_column_pontoon_form::test_rounded_columns_and_pontoons[1]` | 12.071 | 12.743 |
| `infrastructure.performance.test_load_testing.TestChaosEngineeringScenarios::test_resource_exhaustion_recovery` | 12.047 | 12.168 |
| `floating_wind.test_fowt_oc4::test_run_packages_written` | 11.684 | 13.290 |

Table 5. Baseline order by JUnit time with matching times after the changes. Names omit the leading `tests.`. A shared fixture is charged to the first case that uses it.

## Twenty slowest default tests

| Test | Before (s) | After (s) |
|---|---:|---:|
| `riser_capability.test_orcaflex_riser_provenance_evidence::test_repository_rows_matches_and_input_bytes_are_reproducible` | 96.434 | nightly |
| `contracts.test_runtime_dependencies::test_deferred_runtime_entries_are_declared_and_still_deferred` | 8.936 | 6.344 |
| `parametric.test_atlas_source_trace::test_response_runs_only_declared_or_excused_modules[fpso-mooring-full]` | 7.254 | 0.352 |
| `solvers.orcaflex.results_analysis.test_file_monitor::test_stop_and_restart_owns_tasks_and_executor` | 6.012 | 6.011 |
| `scripts.test_unit_borders::test_every_unit_change_at_a_call_border_is_reviewed` | 4.961 | 5.514 |
| `code_sensitivity.test_registry_coverage::test_every_multi_code_module_has_an_entry_or_a_pending_reason` | 4.067 | 4.339 |
| `code_sensitivity.test_registry_coverage::test_pending_reasons_are_stated_and_the_scan_finds_the_known_enums` | 4.002 | 0.000 |
| `wind_energy.test_wake_second_farm::test_no_direction_spread_reaches_the_horns_rev_error[jensen]` | 2.264 | 3.379 |
| `wind_energy.test_wake_second_farm::test_no_direction_spread_reaches_the_horns_rev_error[gaussian]` | 2.221 | 2.372 |
| `hydrodynamics.fender_design.test_report_every_method::test_report_states_both_ufc_f_readings[berthing_coefficient]` | 1.684 | 1.533 |
| `hydrodynamics.fender_design.test_report_every_method::test_generic_report_states_the_failed_checks_and_the_solved_crossing` | 1.614 | 0.002 |
| `hydrodynamics.fender_design.test_report_every_method::test_report_generated_for_every_method[eau]` | 1.598 | 1.607 |
| `hydrodynamics.fender_design.test_report_every_method::test_report_generated_for_every_method[ueda]` | 1.569 | 1.551 |
| `hydrodynamics.fender_design.test_report_every_method::test_report_generated_for_every_method[ufc]` | 1.562 | 1.663 |
| `hydrodynamics.fender_design.test_report_every_method::test_report_generated_for_every_method[rom]` | 1.539 | 1.651 |
| `solvers.orcaflex.modular_generator.test_wave_period_4954::test_committed_spec_period_key_matches_its_raw_export[reference]` | 1.539 | 1.435 |
| `hydrodynamics.fender_design.test_report_every_method::test_report_generated_for_every_method[bs6349]` | 1.527 | 1.536 |
| `naval_architecture.test_topside_study_example::test_committed_study_writes_both_families` | 1.502 | 1.562 |
| `hydrodynamics.fender_design.test_report_every_method::test_report_generated_for_every_method[pianc2002]` | 1.486 | 1.580 |
| `hydrodynamics.fender_design.test_report_every_method::test_report_generated_for_every_method[wg211]` | 1.482 | 1.390 |

Table 6. Baseline order in the default suite. The provenance rebuild runs in the nightly group and appears in Table 5.
