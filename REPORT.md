# DM-4 · Domain shard timings

All 22 domain pytest commands in `.claude/quality-gates.yaml` now request `--durations=30 --durations-min=0`. The zero threshold keeps fast entries visible in quiet logs. Pytest ranks setup, call and teardown phases, so a test can appear more than once. A shard with fewer than 30 recorded phases prints all of them.

Both the PR matrix and the nightly sweep read these commands directly. The OrcaFlex retry preserves both flags. The `tests-all` aggregate only prints a completion message. The advisory fast gate runs its own file selection in one process.

The existing `slow` registration in the active `pytest.ini` now reads “takes 5 s or more; deselected by the PR fast lane, run nightly”. This change documents the marker. Implementing lane selection is outside DM-4. No test received a new marker.

## Compatibility and assertion accounting

- The sweep-parity test now checks the timing flags in both resolved commands for each domain. The added check failed for all 22 domains before the gate edit.
- The orphan-test inventory and the report-evidence audit each parse pytest arguments independently. The former rejected the new flag and the latter changed 19 literal commands to unknown. Both readers now recognize the two exact reporting options. Regression coverage uses the existing inventory fixture and one additional report-audit parameter case.
- Comparing the original and final commands yielded the same orphan-inventory file set for every shard. The report-evidence parser returned the same paths, classification and reason for all 22 commands (19 literal, 3 already unknown). Removing the two added arguments restored the entire original parsed gate configuration.
- No tests or assertions were deleted, moved, weakened or skipped by this change.

## Measurements

Each touched test file ran separately before and after its change with the following command. Times are pytest-reported elapsed seconds from single local runs using Python 3.12.15 and pytest 8.4.2. The results measure the verification files only.

```sh
PYTHONPATH="$PWD/src:$PWD" uv run --no-project --offline --python "$TEST_PYTHON" \
  python -m pytest "$TEST_FILE" --durations=0 -p no:cacheprovider -p no:randomly -p no:sugar -q
```

| Test file | Before | After | Failures after |
| --- | ---: | ---: | ---: |
| `tests/workflows/test_sweep_parity.py` | 22 passed in 1.55 s | 22 passed in 1.46 s | 0 |
| `tests/scripts/test_orphan_tests.py` | 21 passed in 9.80 s | 21 passed in 10.58 s | 0 |
| `tests/reporting/test_report_evidence_audit.py` | 95 passed in 0.75 s | 96 passed in 0.87 s | 0 |

`TEST_PYTHON` points to an existing test environment. The local runs used an isolated temporary directory and uv cache. Each added regression check was also observed failing against its original reader or command.

## CI and workflow verification

| Local run | Passed | Failed | Skipped | Expected failures | Elapsed |
| --- | ---: | ---: | ---: | ---: | ---: |
| All 21 files in the PR workflow’s “Run harness tests” step | 1,184 | 0 | 8 | 2 | 264.93 s |
| Additional domain-registration and pytest selection contracts listed below | 139 | 0 | 0 | 0 | 36.74 s |
| Citations shard using the configured pytest arguments | 144 | 0 | 0 | 0 | 3.43 s |

The full harness includes domain detection, reporting registration, shard retries, gate validation and PR/nightly parity. The final versions of the touched test files also passed individually as recorded above. The citations log ended with a `slowest 30 durations` section containing exactly 30 timing rows and the pytest result. The local shard check used the installed environment and added `-p no:cacheprovider`.

Pytest’s marker listing showed the exact new description. Strict collection with `-m slow` on `tests/orcawave/test_drift_force_variance.py` selected both existing slow tests and deselected nine others.

<details>
<summary>Additional registration and selection test targets (139 passed)</summary>

```text
tests/asset_integrity/hull_wastage_screen/test_workflow.py::test_focused_file_is_owned_and_in_ci_command
tests/drilling_riser/global_model/test_parallel_runner.py::test_shared_qa_controls_select_both_consumer_shards
tests/hydrodynamics/river_currents/test_ci_gate.py
tests/hydrodynamics/test_low_frequency_campaign.py::test_campaign_is_collected_by_diffraction_ci_domain
tests/hydrodynamics/test_wavespectra_adapter.py::test_wavespectra_command_guard_rejects_disabled_gate
tests/hydrodynamics/test_wavespectra_adapter.py::test_wavespectra_adapter_runs_in_hydrodynamics_ci
tests/marine_ops/fowt_quasi_static/test_dependencies.py::test_ci_domain_enrols_the_suite_and_installs_the_solver_extra
tests/marine_ops/test_envelope_coverage.py::test_hosted_gate_and_domain_map_include_all_envelope_tests
tests/motion_forecast/test_documented_sources.py::test_hosted_shard_runs_documented_motion_root
tests/repo_structure/test_repo_structure_contract.py::test_structure_tests_run_in_contracts_domain
tests/riser_capability/test_database_register.py::test_all_register_dependencies_select_subsea
tests/riser_capability/test_riser_inventory.py::test_inventory_paths_are_owned_and_executed_by_the_subsea_gate
tests/riser_configuration_screen/test_regressions.py::test_screen_tests_have_one_hosted_domain
tests/riser_fatigue/test_module_report.py::test_ci_subsea_command_collects_the_report_suite
tests/scripts/test_cfd_python_install.py::test_solver_quality_gate_installs_cfd_runtime
tests/scripts/test_conflict_marker_ci_routing.py
tests/scripts/test_example_ci_policy.py
tests/solvers/smoke/test_ci_registration.py
tests/subsea/test_analytical_riser_regression.py::test_regression_changes_select_covered_ci_domain
tests/subsea/test_analytical_riser_regression.py::test_existing_subsea_gate_collects_regression_suite
tests/unit/hydrodynamics/test_rectangular_drag_elements.py::test_rectangular_suite_runs_in_hydrodynamics_shard
tests/scripts/test_pytest_selection_calibration.py
```

</details>

Hosted GitHub Actions, its Python 3.11 environment and the remaining full domain suites were not run. The local timings do not establish a change in hosted runtime. The changes and this handoff are uncommitted on `ci/test-time-dm4-durations` at `d87ca8b4`.

[Owner plan on fleet-ops #577](https://github.com/vamseeachanta/fleet-ops/issues/577#issuecomment-7151517046)
