# Marine operations method inventory

This discovery supplement enumerates current direct-package definitions and
reconciles the envelope calculation with the historical implementation map.
Inventory is not numerical qualification. Sub-packages retain separate packs.

## Revision history

| Revision | Date | What changed and why |
|---|---|---|
| 1 | 2026-11-05 | Enumerate direct definitions, classify relations and check neutral documentation references to expose discovery gaps. |
| 2 | 2026-12-19 | Add `arps.py` (shared scalar Arps decline equations, #4814), which the inventory omitted, so the file and definition counts match the source AST. |
| 3 | 2026-12-19 | Update the line numbers of the files that import the shared limit comparison. The definitions and their relations are unchanged. |
| 4 | 2026-12-20 | Add `_checks.py` (shared input checks for the #5364 input sweep, PRO-59) and update the line numbers of `arps.py`, which now calls it. |
| 5 | 2026-12-23 | Add `dp_asog.py` (ASOG limit status, #3832) and `dp_capability.py` (DP capability polar by linear programming, #3929), which PR #5786 added without inventory rows. |
| 6 | 2026-12-24 | Update the line numbers of three `operation_envelope.py` helpers after the `plot_envelopes()` selection checks (#2768). The definitions and their relations are unchanged. |
| 7 | 2026-12-24 | Add `barge_environmental_loads.py`, `pretension_balance.py` (#5954) and `rudder_forces.py`, which merged without inventory rows; add the `arps.py` input check `_check` and its moved line numbers (#6124); correct the stated total, which still read 12 files and 75 definitions. |
| 8 | 2026-12-24 | Add `dp_capability_table.py` (table and CSV export of the DP capability polar, #3929). |
| 9 | 2026-12-24 | Add `dp_environment_loads.py` (environment loads per heading from coefficient tables for the DP capability polar, #3929). |
| 10 | 2026-12-24 | Add `dp_capability_number.py` (DP capability numbers on a caller's environment table, intact and worst-case failure, #3832). |
| 11 | 2026-12-24 | Add `dp_capability_plot.py` (polar plot of the DP capability polar, #3929). |
| 12 | 2026-12-24 | Replace the 10 `pretension_balance.py` rows with its 19 definitions after the rank-bound fix that follows #5954 (exact headings, proven rank upper bound, one SVD per free set); correct the stated total from 141 to 150. |
| 13 | 2026-12-24 | Add `dp_thrust_allocation.py` (quadratic thrust allocation, #6954) and the `dp_capability.py` helper `_program` with its moved line numbers, which #6954 merged without inventory rows; correct the stated total to 23 files and 152 definitions. |
| 14 | 2026-12-24 | Add the `dp_thrust_allocation.py` helper `_rate_rows` (rate limits on the thrust change, #3929) and the moved `allocate_thrust` line; correct the stated total to 153 definitions. |
| 15 | 2026-12-24 | Update the line numbers of the two `dp_capability_plot.py` definitions and three `operation_envelope.py` helpers after both plot functions began to check the output extension with the shared `common/figure_path.py` (after-merge read of #6919). The definitions and their relations are unchanged. |
| 16 | 2026-12-25 | Add the `dp_thrust_allocation.py` helper `_least_cost` and the moved `_rate_rows`, `allocate_thrust` and `dp_capability.py` lines (after-merge read of #7071: held thrusters and limits that are just met); add `floating_hosts.py` (floating host catalogue, #7304), which #7433 merged without inventory rows; correct the stated total to 24 files and 159 definitions. |
| 17 | 2026-12-25 | Add the `dp_thrust_allocation.py` helper `_frank_wolfe` (least cost in the last widened pass when SLSQP fails) and the moved `_rate_rows`, `_least_cost` and `allocate_thrust` lines (after-merge read of #7632); correct the stated total to 160 definitions. |
| 18 | 2026-12-26 | Add `response_evidence` for RAO conventions and out-of-band sensitivity (#2768). Refresh envelope line numbers and include the missing `floating_hosts.py` check from #8410. |
| 19 | 2026-12-26 | Refresh thrust allocation lines after aligning the feasibility and cost constraints (#8154). |
| 20 | 2026-12-27 | Add `alpha_factor.py` (wave alpha factor table selection, #2769); correct the stated total to 25 files and 163 definitions. |
| 21 | 2026-12-30 | Add the `operation_envelope.py` helpers `_select_alpha`, `_alpha_source` and `_qualification` (the envelope calls the DNV-OS-H101 alpha selector, #6760) and the moved envelope lines; refresh the three `batch_envelope.py` lines that had drifted by one on main; correct the stated total to 166 definitions. |
| 22 | 2026-12-30 | Refresh definition lines after the marine screening and monitoring corrections. |
| 23 | 2026-12-31 | Add the `dp_capability_table.py` run manifest `run_manifest`, its writer `write_run_manifest` and helpers `_version` and `_file_record` (#3929), and the moved table lines; correct the stated total to 170 definitions. The writer refuses a path that is a recorded output and validates the redundancy groups before it opens the path. |
| 24 | 2027-01-01 | Add the jack-up rig move sheet, tide windows and shared equilibrium calculation. |

## Evidence and search scope

Inventory revision: `aa96c303e1971317995b0aed3727847942fd5d5a`.
The Python sources and implementation map are unchanged by this supplement.
Line numbers below identify `def` statements at this revision; decorators and
automatically generated dataclass methods are excluded. Private functions,
properties, class methods and nested definitions are included. No discovered
calculation is imported or executed for discovery.

The [original pack](agent-pack.md), sections 6 and 9–10, retains its exact
failure sweep, three map search signals, documentation discovery pattern,
original discovery revision, map revision and embedded data revision. Its
141-row wave-spectra inventory and two direct-package rows are historical
evidence, not a count of today's files or a completeness claim for today's code.
The map's embedded revision remains `270c8759c374b67a7f032953e7fcdb14e0224461`.

Additional discovery commands, without changing those historical expressions:

```bash
rg --files src/digitalmodel/marine_ops -g '*.py'
rg -n '^ *(async )?def |^ *class ' src/digitalmodel/marine_ops/*.py
rg -n 'compute_response_spectrum|spectral_moments|significant_amplitude|jonswap|crane_tip_raos|heading_column|np\.interp' src/digitalmodel/marine_ops/*.py
```

The first command includes sub-packages for boundary inspection; only the
non-recursive `*.py` selection contributes to the tables. The acceptance test
uses Python AST traversal to include definitions nested inside control flow,
which a line search alone cannot reliably associate with enclosing scopes.

## Relation definitions

Relations describe implementation structure, not validated numerical equivalence:
`independent` identifies a local calculation or decision algorithm; `wrapper`
identifies an adapter or delegating interface; `helper` identifies validation,
lookup, interpolation, serialization or presentation support. Local quadrature,
coverage and heading rules are helpers in the envelope method, not additional
independent envelope solvers. A wrapper may add validation or aggregation.

The last column records the historical map's relation separately from this
structural classification. `not mapped` means no direct definition row in that
map; it does not mean the method is absent or qualified. For example,
`_significant_response` delegates to seakeeping functions although the historical
wave-spectra map labels it independent. No copy relationship is asserted without
source comparison. Formal registration of missing families remains open.

## Direct files

| File | Definition count |
|---|---|
| `__init__.py` | 0 |
| `_checks.py` | 5 |
| `alpha_factor.py` | 1 |
| `arps.py` | 4 |
| `barge_environmental_loads.py` | 10 |
| `batch_envelope.py` | 3 |
| `dp_asog.py` | 4 |
| `dp_capability.py` | 10 |
| `dp_capability_number.py` | 8 |
| `dp_capability_plot.py` | 2 |
| `dp_capability_table.py` | 7 |
| `dp_environment_loads.py` | 5 |
| `dp_thrust_allocation.py` | 4 |
| `envelope_numerics.py` | 9 |
| `failure_sequence.py` | 5 |
| `floating_hosts.py` | 6 |
| `jackup_failure_sequence.py` | 16 |
| `jackup_inputs.py` | 8 |
| `jackup_rig_move.py` | 7 |
| `jackup_screening.py` | 7 |
| `operation_envelope.py` | 18 |
| `preload_sequence.py` | 7 |
| `preload_tide.py` | 5 |
| `pretension_balance.py` | 19 |
| `response_benchmark.py` | 3 |
| `rudder_forces.py` | 7 |
| `self_elevating_monitoring.py` | 3 |

Total: 27 direct files and 183 explicit definitions.

## Direct definitions

File names are relative to `src/digitalmodel/marine_ops/`. Each symbol and line
is checked against the source AST, including nested local functions and classes.

| File | Symbol | Line | Method family / role | Structural relation | Historical map disposition |
|---|---|---|---|---|---|
| `_checks.py` | `finite` | 8 | Input checks | helper | not mapped |
| `_checks.py` | `positive` | 15 | Input checks | helper | not mapped |
| `_checks.py` | `non_negative` | 22 | Input checks | helper | not mapped |
| `_checks.py` | `fraction` | 29 | Input checks | helper | not mapped |
| `_checks.py` | `finite_all` | 36 | Input checks | helper | not mapped |
| `alpha_factor.py` | `wave_alpha_factor` | 43 | alpha factor table selection | independent | not mapped |
| `arps.py` | `_check` | 18 | Arps decline equations | helper | not mapped |
| `arps.py` | `_log_decline` | 26 | Arps decline equations | helper | not mapped |
| `arps.py` | `arps_rate` | 33 | Arps decline equations | independent | not mapped |
| `arps.py` | `arps_cumulative` | 39 | Arps decline equations | independent | not mapped |
| `barge_environmental_loads.py` | `_nonneg` | 47 | barge wind/current loads and heel | helper | not mapped |
| `barge_environmental_loads.py` | `abs_wind_pressure` | 53 | barge wind/current loads and heel | independent | not mapped |
| `barge_environmental_loads.py` | `drag_force` | 62 | barge wind/current loads and heel | independent | not mapped |
| `barge_environmental_loads.py` | `exposed_current_area` | 68 | barge wind/current loads and heel | independent | not mapped |
| `barge_environmental_loads.py` | `force_at_heading` | 74 | barge wind/current loads and heel | helper | not mapped |
| `barge_environmental_loads.py` | `resultant_force` | 79 | barge wind/current loads and heel | helper | not mapped |
| `barge_environmental_loads.py` | `block_displaced_volume` | 84 | barge wind/current loads and heel | independent | not mapped |
| `barge_environmental_loads.py` | `waterplane_transverse_inertia` | 92 | barge wind/current loads and heel | independent | not mapped |
| `barge_environmental_loads.py` | `metacentric_radius` | 100 | barge wind/current loads and heel | independent | not mapped |
| `barge_environmental_loads.py` | `heel_angle_deg` | 107 | barge wind/current loads and heel | independent | not mapped |
| `batch_envelope.py` | `allowable_hs_table` | 61 | batch spectral envelope | independent | not mapped |
| `batch_envelope.py` | `_criterion_component` | 145 | batch spectral envelope | helper | not mapped |
| `batch_envelope.py` | `_cell` | 186 | batch spectral envelope | helper | not mapped |
| `dp_asog.py` | `AsogLimit.__post_init__` | 50 | ASOG limit status | helper | not mapped |
| `dp_asog.py` | `AsogLimit.status` | 66 | ASOG limit status | independent | not mapped |
| `dp_asog.py` | `evaluate_asog` | 86 | ASOG limit status | independent | not mapped |
| `dp_asog.py` | `shared_failure_modes` | 117 | ASOG limit status | independent | not mapped |
| `dp_capability.py` | `Thruster.__post_init__` | 83 | DP capability polar | helper | not mapped |
| `dp_capability.py` | `Thruster.allowed_wedges` | 101 | DP capability polar | helper | not mapped |
| `dp_capability.py` | `_load` | 162 | DP capability polar | helper | not mapped |
| `dp_capability.py` | `_program` | 173 | DP capability polar | helper | not mapped |
| `dp_capability.py` | `_solve` | 231 | DP capability polar | independent | not mapped |
| `dp_capability.py` | `_check_balance` | 241 | DP capability polar | helper | not mapped |
| `dp_capability.py` | `capability_polar` | 259 | DP capability polar | independent | not mapped |
| `dp_capability.py` | `_no_thrust_point` | 338 | DP capability polar | helper | not mapped |
| `dp_capability.py` | `failure_groups` | 354 | DP capability polar | helper | not mapped |
| `dp_capability.py` | `worst_case_failure_polar` | 369 | DP capability polar | wrapper | not mapped |
| `dp_capability_number.py` | `_zero` | 43 | DP capability number | helper | not mapped |
| `dp_capability_number.py` | `_table` | 47 | DP capability number | helper | not mapped |
| `dp_capability_number.py` | `_numbers` | 66 | DP capability number | independent | not mapped |
| `dp_capability_number.py` | `_numbers.fixed` | 72 | DP capability number | helper | not mapped |
| `dp_capability_number.py` | `_check` | 87 | DP capability number | helper | not mapped |
| `dp_capability_number.py` | `capability_numbers` | 97 | DP capability number | wrapper | not mapped |
| `dp_capability_number.py` | `worst_case_capability_numbers` | 114 | DP capability number | wrapper | not mapped |
| `dp_capability_number.py` | `_rank` | 145 | DP capability number | helper | not mapped |
| `dp_capability_plot.py` | `polar_curves` | 37 | DP capability polar | independent | not mapped |
| `dp_capability_plot.py` | `plot_capability_polar` | 74 | DP capability polar | wrapper | not mapped |
| `dp_capability_table.py` | `_ratio` | 51 | DP capability polar | helper | not mapped |
| `dp_capability_table.py` | `polar_rows` | 60 | DP capability polar | independent | not mapped |
| `dp_capability_table.py` | `write_polar_csv` | 110 | DP capability polar | wrapper | not mapped |
| `dp_capability_table.py` | `_version` | 127 | DP capability polar | helper | not mapped |
| `dp_capability_table.py` | `_file_record` | 134 | DP capability polar | helper | not mapped |
| `dp_capability_table.py` | `run_manifest` | 145 | DP capability polar | helper | not mapped |
| `dp_capability_table.py` | `write_run_manifest` | 225 | DP capability polar | wrapper | not mapped |
| `dp_environment_loads.py` | `coefficient_load` | 32 | DP capability polar | independent | not mapped |
| `dp_environment_loads.py` | `coefficient_load.load` | 54 | DP capability polar | helper | not mapped |
| `dp_environment_loads.py` | `combined_load` | 61 | DP capability polar | helper | not mapped |
| `dp_environment_loads.py` | `combined_load.load` | 68 | DP capability polar | helper | not mapped |
| `dp_environment_loads.py` | `environment_loads` | 77 | DP capability polar | wrapper | not mapped |
| `dp_thrust_allocation.py` | `_rate_rows` | 74 | DP thrust allocation | helper | not mapped |
| `dp_thrust_allocation.py` | `_least_cost` | 122 | DP thrust allocation | helper | not mapped |
| `dp_thrust_allocation.py` | `_frank_wolfe` | 210 | DP thrust allocation | helper | not mapped |
| `dp_thrust_allocation.py` | `allocate_thrust` | 249 | DP thrust allocation | independent | not mapped |
| `envelope_numerics.py` | `positive` | 12 | envelope validation and quadrature | helper | not mapped |
| `envelope_numerics.py` | `finite_grid` | 17 | envelope validation and quadrature | helper | not mapped |
| `envelope_numerics.py` | `validate_operation` | 27 | envelope validation and quadrature | helper | not mapped |
| `envelope_numerics.py` | `validate_component` | 44 | envelope validation and quadrature | helper | not mapped |
| `envelope_numerics.py` | `integrate` | 65 | envelope validation and quadrature | wrapper | not mapped |
| `envelope_numerics.py` | `spectrum` | 69 | envelope validation and quadrature | helper | not mapped |
| `envelope_numerics.py` | `extrapolated_fraction` | 102 | envelope validation and quadrature | helper | not mapped |
| `envelope_numerics.py` | `heading_column` | 133 | envelope validation and quadrature | helper | not mapped |
| `envelope_numerics.py` | `response_evidence` | 151 | envelope validation and quadrature | helper | not mapped |
| `failure_sequence.py` | `FailureMode.utilization` | 28 | failure threshold ranking | helper | not mapped |
| `failure_sequence.py` | `FailureSequence.ordered` | 60 | failure threshold ranking | helper | not mapped |
| `failure_sequence.py` | `FailureSequence.governing` | 66 | failure threshold ranking | helper | not mapped |
| `failure_sequence.py` | `_number` | 79 | failure threshold ranking | helper | not mapped |
| `failure_sequence.py` | `rank_failures` | 85 | failure threshold ranking | independent | not mapped |
| `floating_hosts.py` | `load_hosts` | 52 | floating host catalogue | independent | not mapped |
| `floating_hosts.py` | `_check_reread` | 110 | floating host catalogue | helper | not mapped |
| `floating_hosts.py` | `_positive` | 145 | floating host catalogue | helper | not mapped |
| `floating_hosts.py` | `_sea_states` | 158 | floating host catalogue | helper | not mapped |
| `floating_hosts.py` | `_tag` | 172 | floating host catalogue | helper | not mapped |
| `floating_hosts.py` | `expand_cases` | 176 | floating host catalogue | independent | not mapped |
| `jackup_failure_sequence.py` | `_assumed` | 29 | jack-up failure screening | helper | not mapped |
| `jackup_failure_sequence.py` | `JackupInputs.__post_init__` | 80 | jack-up failure screening | helper | not mapped |
| `jackup_failure_sequence.py` | `JackupInputs.assumptions` | 97 | jack-up failure screening | helper | not mapped |
| `jackup_failure_sequence.py` | `member_capacity` | 112 | jack-up failure screening | independent | not mapped |
| `jackup_failure_sequence.py` | `_check_state` | 146 | jack-up failure screening | helper | not mapped |
| `jackup_failure_sequence.py` | `punch_consequence` | 155 | jack-up failure screening | independent | not mapped |
| `jackup_failure_sequence.py` | `screen_jackup` | 216 | jack-up failure screening | independent | not mapped |
| `jackup_failure_sequence.py` | `screen_jackup.ballast` | 265 | jack-up failure screening | helper | not mapped |
| `jackup_failure_sequence.py` | `screen_jackup.path` | 268 | jack-up failure screening | helper | not mapped |
| `jackup_failure_sequence.py` | `screen_jackup.compression` | 285 | jack-up failure screening | helper | not mapped |
| `jackup_failure_sequence.py` | `screen_jackup.holding` | 288 | jack-up failure screening | helper | not mapped |
| `jackup_failure_sequence.py` | `screen_jackup.leg_moment` | 291 | jack-up failure screening | helper | not mapped |
| `jackup_failure_sequence.py` | `screen_jackup.chord_demand` | 295 | jack-up failure screening | helper | not mapped |
| `jackup_failure_sequence.py` | `screen_jackup.brace_demand` | 302 | jack-up failure screening | helper | not mapped |
| `jackup_failure_sequence.py` | `screen_jackup.add` | 310 | jack-up failure screening | helper | not mapped |
| `jackup_failure_sequence.py` | `screen_jackup.triggered` | 355 | jack-up failure screening | helper | not mapped |
| `jackup_inputs.py` | `frozen_inputs` | 20 | input evidence and extremes | helper | not mapped |
| `jackup_inputs.py` | `observation_summary` | 31 | input evidence and extremes | helper | not mapped |
| `jackup_inputs.py` | `query_public_inputs` | 64 | input evidence and extremes | helper | not mapped |
| `jackup_inputs.py` | `gumbel_return_levels` | 100 | input evidence and extremes | independent | not mapped |
| `jackup_inputs.py` | `_replayed_annual_maxima` | 135 | input evidence and extremes | helper | not mapped |
| `jackup_inputs.py` | `_replayed_annual_maxima.ExtractClient.stream_lines` | 154 | input evidence and extremes | helper | not mapped |
| `jackup_inputs.py` | `frozen_annual_maxima` | 180 | input evidence and extremes | helper | not mapped |
| `jackup_inputs.py` | `frozen_environment` | 197 | input evidence and extremes | helper | not mapped |
| `jackup_rig_move.py` | `rack_phase` | 48 | jack-up rig move | independent | not mapped |
| `jackup_rig_move.py` | `hull_elevation_cd_m` | 109 | jack-up rig move | independent | not mapped |
| `jackup_rig_move.py` | `_stage` | 116 | jack-up rig move | helper | not mapped |
| `jackup_rig_move.py` | `_contact` | 128 | jack-up rig move | helper | not mapped |
| `jackup_rig_move.py` | `_contact.at` | 131 | jack-up rig move | helper | not mapped |
| `jackup_rig_move.py` | `_reactions` | 187 | jack-up rig move | helper | not mapped |
| `jackup_rig_move.py` | `jackup_rig_move` | 201 | jack-up rig move | independent | not mapped |
| `jackup_screening.py` | `_signed_finite` | 23 | static jack-up equilibrium | helper | not mapped |
| `jackup_screening.py` | `StaticScreen.admissible` | 40 | static jack-up equilibrium | helper | not mapped |
| `jackup_screening.py` | `StaticScreen.failing_checks` | 45 | static jack-up equilibrium | helper | not mapped |
| `jackup_screening.py` | `three_leg_equilibrium` | 52 | static jack-up equilibrium | independent | not mapped |
| `jackup_screening.py` | `screen_three_leg_unit` | 87 | static jack-up equilibrium | independent | not mapped |
| `jackup_screening.py` | `environmental_actions` | 134 | static jack-up equilibrium | independent | not mapped |
| `jackup_screening.py` | `static_operating_envelope` | 197 | static jack-up equilibrium | independent | not mapped |
| `operation_envelope.py` | `jackup_operating_envelope` | 52 | static jack-up envelope adapter | wrapper | not mapped |
| `operation_envelope.py` | `available_operations` | 135 | vessel spectral envelope | helper | not mapped |
| `operation_envelope.py` | `resolve_operation` | 139 | vessel spectral envelope | helper | not mapped |
| `operation_envelope.py` | `EnvelopePoint.hs_forecast_limit_m` | 162 | result lookup and serialization | wrapper | not mapped |
| `operation_envelope.py` | `EnvelopeResult.require_valid_points` | 177 | result lookup and serialization | helper | not mapped |
| `operation_envelope.py` | `EnvelopeResult.require_evaluated` | 193 | result lookup and serialization | helper | not mapped |
| `operation_envelope.py` | `EnvelopeResult.hs_limit_at` | 198 | result lookup and serialization | helper | not mapped |
| `operation_envelope.py` | `EnvelopeResult.to_dict` | 205 | result lookup and serialization | helper | not mapped |
| `operation_envelope.py` | `operation_envelope` | 231 | vessel spectral envelope | independent | wave-spectra / independent |
| `operation_envelope.py` | `_select_alpha` | 302 | operation alpha selection | wrapper | not mapped |
| `operation_envelope.py` | `_alpha_source` | 315 | operation alpha selection | helper | not mapped |
| `operation_envelope.py` | `_qualification` | 336 | operation alpha selection | helper | not mapped |
| `operation_envelope.py` | `_evaluate_point` | 356 | vessel spectral envelope | helper | not mapped |
| `operation_envelope.py` | `envelope_for_operations` | 379 | operation selection and aggregation | wrapper | not mapped |
| `operation_envelope.py` | `plot_envelopes` | 408 | envelope presentation | helper | not mapped |
| `operation_envelope.py` | `_component_for` | 462 | RAO selection and interpolation | helper | not mapped |
| `operation_envelope.py` | `_rao_by_heading` | 466 | RAO selection and interpolation | helper | not mapped |
| `operation_envelope.py` | `_significant_response` | 480 | vessel spectral envelope | wrapper | wave-spectra / independent |
| `preload_sequence.py` | `_decimal_input` | 29 | preload history screening | helper | not mapped |
| `preload_sequence.py` | `PreloadCriteria.validate` | 84 | preload history screening | helper | not mapped |
| `preload_sequence.py` | `_validate_history` | 135 | preload history screening | helper | not mapped |
| `preload_sequence.py` | `_planned_depth` | 161 | preload history screening | helper | not mapped |
| `preload_sequence.py` | `_settlement_rate` | 173 | preload history screening | helper | not mapped |
| `preload_sequence.py` | `_hold_evidence` | 192 | preload history screening | helper | not mapped |
| `preload_sequence.py` | `screen_preload_sequence` | 216 | preload history screening | independent | not mapped |
| `preload_tide.py` | `HarmonicTide.turning_points` | 24 | jack-up preload tide | helper | not mapped |
| `preload_tide.py` | `HarmonicTide.turning_points.endpoint` | 38 | jack-up preload tide | helper | not mapped |
| `preload_tide.py` | `preload_window` | 78 | jack-up preload tide | independent | not mapped |
| `preload_tide.py` | `preload_window.crossing` | 107 | jack-up preload tide | helper | not mapped |
| `preload_tide.py` | `preload_window.crossing.phase` | 114 | jack-up preload tide | helper | not mapped |
| `pretension_balance.py` | `_headings` | 58 | mooring pretension balance | helper | not mapped |
| `pretension_balance.py` | `_matrix` | 87 | mooring pretension balance | helper | not mapped |
| `pretension_balance.py` | `_rank` | 127 | mooring pretension balance | helper | not mapped |
| `pretension_balance.py` | `_cross_zero` | 144 | mooring pretension balance | helper | not mapped |
| `pretension_balance.py` | `_RankBound.__init__` | 189 | mooring pretension balance | helper | not mapped |
| `pretension_balance.py` | `_RankBound.upper` | 198 | mooring pretension balance | helper | not mapped |
| `pretension_balance.py` | `_RankBound._upper` | 206 | mooring pretension balance | helper | not mapped |
| `pretension_balance.py` | `_RankBound.lost` | 232 | mooring pretension balance | helper | not mapped |
| `pretension_balance.py` | `_independent_rows` | 242 | mooring pretension balance | helper | not mapped |
| `pretension_balance.py` | `_Kept.__init__` | 272 | mooring pretension balance | helper | not mapped |
| `pretension_balance.py` | `_Kept.project` | 283 | mooring pretension balance | helper | not mapped |
| `pretension_balance.py` | `_Kept.multipliers` | 287 | mooring pretension balance | helper | not mapped |
| `pretension_balance.py` | `_scipy` | 292 | mooring pretension balance | wrapper | not mapped |
| `pretension_balance.py` | `_gekko` | 319 | mooring pretension balance | wrapper | not mapped |
| `pretension_balance.py` | `_stationary` | 336 | mooring pretension balance | helper | not mapped |
| `pretension_balance.py` | `_nearest` | 363 | mooring pretension balance | independent | not mapped |
| `pretension_balance.py` | `balance_pretension` | 416 | mooring pretension balance | independent | not mapped |
| `pretension_balance.py` | `balance_pretension.unbalance` | 471 | mooring pretension balance | helper | not mapped |
| `pretension_balance.py` | `balance_pretension.balanced` | 475 | mooring pretension balance | helper | not mapped |
| `response_benchmark.py` | `ReferenceIntake.intake_complete` | 68 | benchmark evidence intake | helper | not mapped |
| `response_benchmark.py` | `inspect_response_reference` | 73 | benchmark evidence intake | helper | not mapped |
| `response_benchmark.py` | `_present` | 121 | benchmark evidence intake | helper | not mapped |
| `rudder_forces.py` | `rudder_area_estimate` | 48 | rudder force and yaw moment | independent | not mapped |
| `rudder_forces.py` | `composite_area_centroid` | 56 | rudder force and yaw moment | helper | not mapped |
| `rudder_forces.py` | `speed_through_water` | 66 | rudder force and yaw moment | helper | not mapped |
| `rudder_forces.py` | `rudder_force` | 72 | rudder force and yaw moment | independent | not mapped |
| `rudder_forces.py` | `rudder_normal_force` | 86 | rudder force and yaw moment | independent | not mapped |
| `rudder_forces.py` | `rudder_transverse_force` | 91 | rudder force and yaw moment | independent | not mapped |
| `rudder_forces.py` | `yaw_moment` | 97 | rudder force and yaw moment | independent | not mapped |
| `self_elevating_monitoring.py` | `AlertRule.__post_init__` | 194 | monitoring alerts | helper | not mapped |
| `self_elevating_monitoring.py` | `evaluate` | 218 | monitoring alerts | independent | not mapped |
| `self_elevating_monitoring.py` | `synthetic_cases` | 279 | monitoring alerts | helper | not mapped |

## Upstream and adjacent relations

Consumers use `file:symbol` relative to the direct package. Targets use
repository-relative paths and qualified Python symbols. `delegates` records a
call route (indirect where stated), `independent` records a distinct adjacent
algorithm, and `wrapper` records an adapter. All target definitions resolve in
the inventory revision. These rows cover the envelope route; they are not a
repository-wide dependency graph for the other direct modules.

| Consumer | Target file | Target symbol | Relation | Evidence / consequence |
|---|---|---|---|---|
| `envelope_numerics.py:spectrum` | `src/digitalmodel/hydrodynamics/wave_spectra.py` | `WaveSpectra.jonswap` | delegates | Calls spectra.jonswap with a peak-scaled grid; adds captured-variance screening. |
| `envelope_numerics.py:spectrum` | `src/digitalmodel/hydrodynamics/wave_spectra.py` | `WaveSpectra._normalize_to_significant_height` | delegates | Indirect through jonswap; normalization is upstream, not a separate local implementation. |
| `envelope_numerics.py:spectrum` | `src/digitalmodel/hydrodynamics/wave_spectra.py` | `WaveSpectra.spectral_moment` | delegates | Indirect through normalization; upstream trapezoidal moment calculation. |
| `operation_envelope.py:_significant_response` | `src/digitalmodel/hydrodynamics/seakeeping.py` | `compute_response_spectrum` | delegates | Calls the shared magnitude-squared response product. |
| `operation_envelope.py:_significant_response` | `src/digitalmodel/hydrodynamics/seakeeping.py` | `spectral_moments` | delegates | Calls the shared response integration at order zero. |
| `operation_envelope.py:_significant_response` | `src/digitalmodel/hydrodynamics/seakeeping.py` | `significant_amplitude` | delegates | Calls the shared significant single-amplitude conversion. |
| `batch_envelope.py:_criterion_component` | `src/digitalmodel/marine_ops/installation/crane_tip_motion.py` | `crane_tip_raos` | wrapper | Adapts phase-aware point transfer and derivative response magnitudes for table criteria. |
| `operation_envelope.py:operation_envelope` | `src/digitalmodel/marine_ops/installation/operability.py` | `hs_limit_for_criterion` | independent | Adjacent discrete Hs search; the vessel envelope uses linear closed-form scaling and does not call this search. |
| `operation_envelope.py:operation_envelope` | `src/digitalmodel/drilling_riser/operability.py` | `significant_wave_height_limit` | independent | Adjacent scalar scaling; response conventions and interchangeability are not established. |
| `operation_envelope.py:_evaluate_point` | `src/digitalmodel/marine_ops/batch_envelope.py` | `_cell` | independent | Separate criterion loops reuse coverage and response helpers; batch output retains each requested heading. |
| `operation_envelope.py:_select_alpha` | `src/digitalmodel/marine_ops/alpha_factor.py` | `wave_alpha_factor` | delegates | Calls the tabulated wave alpha selection when both selection inputs are given. |
| `operation_envelope.py:jackup_operating_envelope` | `src/digitalmodel/marine_ops/jackup_screening.py` | `static_operating_envelope` | wrapper | Delegates sampled static admissibility; no vessel RAO or spectral criteria are applied. |

`_rao_by_heading` sorts frequency samples and calls `numpy.interp` with held
edges; `heading_column` selects a bounded circular nearest heading, without
heading interpolation. `extrapolated_fraction` adds a held-edge response-moment
coverage check. `EnvelopeResult.hs_limit_at` is result lookup, not spectral
interpolation; `to_dict` and `plot_envelopes` are presentation consumers. These
relations distinguish the previously unclassified helper families from the two
historical wave-spectra rows.

## Public documentation locators

These neutral repository references were checked for existence on 2026-11-05;
the acceptance test repeats that check without network access. They document
the current calculation, API selection and adjacent methods. They are
not a reconstruction of the withheld source, nor proof of its provenance.
No restricted title, original locator or derived content is published.

| Purpose | Repository-relative locator | Locator status |
|---|---|---|
| `Envelope equations and numerical contracts` | `src/digitalmodel/marine_ops/docs/envelope-basis.md` | checked in repository |
| `Current envelope API and historical discovery` | `src/digitalmodel/marine_ops/docs/agent-pack.md` | checked in repository |
| `Batch criteria, point transfer and table output` | `src/digitalmodel/marine_ops/docs/batch-allowable-hs.md` | checked in repository |
| `Independent response evidence intake limits` | `src/digitalmodel/marine_ops/docs/response-benchmark-basis.md` | checked in repository |
| `Installation scope and qualification boundary` | `src/digitalmodel/marine_ops/installation/docs/agent-pack.md` | checked in repository |
| `Historical method-map discovery contract` | `docs/registry/implementation-map.md` | checked in repository |

## Remaining mapping gaps and limits

Withheld discovery source: unresolved. A public-neutral equivalent with matching
content and provenance has not been established. The references above support
navigation for current public code only; the original discovery row remains
withheld. No restricted source is renamed or guessed.

Only two direct definitions occur in the historical wave-spectra map. Missing
registry entries include envelope validation, criterion aggregation, RAO
selection/interpolation, coverage, result lookup/presentation and the newer
batch, failure-ranking, jack-up, preload, monitoring, input-evidence, DP,
Arps decline, barge load and heel, pretension balance and rudder force methods.
Their structural relations are enumerated here; formal registry family IDs,
repository-wide candidate reconciliation and numerical equivalence are not
established. The historical registry is not regenerated in this bounded update.
The maintainers record remaining mapping decisions under issue #2770.

No numerical API, screening criterion, source entitlement, standards compliance,
physical benchmark qualification or engineering approval is changed by this
inventory. Source existence, an AST match and a mapped relation establish
discoverability only.

## Continual improvement

Keep the method inventory and the implementation map aligned as new calculation families are reviewed.
