# Fail-open audit · subsea and structural calculations · 22 December 2026

**24 findings: calculation functions under `src/digitalmodel/subsea/` and
`src/digitalmodel/structural/` return a PASS, a stable verdict or a utilisation below 1.0
for a missing, zero, negative, NaN, boolean or out-of-range input.** Each finding below was reproduced by calling the
function. Six of the most serious are fixed on branch `desk/c123-fail-open`, one commit per
fix: each now refuses the input with a `ValueError` or `TypeError` that names it. Results for
valid inputs are unchanged; the evidence is in [Valid-input evidence](#valid-input-evidence).
The remaining 18 are open and listed with a proposed fix.

Scope: pipelines, risers, pipe checks and plates. The audit covered
`subsea/pipeline/`, `subsea/riser/`, `subsea/catenary_riser/`, `subsea/vertical_riser/`,
`subsea/structural_checks/`, `subsea/flexible_pipes/`, `subsea/riser_study/`,
`subsea/mining_riser.py`, `subsea/on_bottom_stability/`, `structural/analysis/` (wall
thickness), `structural/pipe_capacity/`, `structural/plate_capacity/`,
`structural/structural_analysis/` and `structural/ovality/`. The legacy configuration-driven
`pipe_capacity/custom` and `pipe_capacity/common` classes were not reviewed in depth.

Common mechanisms:

- `nan <= 1.0` and `nan > 1.0` are both False, so a guard `if x <= 0: raise` lets NaN through,
  and `max(0.0, nan)` or `max(modes, key=...)` silently drops a NaN utilisation.
- `bool` is a subclass of `int`, so `True` is read as 1 and `False` as 0.
- Unbounded factors: a negative or very small partial factor turns a FAIL into a PASS.
- Missing dictionary keys read with `.get(key, 0.0)` become zero loads.

## Fixed in this branch

Outputs on main were measured at `a4f93b32`. F2: after the propagating-buckle factor change
of #5704, the t = 20.6 mm case gives utilisation 2.60 on current main; it still fails.

| # | File | Function | Input | Wrong output on main | Fix |
|---|---|---|---|---|---|
| F1 | `subsea/pipeline/api_rp_1111_installation.py` | `slay_bending_check` (MCP-ported) | `R_sagbend=nan` and/or `R_overbend=nan` with all check inputs; `True` for any numeric check input | `pass: True, utilization: 0.0` (both NaN) or 0.045 (sagbend NaN); `True` read as 1 | Radius helpers require a finite positive radius; numeric check inputs pass `validate.finite`, which rejects bool |
| F2 | `subsea/pipeline/pipeline_pressure.py` | `api_collapse_pressure`, `api_propagating_buckle_pressure` and their checks `api_external_collapse_check`, `api_propagating_buckle_check`, `api_transition_water_depth`, `api_arrestor_limit` | `api_propagating_buckle_check(3000, 0.3239, 0.3239, 450)` (t = D); `api_external_collapse_check(3000, 0.3239, 1.0, 450)`; `api_propagating_buckle_pressure(-0.3239, 0.0206, 450)` | `pass: True, utilization 0.0036` where t = 20.6 mm gives FAIL at 2.70; collapse PASS; a complex pressure `(4.48+13.8j)` | New `_require_pipe_wall`: finite positive D and t with t < D/2, as `api_combined_loading_external_check` already required |
| F3 | `subsea/pipeline/pipeline_pressure_workflow.py` | `api_internal_pressure_check` (MCP-ported) | `p_i=-inf`; `p_e=inf`; `p_i=-1e9`; `p_i=True` | `pass: True, utilization: -inf`; PASS; PASS; read as 1 MPa | `p_i`, `p_e` finite and not negative (absolute pressures); bool refused, `df_burst` included |
| F4 | `subsea/riser/riser_case_screening.py` | `run_riser_screening` (engine `basename: riser_screening`) | `examples/workflows/riser-screening/input.yml` with the load case `{"name": "c", "internal_presure": 60e6, "bending_momnet": 2e6, "effective_tension": 1e6}`; a case with no load keys | overall `PASS`, max utilisation 0.063, where the correctly spelled case gives `FAIL` (utilisation inf); `PASS 0.0` | Unknown load-case keys and a case with none of the four loads raise `ValueError` naming the case and key |
| F5 | `structural/analysis/wall_thickness.py` | `DesignLoads.validate` (feeds `WallThicknessAnalyzer` and riser screening) | `DesignLoads(internal_pressure=-80e6)`; `external_pressure=-80e6` under ASME B31.4; `internal_pressure=True` | `is_safe=True`, max utilisation 0 for API RP 1111, PD 8010-2, ASME B31.8, ISO 13623 and ASME B31.4 (burst utilisation -3.09); ASME B31.4 safe; `True` read as 1 Pa, safe under all nine codes | Pressures finite and not negative; bool refused for all four loads. Signed bending moment and effective tension are unchanged |
| F6 | `structural/structural_analysis/buckling.py`, `panel_buckling.py`, `grillage_buckling.py` | `PlateBucklingAnalyzer.check_plate_buckling`, `ColumnBucklingAnalyzer.check_column_buckling`, `ColumnBucklingAnalyzer.reduction_factor`, `StiffenedPanelBucklingAnalyzer.check_panel`, `GrillageBucklingAnalyzer.check_grillage` | `gamma_m=-1.15` (plate `sigma_x=300`); `check_panel(..., gamma_m=-1.15)`; column `gamma_m=0, N=1e9`; column `L_eff=-3000`; curve `"D"` or `"x"`; `check_grillage(g, 100, sigma_y=nan)` with the AH36 grillage of `test_grillage_buckling.py` (9600 x 3600 x 10 mm, flat bars) | plate `util=-2.02 passes=True`; panel FAIL 1.597 becomes PASS 0.865; column `util=0.0 passes=True`; `L_eff=-3000` gives PASS 0.755 where 3000 gives FAIL 1.301; unknown curve silently read as curve b (PASS 0.964 where curve d gives FAIL 1.022); grillage PASS 0.889 (transverse mode dropped) where `sigma_y=150` gives FAIL 1.166 | `gamma_m` finite, positive and not bool; grillage stresses finite; column `area`, `I_min` positive and `L_eff` not negative; unknown buckling curve raises |

## Open findings

Ranked most serious first. None of these is changed by this branch.

| # | File | Function | Input | Wrong output | Proposed fix |
|---|---|---|---|---|---|
| O1 | `subsea/pipeline/calculations/stress_calculations.py:245` | `APISTD2RDCalculations.calculate_method1_limits` | any input, including `burst_pressure=inf` and negative wall or yield | `tension_check` is identically 1.0 and `tension_check_pass: True`: no applied load enters the check | Remove `tension_check_pass` or compute it from the applied tension; validate `burst_pressure` finite and positive |
| O2 | `structural/structural_analysis/buckling.py:109` | `PlateBucklingAnalyzer.check_plate_buckling` | `sigma_y=1000` (above yield) | `util=0.337 passes=True`, the same as `sigma_y=0`: `sigma_y` is accepted and never used. Reaches `assess_plate_uniform_loss` and the grillage plate-field mode | Implement the biaxial term or refuse `sigma_y != 0`; the grillage plate-field mode passes `sigma_y`, so refusing changes that route and needs its own review |
| O3 | `structural/structural_analysis/buckling.py:147` | `PlateBucklingAnalyzer.check_plate_buckling` | `sigma_x=-200, tau=250` | `util=0.251 passes=True`; `tau=250` alone gives 1.598 FAIL. Tensile `sigma_x` subtracts from the shear term. `assess_plate_uniform_loss` gives 0.399 PASS where `sigma_x=0` gives 2.00 FAIL | `util_x = max(sigma_x, 0) / ...`; changes results for tensile inputs, so it needs a numbers-change review |
| O4 | `subsea/riser/riser_case_screening.py:115` | `screen_riser_cases` (direct API) | `RiserLoadCase("c", "operating")` with no loads; an empty `checks` dict | `PASS 0.0` | Return NOT_EVALUATED for an empty check set; require at least one load on the dataclass |
| O5 | `subsea/catenary_riser/simple_catenary.py:275` | `SimpleCatenaryAnalyzer.check_design_limits` | riser length 100 m, depth 1000 m, `horizontal_tension=2e5` (`converged=False`, arc length 1173.5 m) | `all_pass: True` | Set `all_pass=False` and add a `converged` entry when `result.converged` is False |
| O6 | `subsea/pipeline/lateral_buckling.py:170` | `LateralBuckling.calculateLateralBuckling` | `route.curve_radius = nan` | `'Pass'`; radius 10 gives `'Fail'` | Require `curve_radius` finite and positive |
| O7 | `subsea/on_bottom_stability/dnv_rp_f109.py:282` | `absolute_stability_check` (MCP-ported via `absolute_stability_margin`) | `gamma_SC=0.01`; `gamma_SC=True`; `mu_soil=True` | `(0.016, True)` where 1.3 gives `(2.08, False)`; bool read as 1.0. `check_vertical_stability(1.0, 5.0, 0.1)` gives `is_stable=True` with lift five times the weight | Reject bool in `_finite`; bound `gamma_SC` to the tabulated range of the recommended practice or require a cited value |
| O8 | `subsea/pipeline/integrity_workflows.py:41` | `run_on_bottom_stability` | `safety_factor: 0.1`; `safety_factor: True`; `cd = cm = cl = 0` | lateral utilisation 9.42 becomes 0.856, `is_laterally_stable: True`; zero coefficients give stable with utilisation 0.0 | `safety_factor` finite, not bool and at least 1; hydrodynamic coefficients positive |
| O9 | `subsea/pipeline/pipeline_pressure.py:768`, `pipeline_pressure_workflow.py:193` | `api_combined_loading_internal_check` (`phi`), deprecated `api_combined_loading_check` (`df_moment`) | `phi=10`; `df_moment=100` | utilisation 0.733 becomes 0.066; FAIL 1.195 becomes PASS 0.371 | `phi` in (0, 1] (the method allows two tabulated values); `df_moment` in (0, 1] |
| O10 | `structural/ovality/workflow.py:20` | `router` | `allowable: inf` or `"inf"`; `allowable: True`; `nominal_OD: inf`; `nominal_OD` in mm with ODs in inches | `passes=True` for an out-of-roundness of 0.118 against 0.03 | Finite, non-bool values; `min_OD <= nominal_OD <= max_OD` within a tolerance; `allowable` in (0, 1) |
| O11 | `subsea/pipeline/free_span/span_natural_frequency.py:94` | `FreespanVIVFatigue.assess` | `hydrodynamic_damping=5.0`; `structural_damping=True` | damage 0.0 per year and infinite life where the base case gives 0.411 per year | Reject bool in `_validate_finite`; damping ratio in [0, 1) |
| O12 | `subsea/pipeline/free_span/span_allowable_length.py:156` | `SpanAllowableLength.limits` (direct use) | `external_frequencies=(nan, nan)` or `(inf, inf)` | `SpanLimits(inf, inf, inf)`: no span limit; valid input gives 11.5 m | Call the facade's `_validate_frequencies` in `__init__` |
| O13 | `subsea/flexible_pipes/bend_stiffener.py:84` | `screen_bend_stiffener`, `developed_min_radius` | `screen_bend_stiffener(inf, 1e5, 0.1, 5.0)`; tension `True` | `r_min=inf, passes=True`; `u=0.0016, passes=True` | Finite, positive, non-bool inputs via `_screening.require_positive` |
| O14 | `subsea/flexible_pipes/design_checks_17J.py:209` | `verify_flexible_pipe`, `utilisation_basis`, `TensileArmour` | `utilisation_factor=True`; `TensileArmour(True, ...)` | the 2008 basis FAIL becomes PASS; a metallic area of 1 m² gives `u_tension=0.091` where 1e-3 m² gives about 91 | Reject bool and non-real values |
| O15 | `subsea/riser/ttr_screening.py:65` | `screen_ttr` | `minimum_tension_factor` of -1.3, 0.0 or `True` | `tension_factor_within_criterion: True`; 1.3 gives False | Finite, non-bool factor greater than 1; `stroke_capacity_m` and `top_offset_m` finite |
| O16 | `subsea/pipeline/pipeline_pressure.py:224` | `dnv_wall_thickness` (direct use) | `p_d=nan`; `D=-0.3239`; `p_d=-20` | `nan`; `-0.00929`; `0.00114` (corrosion and tolerance only) | `positive(D)`, `finite(p_d)`, `non_negative(p_e)`; the workflow wrapper already refuses these later |
| O17 | `subsea/pipeline/calculations/stress_calculations.py:72` | `calculate_burst_pressure` | `corrosion_allowance=-0.4`; NaN OD or SMYS | burst rises from 6239 to 11710; `nan` | Corrosion allowance finite and not negative; `validate.positive` on all inputs |
| O18 | `subsea/pipeline/span_rectification.py:33` | `design_rectification` (direct use) | `design_rectification(500, inf)`; span `True` | `rectification_required: False, span_utilization 0.0`; bool accepted | `validate.positive` on both arguments; the router already refuses inf |

Lower-priority observations, not counted above: `e305_simplified.evaluate_case` accepts a
bool `available_weight_n_m` and a `target_safety_factor` below 1 (not run);
`plate_capacity` closed-form functions return numbers only but read `thickness=True` as 1.0;
`simplified_checks._require_positive` accepts bool, but `D=True` then fails, so it does not
fail open. `ColumnBucklingAnalyzer.check_column_buckling` with `L_eff=0` returns the squash
capacity; a zero effective length is a stub column, so F6 keeps it. The wall-thickness
collapse checks use `p_e` alone; with F5 a net external pressure can no longer enter as a
negative internal pressure. `StiffenedPanelBucklingAnalyzer.check_panel` with `sigma_x=-200, tau=250` raises
`TypeError: must be real number, not complex`: a crash, not a pass.

## Valid-input evidence

Every fix refuses only inputs that were invalid; no valid-input result changes, so there is
no numbers-change table.

| Evidence | Before (`origin/main` a4f93b32) | After (branch head) |
|---|---|---|
| Valid-input probe: 171 cases over the touched functions (slay bending, API RP 1111 collapse and propagation family, burst check, riser screening under API STD 2RD and DNV-ST-F201, `WallThicknessAnalyzer` under all nine codes, plate, column, curve factor, panel and grillage) | JSON written | byte-identical |
| `examples/workflows/riser-screening` and `riser-screening-f201` (router output) | JSON written | identical except the `retrieved_at` timestamp |
| `examples/domains/structural/wall_thickness_example.py`, `examples/structural/wall_thickness_quickcheck/quick_check.py`, `examples/demos/structural/ship_panel_buckling_parametric.py`, `ship_plate_buckling_parametric.py`, `examples/demos/gtm/demo_02_wall_thickness_multicode.py` | stdout and result JSON | stdout identical; `panel_results.json` and `results.json` identical except `generated_at` |
| `docs/reports/modules/structural_analysis` rebuild (F5) | committed | only the source digest of `wall_thickness.py` and the page digest change; `results.json` is unchanged |
| Fast gate selection for this branch (touched-module tests, smoke set, repository contracts, workflow nodes, generated pages), Python 3.12 | n/a | pass: 149 test files, 4,060 tests, 8 expected failures |

`examples/domains/stress/plate_capacity_examples.py` fails to import `PlateProperties` on main
and on the branch alike; it is outside these fixes. The strict expected failure
`test_combined_api_requires_positive_material_factor` now passes because of F6, and its marker
is removed. The strict expected failure for the unused `sigma_y` (O2) still fails as expected.

## Method

Three read-only passes, one per area (pipelines; risers, flexible pipes and on-bottom
stability; structural pipe and plate checks), called each public calculation function with
NaN, infinite, zero, negative, boolean and out-of-range substitutions and kept only the
cases that returned a pass, a stable verdict or a utilisation below 1.0. The fixes were
then chosen for severity (a safety verdict reversed, a public or MCP-ported entry point,
the engine route) and for changing no valid-input result.
