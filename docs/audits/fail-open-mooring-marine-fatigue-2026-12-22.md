# Fail-open audit: mooring, marine operations, fatigue and CP, 22 December 2026

This audit covers calculation functions under `src/digitalmodel/` for mooring, marine
operations (lifting, towing, installation), fatigue and cathodic protection. It looks for
checks that return PASS, GO, GREEN or a utilisation below 1.0 when an input is missing,
zero, negative, NaN, boolean or outside the method's validity range. It also looks for
divisions whose denominator can reach zero.

`synthetic_rope_mooring_fatigue` and `parametric/query.py` are excluded because other pull
requests are changing them. Chain proof-load and link-proportion code is also excluded,
because open pull request #5717 changes it.

## Result

The audit lists 27 findings. Six are fixed on branch `desk/c124-fail-open`, one commit each.
Each fix refuses the invalid input with a reason (`ValueError`/`TypeError`, or NO_GO with
the reason recorded) instead of passing. For valid inputs, every fixed function returns the
same results before and after. The evidence is a before/after comparison of each module's
example grid, run against `origin/main` at `a4f93b32` (see "Before/after evidence"). The
other 21 findings are open.

## Method

1. Three read-only sweeps covered mooring, marine operations, and fatigue with CP. Each
   sweep read the public functions that return a pass flag, a utilisation, a damage or a
   life, and ran every reported case on `main`.
2. Every fixed finding was reproduced again before its fix. Each new test was run against
   `main` to confirm that it fails there, then against the branch to confirm that it passes.
3. Each fix was checked with a before/after script that calls the function over the module's
   example or default input grid. The script ran against `origin/main` and against the
   branch, and the two text outputs were compared byte for byte.

## Findings

Status: **fixed** in this branch, or **open** with the recommended fix.

| # | File | Function | Input | Wrong output on main | Fix | Status |
|---|---|---|---|---|---|---|
| 1 | `mooring_resilience/screening.py` | `assess` | `mbl_kN=-15000`, `nan`; `fos_*=0` or NaN; `redistribution=-1.3`; `sn_a_D<0`; `dyn_tension_per_Hs_kN<0` | GREEN (utilisation -0.77, NaN utilisation dropped, or fatigue margin inf) | Require positive MBL, design life and T-N inputs; require factors and redistribution of at least 1; raise on a NaN margin for an in-range case | fixed |
| 2 | `installation/jumper_installation/calculations.py` | `status_from_utils`, `run_single_case` | NaN phase utilisation that is not first; `{}`; negative crane SWL | GO (`max()` drops a later NaN; empty set gives 0.0; utilisation -0.0027) | Refuse an empty set or a non-finite, negative or boolean utilisation; the sweep records the case as ERROR | fixed |
| 3 | `marine_ops/installation/go_no_go.py` | `evaluate_go_no_go` | `hs_m=-3`; crane SWL or sling MBL `inf`; `dynamic_factor=0.5` with `daf_min=0.5` | GO | Require Hs ≥ 0, finite positive job values, and a dynamic factor and `daf_min` of at least 1 | fixed |
| 4 | `fatigue/weld_fatigue_quickcheck.py` | `weld_fatigue_quickcheck` | `thickness_mm=nan`; `t_ref_mm=inf`; `block_years=inf`; `allowable_damage=inf` | PASS (class D, 40 MPa × 6e5: D = 0.38 at t = NaN; t = 100 mm gives 1.51 FAIL) | Require finite positive thickness, reference thickness, design life, block period and allowable damage | fixed |
| 5 | `fatigue/rainflow.py` | `fatigue_life` | `target_years=True`; `0` | PASS against a 1-year target (life factor 36.4; the 25-year target fails); bare `ZeroDivisionError` at 0 | Require a finite positive `target_years` | fixed |
| 6 | `marine_ops/installation/realtime_feedback.py` | `InstallationStateMachine.check_criteria` | Empty buffer; nine readings of ±5 m heave; NaN roll after the first reading | GO (significant heave 0.0 below 10 readings; NaN dropped by `max()`) | NO_GO with `insufficient_mru_data` or `invalid_mru_reading` recorded | fixed |
| 7 | `orcaflex/mooring_design.py` | `MooringLineDesign.check_mbl_with_safety_factor` | `max_tension_kn=-5000`, `-inf`, `True`, `0` | `passes: True` (utilisation -1.197) | Require a finite positive tension. Not fixed here: `tests/docs/test_mooring_screening_run_record.py` pins this file's source digest, so the change needs that run record regenerated in its own PR | open |
| 8 | `subsea/mooring_analysis/designer.py` | `analyze_damaged_condition`, `generate_design_summary` | Damaged case that leaves no lines | `overall_status` PASS; the damaged case is dropped from `by_load_case` | Raise: the system has no redundancy for that case | open |
| 9 | `marine_ops/fowt_quasi_static/mooring.py` | `line_results` | Factor 0, -1.95 or `True`; MBL -2.2e7 from case `input.yml` | Utilisation 0.0 or -0.266, `within_limit` True | Require a positive factor and MBL, reject bool | open |
| 10 | `marine_ops/marine_engineering/calm_buoy_fatigue.py` | `FatigueLifeReport.build` | `damage=-0.5`; `damage=True` | Life inf, `design_life_exceeded=False` | Reject bool, non-finite or negative damage | open |
| 11 | `marine_ops/installation/splash_zone.py` | `splash_zone_assessment`, `varying_buoyancy_force` | `wave_hs_m=-2`; `mass_air_kg=nan`; `Tp=inf` | `snap_risk=False` (Hs 2 m gives True); DAF inf | Require Hs ≥ 0 and finite positive Tp, mass and dimensions | open |
| 12 | `marine_ops/installation/models.py` | `CraneCurve.capacity_at_radius` | Radius outside the curve (e.g. 300 m for a 10–30 m curve) | End value returned (`np.interp` clamps); vessel scored as suitable | Raise outside `[min, max]` radius or for NaN | open |
| 13 | `marine_ops/installation/operability.py` | Hs limit from `alpha` | `alpha=1.5`, `-1`, NaN | Hs limit raised from 0.8 m to 1.2 m; negative or NaN | Require 0 < alpha ≤ 1, as `operation_envelope.Operation` already does | open |
| 14 | `orcaflex/installation_analysis.py` | `SlingConfig.calculate_sling_tension`, `DAFInput.calculate_daf` | `hook_load_kN=0`; `sling_mbl_kN=inf`; `wave_period=nan` | `pass=True` with safety factor inf; DAF NaN with resonance flags False | Require hook load > 0, `allow_inf_nan=False`, finite period and flag limit | open |
| 15 | `marine_ops/installation/jumper_lift.py` | `compute_crane_utilisation`, `compute_crane_dynamic_utilisation` | Negative weight or SWL; NaN; dynamic factor < 1 (reasoned from code, not executed) | Negative utilisation | Require finite positive inputs and a dynamic factor ≥ 1 | open |
| 16 | `riser_fatigue/touchdown.py`, `riser_fatigue/workflow.py`, `spectral_fatigue/workflow.py` | `assess_touchdown_fatigue`, `resolve_dff` | DFF between 0 and 1 (e.g. 0.01) | Usage 0.0032 PASS where DFF 3 gives 0.964 | Require DFF ≥ 1, as `fatigue/assessment.py` and `design_fatigue_factor.py` do | open |
| 17 | `fatigue/spectral_fatigue.py` | `compute_spectral_moments`, `narrow_band_damage`, `wirsching_light_damage` | `sn_slope=-3`; negative PSD ordinate; unsorted frequencies | Damage -3.41e-10 per year; damage reduced from 1.60e-4 to 5.22e-5 per year | Require finite non-negative PSD, increasing frequency; reuse the Dirlik input checks | open |
| 18 | `fatigue/crack_growth.py` | `inspection_interval` | `safety_factor=0.1`; `stress_range=0` | Interval 2.86e6 cycles (1.43e5 at SF 2.0); inf | Require SF ≥ 1 and a positive stress range | open |
| 19 | `cathodic_protection/anode_sizing.py` | `design_cp_system` | Initial and final breakdown factors and densities omitted | They default to the mean values: 64 anodes; explicit B401-style initial and final values give 113 | Require the initial and final values, or report the current-output check as not established | open |
| 20 | `cathodic_protection/anode_sizing.py`, `pipeline_cp.py`, `_kernels.py` | Coating breakdown | `coating_breakdown_factor=0` | One anode, `mass_check_ok=True`; demand 0.0 A | Require f_c > 0 and i_c > 0 | open |
| 21 | `cathodic_protection/_kernels.py` | `anode_mass_requirement` | Design life `True`; `I_mean_A=False`; u = 1.0 | 48.7 kg (1-year life); 0 kg | Reject bool; bound the utilisation factor by the tabulated maximum | open |
| 22 | `cathodic_protection/pipeline_cp.py` | `design_pipeline_cp` | No measured potential | Default `assumed_potential_V_CSE=-0.900` gives `is_protected=True` | Make the potential required, or report the criterion as not evaluated | open |
| 23 | `cathodic_protection/anode_depletion.py` | `calculate_remaining_life` | `current_mass_kg` above `original_mass_kg`; `mean_current_A=True`; `mean_current_A=0` | Measurement dropped (depletion 4.4 % instead of 10 %); 1 A; remaining life inf | Refuse a mass above the original and bool inputs. The infinite life at 0 A is pinned by `test_depletion_profile_validation.py` and needs an owner decision | open |
| 24 | `cathodic_protection/coating.py` | `coating_life_estimate` | `threshold_factor=5.0`; NaN | 4970 years; NaN | Require 0 < threshold ≤ 1 | open |
| 25 | `cathodic_protection/pipeline_cp.py` | `anode_spacing` | Negative demand; `pipeline_length_m=-1000` | One anode | Require finite positive demand and length | open |
| 26 | `subsea/mooring_analysis/berth_limits.py` | brake-to-line ratio check | Ratio exactly 1.0 | Passes; the docstring requires "below 1.0" | Align the comparison or the docstring with the governing criterion | open |
| 27 | `fatigue/damage.py` | `design_life_check` | `annual_cycles_factor=0` or `False`; `target_years=True` | PASS (damage 0.0; 1-year target) | Require finite positive `target_years` and `annual_cycles_factor`. Not fixed here: `parametric/refresh.py` hashes this file into the `mooring_fatigue` and `riser_fatigue` atlas fingerprints, so any edit needs `refresh --apply` and new atlas builds in their own PR | open |

Table 1: Findings. Paths are relative to `src/digitalmodel/`.

The sweeps confirmed that these modules already refuse the inputs above:
- `mooring_fatigue/workflow.py`, `mooring_analysis_workflow.py`,
  `subsea/mooring_analysis/screening.py`, `line_strength.py` and `berth_limits.Limit`/`BerthLine`.
- `code_check_engine.check_mooring_api_2sk`, `marine_operations/towing/*`, `tug/towline.py`
  and `tug/jackup_wet_tow.py`.
- `lifting_lug/*`, `operation_envelope.py`, `fatigue/damage.miner_damage`, `assess_fatigue`
  and `design_fatigue_factor.py`.
- `dirlik_damage`, `paris_law_life` and the CP `_kernels` finite and non-negative checks.

## Before/after evidence

| Fix | Grid compared | Cases | Result |
|---|---|---:|---|
| 1 | Module example: Hs 2–5 m and depth 500–1500 m sweeps, corrosion grades 1/3/5/7, Hs 0 | 85 | identical |
| 2 | Shipped `examples/workflows/jumper-installation/input.yml` sweep plus the full vessel × length × depth × Hs grid | 303 | identical |
| 3 | All known jumper configurations × DDF × Hs (including missing and NaN) × DAF basis | 84 | identical |
| 4 | Classes D/E/F × air/seawater-CP × five thicknesses × two reference thicknesses × blocks × allowable damage | 360 | identical |
| 5 | Rainflow pipeline: four amplitudes × curves D/F × targets 1/25/40 years (histograms included) | 24 | identical |
| 6 | Buffer sizes 10–200 × heave, roll and pitch amplitudes × criteria | 864 | identical |

Table 2: Before/after comparison of valid-input results, `origin/main` against the branch.
