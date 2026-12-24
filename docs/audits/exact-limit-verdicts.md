# Verdicts at the exact limit

A demand equal to its capacity can give a utilisation of 1.0000000000000002. A plain `<=`
then reports a failure. `digitalmodel.common.limits.within_limit(value, limit)` treats two
values as equal when they agree to 1e-9 relative. This list records each comparison in
`src/digitalmodel` that decides a pass or a fail, as searched on 2026-12-19. Line numbers
refer to that date.

- Changed: 536 comparisons in 263 modules.
- Left plain: 586 comparisons, by reason, below.

No calculated number changes. A search that bisects on a verdict keeps a plain comparison,
because the allowance would move the number that it returns.
`tests/contracts/test_limit_comparisons.py` fails when a changed module gains a plain verdict.

## Strict limits

These comparisons fail at the limit itself.

| Check | Reason |
| --- | --- |
| `installation/pipelay/integrity.py`, concrete crushing | The criterion passes below the crushing strain only. |
| `subsea/mooring_analysis/screening.py`, DNV-OS-E301 strength | The capacity must exceed the factored demand. |
| `cathodic_protection/stray_current.py`, AC voltage and current density | The source gives each limit as "below". |
| `cathodic_protection/report_elevation.py`, `report_verification.py` | The potential must be more negative than the criterion. |
| `cathodic_protection/pipeline_cp.py`, overprotection | The limit is exceeded only beyond the stated potential. |
| `marine_ops/w2w_gangway`, telescope limit | Reaching the limit stops the transfer, DNV-ST-0358 6.3.2.2. |
| `marine_ops/installation/weather_downtime.py` | A wave height that reaches the limit stops the work. |
| `marine_ops/preload_sequence.py`, settlement rate | The holding stage ends only strictly below the settlement rate limit. |
| `tug/stability_girting.py` | No equilibrium heel is left at the critical towline force. |
| `process_piping/pressure.py`, wall of D/6 or more | The thin-wall equation applies below D/6 only. |
| `well/tubulars/casing_design.py`, sour service | The threshold value itself belongs to sour service. |
| `well/drilling`, mud-weight window | A window of zero width is not a window. |
| `subsea/pipeline/pipeline_pressure.py`, `api_propagating_buckle_check` | API RP 1111 (2009) Eq. (18) and (1999) Eq. (9) include equality in the arrestor condition p_o - p_i >= 0.80 p_p (#5713). |

Table 1. Checks that stay strict.

## Changed

```text
alt_fuel_ship_sizing/lh2_fuel_chain.py:540 size_fuel_chain_voyage
ansys/fatigue_postprocessor.py:439 FatiguePostprocessor.create_damage_summary_df
ansys/pressure_vessel.py:371 ASMEThicknessCalc.check_nozzle_reinforcement
asset_integrity/air_gap.py:119 calculate_air_gap
asset_integrity/assessment/crack_fad.py:312 assess_crack_like_flaw
asset_integrity/assessment/crack_fad.py:315 assess_crack_like_flaw
asset_integrity/assessment/ffs_decision.py:430 decide
asset_integrity/assessment/ffs_decision.py:447 decide
asset_integrity/assessment/ffs_decision.py:453 decide
asset_integrity/assessment/ffs_decision.py:473 decide
asset_integrity/assessment/ffs_report.py:674 FFSReport._section_level1
asset_integrity/assessment/ffs_report.py:703 FFSReport._section_level2
asset_integrity/assessment/level1_screener.py:140 Level1Screener.evaluate
asset_integrity/assessment/level2_engine.py:216 Level2Engine._evaluate_gml
asset_integrity/assessment/level2_engine.py:291 Level2Engine._evaluate_lml
asset_integrity/assessment/level3_escalation.py:182 should_escalate_to_level3
asset_integrity/assessment/level3_escalation.py:285 escalate_to_level3
asset_integrity/assessment/measurement_sufficiency.py:178 MeasurementSufficiency.evaluate
asset_integrity/assessment/measurement_sufficiency.py:281 MeasurementSufficiency.evaluate
asset_integrity/assessment/measurement_sufficiency.py:294 MeasurementSufficiency.evaluate
asset_integrity/assessment/pitting.py:488 screen_pitting_level1
asset_integrity/assessment/pitting.py:490 screen_pitting_level1
asset_integrity/assessment/pitting.py:599 assess_pitting_level2_equivalent_lta
asset_integrity/assessment/pitting_workflow.py:81 _applicability
asset_integrity/assessment/pitting_workflow.py:119 _assess
asset_integrity/circumferential_defect.py:235 api579_part5_longitudinal_rsf
asset_integrity/circumferential_defect.py:336 api579_part5_circumferential_netsection
asset_integrity/common/BS7910_critical_flaw_limits.py:138 _last_passing_fad_row
asset_integrity/composite_repair.py:309 _screening_exclusion
asset_integrity/composite_repair.py:311 _screening_exclusion
asset_integrity/corroded_pipe.py:149 _finalise
asset_integrity/corroded_pipe.py:152 _finalise
asset_integrity/dent_assessment.py:346 assess_dent
asset_integrity/dent_assessment.py:351 assess_dent
asset_integrity/dent_assessment.py:389 assess_dent
asset_integrity/hull_wastage_screen.py:140 screen_local_corrosion
asset_integrity/hull_wastage_screen.py:141 screen_local_corrosion
asset_integrity/hull_wastage_screen.py:247 screen_global_corrosion
asset_integrity/inspection_planning.py:128 plan_inspection
asset_integrity/mooring_chain_dimensions.py:233 _interval_status
asset_integrity/mooring_chain_dimensions.py:234 _interval_status
asset_integrity/mooring_chain_dimensions.py:238 _interval_status
asset_integrity/mooring_chain_dimensions.py:239 _interval_status
asset_integrity/pipeline_defect_screen.py:146 _decision
asset_integrity/pipeline_defect_screen.py:165 _decision
asset_integrity/pipeline_defect_screen.py:166 _decision
asset_integrity/pipeline_integrity_workflow.py:144 assess_pressure_design
asset_integrity/pipeline_skill.py:120 pipeline_integrity
asset_integrity/riser_joint_ffs.py:402 place_joint
asset_integrity/riser_joint_ffs.py:404 place_joint
asset_integrity/riser_joint_ffs.py:415 place_joint
asset_integrity/riser_joint_ffs.py:416 place_joint
asset_integrity/riser_joint_ffs.py:512 fleet_rollup
asset_integrity/riser_joint_ffs.py:513 fleet_rollup
asset_integrity/rsf_calculations.py:67 calculate_rsf
asset_integrity/rsf_calculations.py:67 calculate_rsf
asset_integrity/rsf_calculations.py:138 check_ffs_level1
asset_integrity/rsf_calculations.py:140 check_ffs_level1
asset_integrity/rsf_calculations.py:141 check_ffs_level1
asset_integrity/rsf_calculations.py:150 check_ffs_level1
asset_integrity/rsf_calculations.py:354 process_ut_grid
asset_integrity/shell_distortion_screen.py:119 _result
bha_database/calcs.py:99 wob_advisory
bha_database/calcs.py:102 wob_advisory
cathodic_protection/abs_ships_layout.py:117 evaluate_layout
cathodic_protection/abs_ships_layout.py:118 evaluate_layout
cathodic_protection/anode_selection.py:158 _exclusions
cathodic_protection/anode_selection.py:164 _exclusions
cathodic_protection/anode_sizing.py:754 design_cp_system
cathodic_protection/api_651_tank_bottom.py:179 assess_tank_bottom
cathodic_protection/api_651_tank_bottom.py:195 assess_tank_bottom
cathodic_protection/api_651_tank_bottom.py:196 assess_tank_bottom
cathodic_protection/api_651_tank_bottom.py:254 check_center_edge_polarization
cathodic_protection/api_651_tank_bottom.py:255 check_center_edge_polarization
cathodic_protection/api_rp_1632.py:231 check_protection_potential
cathodic_protection/astm_g95.py:84 check_disbondment_limit
cathodic_protection/b401_anode_families.py:247 _verification
cathodic_protection/b401_component_allocations.py:146 allocation_check
cathodic_protection/b401_component_connectivity.py:122 continuity_records
cathodic_protection/b401_structures_phases.py:107 _output_checks
cathodic_protection/b401_structures_phases_retrofit.py:230 _combined_checks
cathodic_protection/cp_reporting.py:177 compliance_check_potential
cathodic_protection/cp_reporting.py:179 compliance_check_potential
cathodic_protection/cp_survey.py:358 analyze_cis_survey
cathodic_protection/dnv_rp_f103.py:534 design_bracelet_cp
cathodic_protection/dnv_rp_f103.py:538 design_bracelet_cp
cathodic_protection/dnv_rp_f106.py:250 validate_thickness
cathodic_protection/engine_adapter.py:902 _run_b401
cathodic_protection/engine_adapter.py:903 _run_b401
cathodic_protection/engine_adapter.py:904 _run_b401
cathodic_protection/engine_adapter.py:1345 _run_f103
cathodic_protection/engine_adapter.py:1346 _run_f103
cathodic_protection/iso_15589_2.py:260 check_protection_potential
cathodic_protection/iso_15589_2.py:260 check_protection_potential
cathodic_protection/marine_structure_cp.py:877 retrofit_assessment
cathodic_protection/pipeline_anode_bank.py:178 _evaluate
cathodic_protection/pipeline_anode_bank.py:211 _cable_limit_possible
cathodic_protection/pipeline_anode_bank.py:226 _search_requirements
cathodic_protection/pipeline_anode_bank.py:230 _search_requirements
cathodic_protection/pipeline_anode_bank.py:263 _bank
cathodic_protection/pipeline_anode_bank.py:264 _bank
cathodic_protection/pipeline_cp.py:211 anode_spacing
cathodic_protection/pipeline_cp.py:527 check_potential_criteria
cathodic_protection/pipeline_cp.py:530 check_potential_criteria
cathodic_protection/report_elevation.py:418 monitoring_conclusion
cathodic_protection/report_elevation.py:540 _depth_blocks
cathodic_protection/report_reference.py:207 reference_checks
cathodic_protection/report_verification.py:61 aggregate_table
cathodic_protection/report_verification.py:64 aggregate_table
cathodic_protection/report_verification.py:69 aggregate_table
cathodic_protection/report_verification.py:96 measured_statement
cathodic_protection/report_verification.py:125 measured_failure
cathodic_protection/report_verification.py:152 _quantity_rows
cathodic_protection/report_verification.py:153 _quantity_rows
cathodic_protection/report_verification.py:154 _quantity_rows
cathodic_protection/report_verification.py:165 _quantity_rows
cathodic_protection/report_verification.py:165 _quantity_rows
cathodic_protection/report_verification.py:165 _quantity_rows
cathodic_protection/stray_current.py:662 _assess_dc
cathodic_protection/stray_current.py:720 _assess_ac
cathodic_protection/stray_current.py:722 _assess_ac
cathodic_protection/stray_current.py:731 _assess_ac
cathodic_protection/stray_current.py:735 _assess_ac
code_checks/dnv_os_f101.py:184 local_buckling_lcc
code_checks/dnv_os_f101.py:443 propagation_check
code_checks/storage_tanks/ifrt.py:455 NormalVentResult.capacity_sufficient
code_checks/storage_tanks/ifrt.py:456 NormalVentResult.capacity_sufficient
code_checks/storage_tanks/ifrt.py:463 NormalVentResult.pressure_limits_satisfied
code_checks/storage_tanks/ifrt.py:464 NormalVentResult.pressure_limits_satisfied
code_checks/storage_tanks/one_foot.py:223 _course
code_checks/stored_energy.py:170 stored_energy
data_systems/data_procurement/mooring/client.py:478 MooringClient.validate_design
data_systems/data_procurement/mooring/client.py:485 MooringClient.validate_design
data_systems/data_procurement/mooring/client.py:498 MooringClient.validate_design
decision_spine.py:38 _first_crossing
decision_spine.py:51 _classify
decision_spine.py:53 _classify
drilling_riser/assembly.py:333 check_rig_capability
drilling_riser/operability.py:59 operability_fraction
drilling_riser/operability_screening.py:84 screen_operability
drilling_riser/tsj_workflow.py:70 router
fatg_spectral_fatigue/workflow.py:79 router
fatg_spectral_fatigue/workflow.py:105 router
fatigue/assessment.py:158 assess_fatigue
fatigue/damage.py:225 design_life_check
fatigue/fatigue_reporting.py:96 FatigueCheckLocation._verdict_follows_utilisation
fatigue/fatigue_reporting.py:100 FatigueCheckLocation._verdict_follows_utilisation
fatigue/orcaflex_fatigue_batch.py:227 batch_fatigue
fatigue/rainflow.py:269 fatigue_life
field_development/api.py:352 _assess_routed_cable
field_development/api.py:355 _assess_routed_cable
field_development/onshore_layout.py:398 screen_flowline
field_development/rig_capability.py:215 screen_rig
field_development/rig_capability.py:219 screen_rig
field_development/rig_capability.py:223 screen_rig
field_development/screening.py:246 size_cable
field_development/screening.py:249 size_cable
field_development/screening.py:338 flowline_diameter_sweep
field_development/screening.py:343 flowline_diameter_sweep
floating_wind/screening.py:127 _stability_check
floating_wind/screening.py:144 _motion_check
floating_wind/screening.py:196 _mooring_check
floating_wind/solver_tier.py:373 fold_rao_results
foam_system/sizing.py:275 proportioner_check
foam_system/sizing.py:277 proportioner_check
foam_system/sizing.py:286 proportioner_check
foam_system/sizing.py:595 solve_tree_network
foam_system/sizing.py:596 solve_tree_network
geotechnical/anchors.py:166 check_anchor_fos
geotechnical/cfg_workflows.py:44 _design_status
geotechnical/cfg_workflows.py:278 MudmatBearingCapacityWorkflow.router
geotechnical/cfg_workflows.py:282 MudmatBearingCapacityWorkflow.router
geotechnical/cfg_workflows.py:282 MudmatBearingCapacityWorkflow.router
geotechnical/gravity_base.py:228 check_gravity_base
geotechnical/gravity_base.py:229 check_gravity_base
geotechnical/gravity_base.py:230 check_gravity_base
geotechnical/liquefaction.py:142 assess_liquefaction
geotechnical/mudmat_sizing.py:90 _evaluate
geotechnical/mudmat_sizing.py:90 _evaluate
geotechnical/scour.py:495 rock_armour_thickness
geotechnical/workflow.py:110 GeotechnicalWorkflow._run_pile_axial_capacity
geotechnical/workflow.py:148 GeotechnicalWorkflow._run_drag_anchor
hull_girder_screening/workflow.py:616 _screening_status
hull_wastage_screen/screen.py:84 thickness_status
hull_wastage_screen/screen.py:86 thickness_status
hull_wastage_screen/screen.py:211 global_screen
hull_wastage_screen/screen.py:212 global_screen
hydrodynamics/berth_mooring.py:451 evaluate_results
hydrodynamics/berth_mooring_report.py:79 _check_manifest
hydrodynamics/berthing_energy.py:408 select_fenders
hydrodynamics/berthing_energy.py:412 select_fenders
hydrodynamics/berthing_energy.py:415 select_fenders
hydrodynamics/parametric_hull_analysis/passing_ship_sweep.py:261 pianc_operability_check
hydrodynamics/parametric_hull_analysis/passing_ship_sweep.py:262 pianc_operability_check
hydrodynamics/parametric_hull_analysis/squat.py:208 clearance_budget
hydrodynamics/parametric_hull_analysis/squat_screening.py:540 ukc_table
hydrodynamics/river_currents/examples.py:68 compute
hydrodynamics/river_currents/examples.py:70 compute
hydrodynamics/river_currents/vessel_forces.py:129 towing_assessment
hydrodynamics/river_currents/vessel_forces.py:132 towing_assessment
hydrodynamics/seakeeping.py:301 operability_analysis
hydrodynamics/sloshing.py:627 api650_annex_e
hydrodynamics/sloshing.py:628 api650_annex_e
hydrodynamics/sloshing.py:651 api650_annex_e
infrastructure/base_solvers/hydrodynamics/cathodic_protection.py:623 CathodicProtection._dnv_anode_spacing
infrastructure/base_solvers/hydrodynamics/cathodic_protection.py:623 CathodicProtection._dnv_anode_spacing
infrastructure/base_solvers/hydrodynamics/cathodic_protection.py:831 CathodicProtection._dnv_attenuation
infrastructure/base_solvers/hydrodynamics/cathodic_protection.py:832 CathodicProtection._dnv_attenuation
infrastructure/base_solvers/hydrodynamics/cathodic_protection.py:1326 CathodicProtection._abs_anode_performance_checks
infrastructure/base_solvers/hydrodynamics/cathodic_protection.py:1328 CathodicProtection._abs_anode_performance_checks
infrastructure/base_solvers/hydrodynamics/cathodic_protection.py:1863 CathodicProtection._potential_verdict
infrastructure/base_solvers/hydrodynamics/cathodic_protection.py:1863 CathodicProtection._potential_verdict
infrastructure/base_solvers/hydrodynamics/cathodic_protection.py:1915 CathodicProtection.anode_initial_check
infrastructure/base_solvers/hydrodynamics/cathodic_protection.py:2009 CathodicProtection.anode_final_check
infrastructure/base_solvers/hydrodynamics/cp_DNV_RP_B401_2021.py:710 _b401_verify_current_output
infrastructure/base_solvers/hydrodynamics/cp_DNV_RP_B401_2021.py:719 _b401_verify_current_output
infrastructure/base_solvers/hydrodynamics/cp_astm_g42.py:165 evaluate_g42
infrastructure/base_solvers/hydrodynamics/cp_astm_g80.py:134 evaluate_g80
infrastructure/base_solvers/structural/stress/von_mises.py:270 VonMisesSolver._identify_critical_elements
infrastructure/base_solvers/structural/utils/post_processing.py:106 extract_critical_elements
installation/installation_pamphlet/render.py:302 render_pamphlet_html.lift_rows
installation/installation_pamphlet/render.py:321 render_pamphlet_html.lift_note
installation/jumper_installation/calculations.py:110 status_from_utils
installation/jumper_installation/calculations.py:112 status_from_utils
installation/jumper_installation/calculations.py:142 calc_phase_1_liftoff
installation/jumper_installation/calculations.py:185 calc_phase_2_inair_bending
installation/jumper_installation/calculations.py:230 calc_phase_3_splash
installation/jumper_installation/calculations.py:271 calc_phase_4_lowering
installation/jumper_installation/calculations.py:316 calc_phase_5_tiein
installation/jumper_installation/metrology.py:192 _batch_exceedance_counts
installation/jumper_installation/metrology.py:192 _batch_exceedance_counts
installation/jumper_installation/metrology.py:225 check_metrology
installation/jumper_installation/metrology.py:226 check_metrology
installation/pipelay/ils/criteria.py:55 Check.passes
installation/pipelay/ils/study.py:132 cut_reasons
installation/pipelay/ils/study.py:136 cut_reasons
installation/pipelay/integrity.py:148 concrete_crushing_check
installation/pipelay/integrity.py:260 is_weld_repair_acceptable
installation/pipelay/integrity.py:260 is_weld_repair_acceptable
installation/pipelay/screening.py:302 pressure_screen
installation/pipelay/screening.py:303 pressure_screen
installation/pipelay/screening.py:365 displacement_controlled_check
installation/pipelay/stress.py:214 smys_stress_check
lifting_lug/assessment.py:173 _compare
lifting_lug/code_checks.py:330 _result
lifting_lug/workflow.py:127 _check
marine_operations/towing/bollard_pull.py:18 BollardPullCheck.adequate
marine_operations/towing/config_optimizer.py:118 optimize_tow
marine_operations/towing/config_optimizer.py:118 optimize_tow
marine_operations/towing/config_optimizer.py:128 optimize_tow
marine_ops/fowt_quasi_static/report.py:250 _remedies
marine_ops/fowt_quasi_static/report.py:253 _remedies
marine_ops/installation/four_point_skew.py:164 _tilt
marine_ops/installation/go_no_go.py:78 _check_criterion
marine_ops/installation/go_no_go.py:86 _check_criterion
marine_ops/installation/go_no_go.py:87 _check_criterion
marine_ops/installation/jtube_pull_in.py:517 check_bending
marine_ops/installation/operability.py:71 hs_limit_for_criterion
marine_ops/installation/realtime_feedback.py:143 InstallationStateMachine.check_criteria
marine_ops/installation/realtime_feedback.py:154 InstallationStateMachine.check_criteria
marine_ops/installation/shore_approach.py:328 pull_in
marine_ops/installation/shore_approach.py:576 open_cut
marine_ops/installation/shore_approach.py:635 recommend_method
marine_ops/installation/shore_approach.py:646 recommend_method
marine_ops/installation/shore_approach.py:647 recommend_method
marine_ops/installation/shore_approach.py:657 recommend_method
marine_ops/installation/shore_approach.py:657 recommend_method
marine_ops/jackup_screening.py:104 screen_three_leg_unit
marine_ops/marine_engineering/calm_buoy_fatigue.py:633 FatigueLifeReport.build
marine_ops/preload_sequence.py:262 screen_preload_sequence
mooring_analysis_workflow.py:271 assess_case
mooring_fatigue/workflow.py:87 router
mooring_fatigue/workflow.py:117 _evaluate_line
mooring_resilience/screening.py:165 _traffic_light
mooring_resilience/screening.py:165 _traffic_light
motion_forecast/decision.py:83 rolling_decision
motion_forecast/decision.py:85 rolling_decision
naval_architecture/ballast_transfer_screen.py:85 _capacity_result
naval_architecture/compliance.py:153 check_min_freeboard
naval_architecture/compliance.py:165 check_beam_draft_ratio
naval_architecture/compliance.py:165 check_beam_draft_ratio
naval_architecture/compliance.py:178 check_length_beam_ratio
naval_architecture/compliance.py:178 check_length_beam_ratio
naval_architecture/compliance.py:191 check_draft_depth_ratio
naval_architecture/compliance.py:203 check_section_modulus
naval_architecture/compliance.py:216 check_displacement_lwl_ratio
naval_architecture/compliance.py:216 check_displacement_lwl_ratio
naval_architecture/compliance.py:229 check_propeller_immersion
naval_architecture/compliance.py:241 check_max_trim
naval_architecture/damage_stability.py:173 _minimum
naval_architecture/damage_stability_screening.py:603 evaluate_damage_case
naval_architecture/floating_platform_stability.py:311 compute_wind_heel
naval_architecture/floating_platform_stability.py:367 check_intact_stability
naval_architecture/floating_platform_stability.py:368 check_intact_stability
naval_architecture/floating_platform_stability.py:369 check_intact_stability
naval_architecture/floating_platform_stability.py:370 check_intact_stability
naval_architecture/floating_platform_stability.py:371 check_intact_stability
naval_architecture/floating_platform_stability.py:375 check_intact_stability
naval_architecture/hull_girder_screening.py:775 _row_status
naval_architecture/hull_girder_strength.py:436 section_modulus_check
naval_architecture/hull_girder_strength.py:500 ultimate_strength_check
naval_architecture/imo_weather_criterion.py:225 _row
naval_architecture/imo_weather_criterion.py:227 _row
naval_architecture/inclining_experiment.py:106 IncliningFit.passed
naval_architecture/inclining_experiment.py:108 IncliningFit.passed
naval_architecture/loading_computer.py:494 damage_stability
naval_architecture/loading_computer.py:497 damage_stability
naval_architecture/loading_computer.py:631 longitudinal_strength
naval_architecture/maneuvering_envelope.py:238 imo_turning_compliance
naval_architecture/maneuvering_envelope.py:239 imo_turning_compliance
naval_architecture/maneuvering_envelope.py:363 rudder_angle_to_hold_heading
naval_architecture/scantlings.py:156 check_minimum_plate_thickness
naval_architecture/scantlings.py:171 check_plate_thickness_pressure
naval_architecture/scantlings.py:185 check_stiffener_section_modulus
naval_architecture/vessel_stability_screening.py:524 _evaluate
naval_architecture/vessel_stability_screening.py:526 _evaluate
orcaflex/code_check_engine.py:201 check_api_rp_2rd
orcaflex/code_check_engine.py:330 check_dnv_os_f201
orcaflex/code_check_engine.py:424 check_mooring_api_2sk
orcaflex/code_check_engine.py:456 UtilisationEnvelope.passes
orcaflex/installation_analysis.py:485 SlingConfig.calculate_sling_tension
orcaflex/mooring_design.py:577 MooringLineDesign.check_mbl_with_safety_factor
orcaflex/mooring_design_fowt.py:245 WatchCircleConstraint.check
orcaflex/pipelay_analysis.py:229 SLayConfig.calculate_departure_angle_table
orcaflex/reporting/sections/code_check.py:21 build_code_check
orcaflex/weather_window.py:100 ScatterDiagram.total_probability_below
orcaflex/weather_window.py:101 ScatterDiagram.total_probability_below
orcaflex/weather_window.py:300 SeasonalOperability.best_months
parametric/query.py:174 _handle_fatigue_bins
parametric/query.py:194 _utilisation_result
parametric/query.py:285 _handle_annual_damage
pipelay/workflow.py:91 run_jlay
pipelay/workflow.py:157 _reel_result
power/protection/relay_coordination.py:244 coordination_check
process_piping/b31_wall_thickness.py:173 _b31_1
process_piping/b31_wall_thickness.py:201 _b31_3
process_piping/bolting.py:140 check_bolt_up
process_piping/bolting.py:141 check_bolt_up
process_piping/bolting.py:142 check_bolt_up
process_piping/bolting.py:143 check_bolt_up
process_piping/bolting.py:144 check_bolt_up
process_piping/bolting.py:145 check_bolt_up
process_piping/bolting.py:146 check_bolt_up
process_piping/bolting.py:147 check_bolt_up
process_piping/pressure.py:163 hydrotest_pressure
process_piping/pressure.py:185 hydrotest_pressure
process_piping/pressure.py:186 hydrotest_pressure
production_engineering/esp_pump_hydraulics.py:159 _check
production_engineering/esp_pump_hydraulics.py:160 _check
riser/effective_tension.py:223 buckling_screen
riser/effective_tension.py:224 buckling_screen
riser_configuration_screen/workflow.py:100 _limit
riser_fatigue/buoyancy_screening.py:347 _constraints
riser_fatigue/buoyancy_screening.py:349 _constraints
riser_fatigue/touchdown.py:257 assess_touchdown_fatigue
riser_fatigue/workflow.py:109 router
riser_fatigue/workflow.py:167 _evaluate_segment
riser_reporting/fatigue.py:83 _validate_results
riser_reporting/fatigue.py:85 _validate_results
solvers/orcaflex/calm_workflow.py:409 assess_results
solvers/orcaflex/mooring_analysis/comprehensive_analysis/fender_forces.py:135 FenderForcesAnalyzer.calculate_utilization
solvers/orcaflex/operability_analysis.py:252 OperabilityAnalyzer.calculate_weather_downtime
solvers/orcaflex/operability_analysis.py:321 OperabilityAnalyzer.generate_critical_headings_report
solvers/orcaflex/reporting/models/design_checks.py:20 UtilizationData.set_pass_fail
solvers/orcaflex/reporting/section_builders/design_checks.py:86 _build_design_checks_html
solvers/orcaflex/reporting/section_builders/design_checks.py:88 _build_design_checks_html
solvers/orcaflex/reporting/section_builders/executive_summary.py:23 _build_executive_summary_html
solvers/orcaflex/reporting/section_builders/executive_summary.py:25 _build_executive_summary_html
spectral_fatigue/workflow.py:128 _evaluate_location
structural/analysis/cli.py:131 check
structural/analysis/wall_thickness.py:638 WallThicknessAnalyzer.perform_analysis
structural/analysis/wall_thickness_comparison.py:170 _build_comparison_html
structural/analysis/wall_thickness_mt_report.py:434 _point_row
structural/analysis/wall_thickness_mt_report.py:1172 _pressure_check_row
structural/analysis/wall_thickness_mt_report.py:1242 _build_html
structural/analysis/wall_thickness_mt_report.py:1358 _build_html
structural/analysis/wall_thickness_mt_report.py:1364 _build_html
structural/buckling_parametric.py:153 run_sweep
structural/fatigue/__init__.py:350 create_fatigue_report
structural/fatigue/__init__.py:384 create_fatigue_report
structural/fatigue/analysis.py:737 FatigueAnalysisEngine._perform_engineering_validation
structural/fatigue/analysis.py:744 FatigueAnalysisEngine._perform_engineering_validation
structural/fatigue/analysis.py:915 FatigueAnalysisEngine.generate_report
structural/fatigue/design_code_report.py:161 _recommendations_for_damage
structural/fatigue/design_code_report.py:296 DesignCodeReport._summary_html
structural/fatigue/parametric_sweep.py:136 run_sweep
structural/fatigue/worked_examples.py:423 _compute_example
structural/fatigue_apps/fatigue_damage.py:466 FatigueDamageCalculator.generate_fatigue_report
structural/fatigue_apps/fatigue_damage.py:478 FatigueDamageCalculator.generate_fatigue_report
structural/fatigue_apps/fatigue_damage_calculator.py:270 FatigueDamageCalculator.calculate_fatigue_life
structural/flange_analysis/calculations.py:76 _check
structural/jacket_topside/dented_axial_screen.py:190 screen_dented_axial
structural/jacket_topside/joint_checks.py:550 joint_strength_uc
structural/jacket_topside/member_checks.py:342 axial_tension_uc
structural/jacket_topside/member_checks.py:379 axial_compression_uc
structural/jacket_topside/member_checks.py:422 bending_uc
structural/jacket_topside/member_checks.py:497 combined_axial_bending_uc
structural/jacket_topside/member_checks.py:619 hydrostatic_pressure_checks
structural/jacket_topside/member_checks.py:663 hydrostatic_pressure_checks
structural/jacket_topside/member_checks.py:678 hydrostatic_pressure_checks
structural/offshore_resilience/installation_checklist.py:93 ChecklistItem.set_value
structural/offshore_resilience/installation_checklist.py:93 ChecklistItem.set_value
structural/offshore_resilience/minimum_facility.py:116 MinimumFacilityPlatform.crane_installable
structural/ovality/workflow.py:43 router
structural/panel_buckling_parametric.py:181 run_sweep
structural/panel_design_explorer.py:118 build_design_grids
structural/parachute/deployment.py:69 _members
structural/parachute/deployment.py:116 _connections
structural/parachute/deployment_checks.py:32 _check
structural/parachute/member_check.py:208 check_all_members
structural/pipe_capacity/custom/DNV_OS_F101/RigidPipe.py:265 DNVOSF101Pipe.pressureContainment
structural/pipe_capacity/custom/DNV_OS_F101/RigidPipe.py:284 DNVOSF101Pipe.pressureContainment
structural/pipe_capacity/custom/DNV_OS_F101/RigidPipe.py:375 DNVOSF101Pipe.localBucklingUnderExternalPressure
structural/pipe_capacity/custom/DNV_OS_F101/RigidPipe.py:420 DNVOSF101Pipe.propagationBuckling
structural/pipe_capacity/custom/DNV_OS_F101/RigidPipe.py:578 DNVOSF101Pipe.localBucklingCombinedLoadingLoadControlled
structural/pipe_capacity/custom/DNV_OS_F101/RigidPipe.py:694 DNVOSF101Pipe.localBucklingCombinedLoadingDisplacementControlled
structural/pipe_capacity/custom/DNV_OS_F201/dnv_os_f201_lrfd_wsd.py:203 combined_loading_internal_overpressure
structural/pipe_capacity/custom/DNV_OS_F201/dnv_os_f201_lrfd_wsd.py:232 combined_loading_external_overpressure
structural/structural_analysis/abs_panel_buckling.py:233 flange_complies
structural/structural_analysis/buckling.py:149 PlateBucklingAnalyzer.check_plate_buckling
structural/structural_analysis/buckling.py:277 ColumnBucklingAnalyzer.check_column_buckling
structural/structural_analysis/capacity.py:68 MemberCapacityChecker.check_tension_member
structural/structural_analysis/capacity.py:127 MemberCapacityChecker.check_combined_loading
structural/structural_analysis/cli.py:80 calculate_stress
structural/structural_analysis/corrugated_bulkhead.py:278 check_corrugated_bulkhead
structural/structural_analysis/girder_web_frame.py:118 check_web_frame_shear
structural/structural_analysis/girder_web_frame.py:169 check_girder_tripping
structural/structural_analysis/grillage_buckling.py:458 GrillageBucklingAnalyzer.check_grillage
structural/structural_analysis/legacy/ffs/engine.py:34 LegacyFFSEngine.evaluate_gml_acceptability
structural/structural_analysis/panel_buckling.py:609 StiffenedPanelBucklingAnalyzer.stiffener_interaction
structural/structural_analysis/panel_buckling.py:696 StiffenedPanelBucklingAnalyzer.check_panel
structural/structural_analysis/plate_metal_loss_ffs.py:182 assess_plate_uniform_loss
structural/structural_analysis/plate_metal_loss_ffs.py:248 assess_panel_uniform_loss
structural/structural_analysis/plate_metal_loss_ffs.py:433 assess_plate_local_loss
subsea/capping_stack/containment_capacity.py:133 check_containment
subsea/capping_stack/deployment.py:131 feasibility
subsea/capping_stack/deployment.py:132 feasibility
subsea/capping_stack/interface_check.py:112 check_compatibility
subsea/catenary_riser/report.py:85 _status_of
subsea/catenary_riser/report.py:161 FatigueResult.status
subsea/catenary_riser/simple_catenary.py:297 SimpleCatenaryAnalyzer.check_design_limits
subsea/catenary_riser/simple_catenary.py:300 SimpleCatenaryAnalyzer.check_design_limits
subsea/catenary_riser/simple_catenary.py:303 SimpleCatenaryAnalyzer.check_design_limits
subsea/connectors/bending_analysis.py:74 bending_from_radius
subsea/connectors/connector_design.py:217 verify_connector
subsea/connectors/connector_design.py:217 verify_connector
subsea/flexible_pipes/bend_stiffener.py:132 screen_bend_stiffener
subsea/flexible_pipes/design_checks_17J.py:438 verify_flexible_pipe
subsea/flexible_pipes/static_configuration.py:73 _criterion
subsea/flexible_pipes/static_configuration.py:74 _criterion
subsea/hipps/overpressure.py:120 overpressure_envelope
subsea/lift_design_basis.py:271 screen_case
subsea/manifolds/design_checks.py:53 MudmatScreen.passed
subsea/manifolds/design_checks.py:53 MudmatScreen.passed
subsea/manifolds/design_checks.py:79 HeaderScreen.passed
subsea/manifolds/design_checks.py:107 LoadCaseScreen.passed
subsea/manifolds/flow_aggregator.py:114 aggregate_flow
subsea/mooring_analysis/designer.py:405 MooringDesigner.analyze_intact_condition
subsea/mooring_analysis/designer.py:506 MooringDesigner.analyze_damaged_condition
subsea/mooring_analysis/screening.py:99 api_2sk_strength
subsea/mooring_analysis/screening.py:141 dnv_e301_strength
subsea/mooring_analysis/screening.py:217 dnv_e301_2010_strength
subsea/on_bottom_stability/e305_simplified.py:334 evaluate_case
subsea/on_bottom_stability/simplified.py:348 check_vertical_stability
subsea/pipeline/calculations/stress_calculations.py:234 APISTD2RDCalculations.calculate_method1_limits
subsea/pipeline/free_span/span_onset_screening.py:141 SpanOnsetScreening.screening_flags
subsea/pipeline/free_span/span_onset_screening.py:142 SpanOnsetScreening.screening_flags
subsea/pipeline/global_buckling/hobbs_lateral.py:344 screen_modes
subsea/pipeline/lateral_buckling.py:176 LateralBuckling.calculateLateralBuckling
subsea/pipeline/lateral_buckling.py:178 LateralBuckling.calculateLateralBuckling
subsea/pipeline/pipeline_pressure.py:892 api_propagating_buckle_check
subsea/pipeline/pipeline_pressure_dnv.py:178 dnv_external_collapse_check
subsea/pipeline/pipeline_pressure_dnv.py:245 dnv_propagating_buckle_check
subsea/pipeline/pipeline_pressure_dnv.py:331 dnv_combined_loading_check
subsea/pipeline/pipeline_pressure_workflow.py:259 api_combined_loading_check
subsea/pipeline/pipeline_pressure_workflow.py:394 WallThicknessSizingWorkflow.run
subsea/pipeline/span_rectification.py:42 design_rectification
subsea/pipeline/upheaval_buckling.py:167 UpheavalBuckling.get_cover_check
subsea/riser/buoyancy_supported_riser.py:120 _case
subsea/riser/buoyancy_supported_riser.py:127 _case
subsea/riser/riser_case_screening.py:117 screen_riser_cases
subsea/riser/ttr_screening.py:65 TTRScreenResult.tension_factor_within_criterion
subsea/rov/interface_checks.py:117 check_interface
subsea/rov/interface_checks.py:120 check_interface
subsea/rov/interface_checks.py:122 check_interface
subsea/rov/seastate_limits.py:127 seastate_operability
subsea/rov/seastate_limits.py:319 rao_based_operability
subsea/rov/tool_library.py:80 _satisfies
subsea/structural_checks/api_rp2a.py:207 _check
subsea/trees/design_checks.py:200 tree_rating_check
subsea/trees/design_checks.py:201 tree_rating_check
subsea/trees/design_checks.py:202 tree_rating_check
subsea/trees/flow_capacity.py:78 flow_handoff
subsea/trees/flow_capacity.py:79 flow_handoff
subsea/umbilicals/chemical_flow.py:192 DeliveryResult.is_feasible
subsea/umbilicals/lay_analysis.py:140 analyze_lay
subsea/umbilicals/lay_analysis.py:189 analyze_lay
subsea/umbilicals/umbilical_sizing.py:89 _check
subsea/umbilicals/umbilical_sizing.py:89 _check
subsea/viv_analysis/frequency_calculator.py:343 FrequencyCalculator.check_stability
synthetic_rope_mooring_fatigue/workflow.py:234 _line_summary
synthetic_rope_mooring_fatigue/workflow.py:235 _line_summary
synthetic_rope_mooring_fatigue/workflow.py:236 _line_summary
technical_safety/accidental_loads.py:98 ShipImpactResult.within_design_energy
tug/bollard_pull.py:145 escort_force
tug/emissions.py:188 fuel_and_emissions
tug/stability_girting.py:268 is_self_righting
tug/towline.py:175 towline_load
vessel_seakeeping/workflow.py:70 router
vessel_seakeeping/workflow.py:72 router
vessel_seakeeping/workflow.py:100 router
viv_screening/workflow.py:66 router
viv_screening/workflow.py:75 router
well/drilling/casing_seats.py:408 kick_tolerance
well/drilling/dual_gradient.py:399 DualGradientScreen._interval_feasible
well/tubulars/casing_design.py:362 check_collapse
well/tubulars/casing_design.py:380 _pressure_mode_result
well/tubulars/casing_design.py:443 check_tension
well/tubulars/casing_design.py:480 check_triaxial
well/tubulars/casing_design.py:586 grade_sour_ok
well/tubulars/sucker_rod.py:135 SuckerRod.goodman_check
wind/vortex.py:130 vortex_check
wind_energy/installation.py:87 simulate_operation
wind_energy/installation.py:90 simulate_operation
wind_energy/monopile.py:213 size_monopile
wind_energy/monopile.py:213 size_monopile
wind_energy/monopile_checks.py:543 _size_one
wind_energy/monopile_checks.py:546 _size_one
wind_energy/monopile_checks.py:551 _size_one
wind_energy/monopile_checks.py:551 _size_one
wind_energy/monopile_checks.py:637 _fatigue
workflows/installation_assumed_envelope.py:96 _channel_check
workflows/installation_full_report.py:90 _findings
workflows/installation_response_metrics.py:104 _criterion
workflows/subsea_lowering.py:229 _checks
workflows/subsea_lowering.py:231 _checks
```

## Left plain

### Already carries its own tolerance

The module states its own allowance for rounding; a second one would change the verdict it documents.

```text
cathodic_protection/anode_sizing.py:562 if net_mass_kg / density_kg_m3 > math.pi * radius_m**2 * length_m * (1 + 1e-9):
corrosion/galvanic_screening.py:140 if delta_v <= allowable_delta_v + 1e-12:
data_systems/data_manager/configuration.py:342 if abs(wt - expected_wt) > 1e-6:
drilling_riser/global_model/qualification.py:26 row["status"] = "PASS" if abs(dev) <= tolerance + 1e-12 else "FAIL"
drilling_riser/postprocess/checks.py:74 self.passed = self.u <= 1.0 + U_TOL
drilling_riser/postprocess/evaluate.py:181 passed = fit.mpm <= 1.0 + U_TOL
drilling_riser/stackup_drawing/reconcile.py:1790 ok = abs(float(a) - float(f)) <= 1e-9
drilling_riser/stackup_drawing/reconcile.py:2350 abs(pts[0][0] - (table_x1 - WARN_INSET)) <= PX_TOL
drilling_riser/stackup_drawing/reconcile.py:2351 and abs(pts[0][1] - (yc + 5)) <= PX_TOL
drilling_riser/stackup_drawing/schema.py:427 float(host.bottom_el_m) - 1e-9 <= float(comp.bottom_el_m)
drilling_riser/stackup_drawing/schema.py:428 and float(comp.top_el_m) <= float(host.top_el_m) + 1e-9
fatigue/counting_contract.py:249 if ranges.size and max_range > span + tol:
hull_girder_screening/workflow.py:451 elif curve.x_m[0] > 1e-9 or curve.x_m[-1] < length - 1e-9:
hull_girder_screening/workflow.py:451 elif curve.x_m[0] > 1e-9 or curve.x_m[-1] < length - 1e-9:
hydrodynamics/diffraction/long_wave_limits.py:167 verdict = ("not_implausible" if abs(difference) <= allowed or math.isclose(
hydrodynamics/diffraction/long_wave_limits.py:181 verdict = ("not_implausible" if difference <= allowed or math.isclose(
hydrodynamics/hull_library/mesh_scaler.py:239 normals_ok = has_panels and bool(np.all(dots > -1e-6))
infrastructure/base_solvers/structural/base.py:283 if dist < 1e-10:
installation/pipelay/ils/surrogate.py:121 if not p.lower - slack <= value <= p.upper + slack:
marine_ops/installation/go_no_go.py:193 state=CriterionState.PASS if margin >= -1e-9 else CriterionState.FAIL,
marine_ops/marine_analysis/validation/validate_catenary.py:194 pythagorean_ok = abs(calc_total - results.total_tension_fairlead) / calc_total < 1e-6
marine_ops/marine_analysis/validation/validate_catenary.py:200 catenary_ok = abs(calc_a - results.catenary_parameter) / calc_a < 1e-6
marine_ops/marine_analysis/validation/validate_catenary.py:226 monotonic_ok = bool(np.all(np.diff(T, 2) >= -1e-9 * results.horizontal_tension)) and bool(
naval_architecture/hull_girder_smith.py:113 return bool(self.sigma_u_mpa < self.fy_mpa * (1.0 - 1e-9))
naval_architecture/hull_ingest.py:1339 if waterline_z > depth + tolerance:
orcaflex/viv_screening.py:264 and self.effective_tension <= -critical * (1 - 1e-9))
orcawave/reporting/sections/qa_summary.py:47 ok = diag_min >= -1e-6
solvers/openfoam/force_cycle_average.py:362 and fit["rms_residual"] <= max(abs(fit["amplitude"]), 1e-9)
solvers/openfoam/force_cycle_average.py:370 if fit["rms_residual"] > max(abs(fit["amplitude"]), 1e-9): reasons.append("residual exceeds amplitude")
solvers/openfoam/resistance_campaign.py:68 return abs(error) <= limit or math.isclose(
solvers/openfoam/validation/referent_free_resistance.py:624 if identity_residual <= 1e-9 + 1e-6 * abs(ct)
solvers/openfoam/warm_start/admissibility.py:331 hop_ok = (hop == "speed" and same and du <= max_du) or (hop == "geometry" and not same and du <= 1e-6)
solvers/openfoam/warm_start/admissibility.py:331 hop_ok = (hop == "speed" and same and du <= max_du) or (hop == "geometry" and not same and du <= 1e-6)
solvers/openfoam/warm_start/checks.py:39 return drift < .01 and wobble < .02 * max(abs(b), 1e-12)
solvers/openfoam/warm_start/checks.py:39 return drift < .01 and wobble < .02 * max(abs(b), 1e-12)
solvers/openfoam/warm_start/checks.py:97 valid &= all(abs(fit[k]-cycle)/max(abs(cycle), 1e-12) < .02 for k in ("aitken_total", "fit_total"))
solvers/orcaflex/modular_generator/slay_probe.py:248 "lift_off_arc": (abs(lift_off_arc - reference["lift_off_arc"]) <= 5 + 1e-12,
solvers/orcaflex/modular_generator/slay_probe.py:250 "departure_angle": (abs(departure_angle - reference["departure_angle"]) <= 3 + 1e-12,
solvers/orcaflex/starting_shape_validation.py:164 if not isfinite(actual) or actual > limit + roundoff:
structural/load_balance.py:82 return abs(value - printed) <= 0.5 * step * (1 + 1e-9)
subsea/control_systems/reliability.py:188 passes = margin >= required - 1e-9
vessel_stability_screening/workflow.py:750 elif condition.kg_fluid_m > limit.kg_limit_m + _kg_tolerance(settings):
visualization/design_tools/manifold_check.py:122 valid = norms > 1e-12
visualization/design_tools/manifold_check.py:128 if mean_norm < 1e-12:
well/completion/pump_down/geometry.py:81 return (drift_diameter - diameter) / 2 >= clearance - 1e-12
well/drilling/dysfunction_detector.py:285 wob_ok = abs(wob_i - baseline_wob) <= self.washout_param_tol * max(baseline_wob, 1e-9)
well/drilling/dysfunction_detector.py:286 rpm_ok = abs(rpm_i - baseline_rpm) <= self.washout_param_tol * max(baseline_rpm, 1e-9)
well/drilling/dysfunction_detector.py:363 wob_ok = abs(wob_i - baseline_wob) <= self.washout_param_tol * max(baseline_wob, 1e-9)
well/drilling/dysfunction_detector.py:364 rpm_ok = abs(rpm_i - baseline_rpm) <= self.washout_param_tol * max(baseline_rpm, 1e-9)
wind_energy/monopile_checks.py:612 if cans[c].wall_m <= thin + 1e-9:
```

### Strict by rule, or physical sign

The rule or the physics excludes the limit itself, or the comparison is the sign of a quantity. Each rule is named beside the comparison in the code.

```text
marine_ops/installation/weather_downtime.py:65 workable = values < activity.hs_limit_m
marine_ops/preload_sequence.py:207 if duration < _decimal_input(criteria.minimum_hold_h):
marine_ops/preload_sequence.py:211 elif rate >= _decimal_input(criteria.settlement_rate_limit_m_h):
marine_ops/preload_sequence.py:265 if any(right.load_kn < left.load_kn and right.depth_m > sample.penetration_m
marine_ops/preload_sequence.py:265 if any(right.load_kn < left.load_kn and right.depth_m > sample.penetration_m
marine_ops/w2w_gangway/operability.py:181 operable = hs[:, None] < [p.hs_limit_m for p in limits]
riser_configuration_screen/workflow.py:94 return {"status": "unavailable" if margin is None else ("pass" if margin >= 0 else "violation"),
riser_configuration_screen/workflow.py:108 if float(configuration["buoyancy_factor"]) <= 1.0:
riser_configuration_screen/workflow.py:111 if float(configuration["hog_fraction"]) <= float(configuration["sag_fraction"]):
tug/stability_girting.py:245 girting_safe=margin > 0 and towline_force_t < crit,
tug/stability_girting.py:245 girting_safe=margin > 0 and towline_force_t < crit,
well/drilling/wellbore_stability.py:277 if fracture > case.pore_pressure_psi:
well/drilling/wellbore_stability.py:279 local_stable = wall_margins(grid) >= 0
well/drilling/wellbore_stability.py:296 np.partition(wall_margins(grid), allowed_nodes, axis=-1)[:, allowed_nodes]
well/drilling/wellbore_stability.py:316 elif fracture <= case.pore_pressure_psi:
well/drilling/wellbore_stability.py:338 "feasible": collapse is not None and ceiling is not None and ceiling > collapse,
well/drilling/wellbore_stability.py:520 "feasible": low is not None and high is not None and high > low,
well/tubulars/casing_design.py:566 is_sour = (pp > H2S_PARTIAL_PRESSURE_THRESHOLD_PSIA
well/tubulars/casing_design.py:567 and total_pressure_psia > p_min)
```

### Software, data and project checks, no engineering limit

File sizes, test timings, forecast records and similar checks.

```text
data_systems/data_procurement/common/stream_handler.py:154 return min_val <= value <= max_val
data_systems/data_procurement/common/stream_handler.py:218 return value < lower_bound or value > upper_bound
data_systems/data_procurement/common/stream_handler.py:218 return value < lower_bound or value > upper_bound
data_systems/data_procurement/common/stream_handler.py:234 return zscore > threshold
data_systems/data_procurement/mooring/client.py:504 if mooring_line['total_length'] < mooring_line['water_depth'] * 1.3:
data_systems/data_procurement/riser/database_clients/pipe_db_client.py:342 if p['burst_pressure_mpa'] >= required_pressure
data_systems/data_scraping/validators/data_validator.py:93 if avg_missing > 0.5:  # More than 50% missing
data_systems/data_scraping/validators/data_validator.py:96 elif avg_missing > 0.2:  # More than 20% missing
data_systems/data_scraping/validators/data_validator.py:118 if results['quality_score'] < 60:
data_systems/data_scraping/validators/validate_ocimf_data.py:129 if pct_complete < 100 and col in ['CXw', 'CYw', 'CMw', 'CXc', 'CYc', 'CMc']:
data_systems/vessel_specs.py:61 and (port is None or 0 < port < 65536)
gis/core/geometry.py:137 self.min_x <= point.x <= self.max_x
gis/core/geometry.py:138 and self.min_y <= point.y <= self.max_y
gis/core/spatial_query.py:156 if bbox1.max_x < bbox2.min_x or bbox2.max_x < bbox1.min_x:
gis/core/spatial_query.py:156 if bbox1.max_x < bbox2.min_x or bbox2.max_x < bbox1.min_x:
gis/core/spatial_query.py:158 if bbox1.max_y < bbox2.min_y or bbox2.max_y < bbox1.min_y:
gis/core/spatial_query.py:158 if bbox1.max_y < bbox2.min_y or bbox2.max_y < bbox1.min_y:
gis/metocean_sources.py:39 and -180 <= longitude <= 180
gis/metocean_sources.py:40 and -90 <= latitude <= 90
infrastructure/base_solvers/benchmarks/benchmark_suite.py:73 if self.metrics.execution_time_ms > self.threshold["max_time_ms"]:
infrastructure/base_solvers/benchmarks/benchmark_suite.py:80 if self.metrics.memory_peak_mb > self.threshold["max_memory_mb"]:
infrastructure/base_solvers/benchmarks/benchmark_suite.py:87 if self.metrics.cpu_percent > self.threshold["max_cpu_percent"]:
infrastructure/base_solvers/benchmarks/benchmark_suite.py:94 if self.metrics.throughput < self.threshold["min_throughput"]:
infrastructure/base_solvers/config/solver_config.py:123 if "min" in spec and value < spec["min"]:
infrastructure/base_solvers/config/solver_config.py:127 if "max" in spec and value > spec["max"]:
infrastructure/base_solvers/viv/shear7_histograms.py:33 if not match or (int(match[1]), int(match[2] or 0)) <= (14, 2):
infrastructure/validation/data_validator.py:108 if avg_missing > 0.5:  # More than 50% missing
infrastructure/validation/data_validator.py:111 elif avg_missing > 0.2:  # More than 20% missing
infrastructure/validation/data_validator.py:133 if results['quality_score'] < 60:
infrastructure/validation/pipeline.py:420 passed=not any(i.severity >= ValidationSeverity.ERROR for i in issues),
infrastructure/validation/pipeline.py:508 passed=not any(i.severity >= ValidationSeverity.ERROR for i in issues),
infrastructure/validation/pipeline.py:581 if max_gap_total > 30:  # More than 30 degrees missing
marine_ops/marine_analysis/profiling/optimization_report.py:92 status = "[OK] EXCELLENT" if pass_rate >= 90 else "⚠ GOOD" if pass_rate >= 70 else "[FAIL] NEEDS IMPROVEMENT"
marine_ops/marine_analysis/profiling/optimization_report.py:92 status = "[OK] EXCELLENT" if pass_rate >= 90 else "⚠ GOOD" if pass_rate >= 70 else "[FAIL] NEEDS IMPROVEMENT"
marine_ops/marine_analysis/profiling/profile_modules.py:167 meets_target = avg_time_ms < target_ms
marine_ops/marine_analysis/profiling/profile_modules.py:234 meets_target = avg_time_ms < target_ms
marine_ops/marine_analysis/profiling/profile_modules.py:307 meets_target = avg_time_ms < target_ms
marine_ops/marine_analysis/profiling/profile_modules.py:399 meets_target = avg_time_ms < target_ms
power/datacenter/models.py:149 and 0.0 < self.efficiency <= 1.0
solvers/orcaflex/core/configuration.py:435 if self.parallel.enabled and self.parallel.num_threads > 50:
solvers/orcaflex/orcaflex_converter_enhanced.py:367 return file_path.stat().st_size > 100
solvers/orcaflex/orcaflex_converter_enhanced.py:373 return file_path.stat().st_size > 10
solvers/orcaflex/parallel_runner.py:105 if self.failed > self.limit:
solvers/orcaflex/resource_audit.py:295 "status": "WITHIN_BUDGET" if demand <= cpu_budget else "EXCEEDS_BUDGET",
solvers/orcaflex/results_analysis/anomaly_detection.py:337 if limit.min_value is not None and value < limit.min_value:
solvers/orcaflex/results_analysis/anomaly_detection.py:342 elif limit.max_value is not None and value > limit.max_value:
solvers/orcaflex/results_analysis/anomaly_detection.py:348 elif limit.warning_min is not None and value < limit.warning_min:
solvers/orcaflex/results_analysis/anomaly_detection.py:353 elif limit.warning_max is not None and value > limit.warning_max:
solvers/orcaflex/results_analysis/comparative_analysis.py:320 'is_significant': p_value < 0.05,
solvers/orcaflex/results_analysis/comparative_analysis.py:416 is_significant = p_value < 0.05
solvers/orcaflex/results_analysis/comparative_analysis.py:517 result.is_significant = bool(p_adj < alpha)
solvers/orcaflex/results_analysis/comparative_analysis.py:556 is_significant = p_value < (1 - confidence_level)
solvers/orcaflex/results_analysis/comparative_analysis.py:912 if abs(percent_diff) < 5:
solvers/orcaflex/results_analysis/data_validator.py:71 return self.overall_score >= min_score and not any(
solvers/orcaflex/results_analysis/data_validator.py:323 if missing_pct > missing_threshold:
solvers/orcaflex/results_analysis/data_validator.py:432 if min_val < limits['min']:
solvers/orcaflex/results_analysis/data_validator.py:444 if max_val > limits['max']:
solvers/orcaflex/results_analysis/data_validator.py:460 if abs(max_val) > typical_max or abs(min_val) > typical_max:
solvers/orcaflex/results_analysis/data_validator.py:460 if abs(max_val) > typical_max or abs(min_val) > typical_max:
solvers/orcaflex/results_analysis/data_validator.py:592 if completeness < 0.8:  # Less than 80% complete
solvers/orcaflex/results_analysis/data_validator.py:614 if max_gap > 45:  # Gap larger than 45 degrees
solvers/orcaflex/results_analysis/data_validator.py:720 if dt_std / dt_mean > 0.1:  # 10% variation
solvers/orcaflex/results_analysis/data_validator.py:741 elif time_range > 365 * 24 * 3600:  # More than a year
solvers/orcaflex/results_analysis/data_validator.py:810 if outlier_rate > 0.05:  # More than 5% outliers
solvers/orcaflex/results_analysis/loading_decoder.py:573 if env.wave_height and env.wave_height > 10:
solvers/orcaflex/results_analysis/loading_decoder.py:576 if env.wind_speed and env.wind_speed > 25:
solvers/orcaflex/results_analysis/loading_decoder.py:580 if validation['completeness_score'] < 0.3:
solvers/orcaflex/results_analysis/statistical_analysis.py:501 'is_normal': p_val > 0.05
solvers/orcaflex/results_analysis/statistical_analysis.py:510 'is_normal': p_val > 0.05
solvers/orcaflex/results_analysis/statistical_analysis.py:518 'is_normal': p_val > 0.05
solvers/orcaflex/universal/model_discovery.py:279 return model_path.exists() and model_path.stat().st_size > 100
solvers/orcaflex/yaml_timestep_validation.py:49 if keys["<<"] or any(keys[key] > 1 for key in RELEVANT):
visualization/design_tools/ai_cad_agent.py:320 if parsed_command.confidence < 0.3:
visualization/design_tools/manifold_check.py:39 if n_st < 2 or n_wl < 2:
visualization/design_tools/manifold_check.py:39 if n_st < 2 or n_wl < 2:
visualization/design_tools/manifold_check.py:55 if dist > threshold:
visualization/design_tools/manifold_check.py:64 if dist > threshold:
visualization/design_tools/manifold_check.py:77 if n_st < 2 or n_wl < 2:
visualization/design_tools/manifold_check.py:77 if n_st < 2 or n_wl < 2:
visualization/design_tools/manifold_check.py:134 if np.dot(n_unit, mean_normal) < -0.3:
workflows/ai_workflows/case_studies/05_wind_farm.py:407 0 <= turbine.x < dimensions['length'] and 0 <= turbine.y < dimensions['width']
workflows/ai_workflows/case_studies/05_wind_farm.py:407 0 <= turbine.x < dimensions['length'] and 0 <= turbine.y < dimensions['width']
workflows/automation/circuit_breaker.py:232 self.failure_times = [t for t in self.failure_times if t > cutoff_time]
workflows/automation/go_by_folder/checkpoint.py:102 if processed_count - self._last_save_count < self._auto_save_interval:
workflows/automation/go_by_folder/learning.py:211 if error_data['count'] > 3 and error_data.get('solutions'):
workflows/automation/go_by_folder/metadata/json_metadata.py:307 'target_met': reduction_percentage >= 99
workflows/automation/go_by_folder/special_files.py:74 return stat.st_nlink > 1
workflows/automation/go_by_folder/special_files.py:246 if dup_list and dup_list[0].get('size', 0) > 50 * 1024:  # >50KB
workflows/automation/memory_lifecycle.py:54 return age_seconds > self.ttl_seconds
workflows/automation/quality_gates.py:356 if total_coverage < failure_threshold:
workflows/automation/quality_gates.py:359 elif total_coverage < warning_threshold:
workflows/automation/quality_gates.py:438 if max_complexity >= failure_complexity:
workflows/automation/quality_gates.py:441 elif max_complexity >= warning_complexity:
workflows/automation/quality_gates.py:611 if coverage_percent < threshold:
workflows/automation/work_stealing_scheduler.py:34 return self.priority >= 4
workflows/automation/work_stealing_scheduler.py:407 return max_queue > self.config['thresholds']['busy_threshold']
workflows/automation/work_stealing_scheduler.py:410 return ratio > self.config['thresholds']['severe_imbalance_ratio']
workflows/automation/workflow_executor.py:533 if failures >= max_failures:
workflows/automation/workflow_executor.py:543 if failures >= max_failures:
workflows/installation_event_audit.py:61 if names != expected or not names <= set(row.get('channels') or {}):
workflows/installation_forecast_report.py:77 verdict = 'Lower observed RMSE' if ar < baseline else 'No advantage over best naive baseline'
workflows/installation_replay.py:189 tolerance=allowed, passed=delta <= allowed))
workflows/mcp_server/orcawave/client/serve_dashboard.py:214 if target_progress >= 100:
workflows/mcp_server/orcawave/core/progress_tracker.py:80 return self.completed_directions >= self.direction_count
workflows/mcp_server/orcawave/quick_start.py:36 if version.major < 3 or (version.major == 3 and version.minor < 9):
workflows/mcp_server/orcawave/quick_start.py:36 if version.major < 3 or (version.major == 3 and version.minor < 9):
workflows/mcp_server/orcawave/vision/vision_analyzer.py:214 if area < mean_area * 0.2:
workflows/mcp_server/orcawave/vision/vision_analyzer.py:220 elif area > mean_area * 3:
workflows/mcp_server/orcawave/vision/vision_analyzer.py:620 return (matches / total) > 0.01  # At least 1% of image
workflows/skills/skill_resolver.py:262 return v >= c
workflows/skills/skill_resolver.py:264 return v > c
workflows/skills/skill_resolver.py:266 return v <= c
workflows/skills/skill_resolver.py:268 return v < c
workflows/skills/skill_resolver.py:357 return skill.major_version > from_major
```

### Numerical quality: solver, mesh, closure or comparison tolerance

The limit is itself a tolerance or a mesh or convergence target. Several bind saved solver evidence.

```text
ansys/cylinder_agreement.py:38 'passes': difference <= tolerance})
ansys/cylinder_criteria.py:32 'limit': str(limit), 'passed': abs(residual) <= limit})
ansys/native_plot_evidence.py:117 if low >= high:
ansys/native_plot_evidence.py:128 if not low <= native_peak <= high:
ansys/native_tensor_audit.py:178 "status": "PASS" if value <= limit.value else "NON_PASS",
ansys/native_tensor_audit.py:308 or not set(keys) <= set(expected)
ansys/native_tensor_audit.py:309 or any(b <= a for a, b in zip(positions, positions[1:]))
ansys/report_generator.py:163 ar_ok = mesh.max_aspect_ratio <= mesh.aspect_ratio_limit
aqg/diffraction.py:340 residual_exact <= Fraction("0.01"),
aqg/diffraction.py:382 failed = sum(r > limit for r, limit in zip(ratios, limits))
aqg/diffraction.py:431 count <= limit,
aqg/diffraction.py:442 estimated <= available,
asset_integrity/assessment/fe_crack_screen.py:139 passed = all(r is not None and abs(r - 1) <= tolerance for r in ratios)
asset_integrity/assessment/fe_crack_screen.py:182 if all(r is not None and low <= r <= high for r in ratios)
asset_integrity/assessment/measurement_sufficiency.py:260 and 0.0 <= metrics["t_margin_in"] < self.ut_tolerance_in):
benchmarks/metrics.py:164 converged=float(np.max(cov_arr)) < SEED_COV_THRESHOLD,
current_loads/codes.py:61 return {"reynolds": re, "reynolds_min": re_min, "below_range": not re > re_min}
drilling_riser/global_model/fatigue_channels.py:73 return abs(top - span) <= rtol * max(abs(span), 1.0)
drilling_riser/global_model/orcaflex_run.py:327 "physical": bool(abs(balance) <= tol and abs(rotary) <= tol)}
drilling_riser/global_model/orcaflex_run.py:327 "physical": bool(abs(balance) <= tol and abs(rotary) <= tol)}
drilling_riser/operability_atlas.py:233 "passes": worst <= TOLERANCE,
drilling_riser/postprocess/evaluate.py:190 passed = fit.mpm > g.allowable
drilling_riser/stackup_drawing/reconcile.py:1164 abs(a - b) <= 0.01
fatigue/counting_contract.py:237 if span > tol:
fatigue/counting_contract.py:241 elif abs(max_range - span) > tol:
fatigue/counting_contract.py:258 if abs(total - expected_half_cycles) > COUNT_ATOL:
fatigue/counting_contract.py:264 if total - expected_half_cycles > COUNT_ATOL:
fatigue/counting_contract.py:280 if span > tol and np.any(inert):
fatigue/counting_contract.py:361 if abs(g_cnt - w_cnt) > COUNT_ATOL:
fatigue/fatlas_benchmark.py:497 np.log10(n[~runout])
fatigue/woehler_fitting.py:284 if np.isnan(TN) or TN <= 1.0:
floating_wind/iea15_mass_basis.py:72 abs(heave - PUBLISHED_DRAFT_HEAVE) <= DRAFT_TOLERANCE),
floating_wind/iea15_mass_basis.py:74 abs(heave_published - PUBLISHED_DRAFT_HEAVE) <= DRAFT_TOLERANCE),
hydrodynamics/added_resistance/reflection.py:57 if abs(point.heading_deg) > 45:
hydrodynamics/added_resistance/reflection.py:60 if evidence.bow_acceleration_m_s2 >= 0.05 * ship.gravity_m_s2:
hydrodynamics/added_resistance/reflection.py:64 if evidence.hs_m > factor * sqrt(ship.length_pp_m / 100):
hydrodynamics/bemrosetta/cli.py:347 elif error > 0.1:
hydrodynamics/bemrosetta/cli.py:408 if np.any(np.diag(matrix) < -_neg_threshold(matrix)):
hydrodynamics/bemrosetta/cli.py:420 if np.any(np.diag(matrix) < -_neg_threshold(matrix)):
hydrodynamics/bemrosetta/mesh/mesh_handler.py:89 if aspect_ratio_max > 10:
hydrodynamics/bemrosetta/mesh/mesh_handler.py:284 return inconsistent_count < max(1, mesh.n_panels * 0.1)
hydrodynamics/bemrosetta/models/solver_metadata.py:94 return self.water_depth == float("inf") or self.water_depth > 500
hydrodynamics/bemrosetta/validators/coefficient_validator.py:161 if np.any(diag < -self._negative_threshold(m)):
hydrodynamics/bemrosetta/validators/coefficient_validator.py:203 if np.any(diag < -self._negative_threshold(m)):
hydrodynamics/bemrosetta/validators/coefficient_validator.py:249 if np.any(np.abs(phase) > 360):
hydrodynamics/capytaine/cylinder_benchmark.py:174 passed = value > limit if operator == ">" else value < limit
hydrodynamics/capytaine/cylinder_benchmark.py:174 passed = value > limit if operator == ">" else value < limit
hydrodynamics/diffraction/benchmark_helpers.py:188 return mag_at_phase_diff / peak_mag < _NEGLIGIBLE_AMPLITUDE_RATIO
hydrodynamics/diffraction/benchmark_verdict.py:139 if any(float(item) < -1.0 or float(item) > 1.0 for item in numeric):
hydrodynamics/diffraction/benchmark_verdict.py:139 if any(float(item) < -1.0 or float(item) > 1.0 for item in numeric):
hydrodynamics/diffraction/cross_solver_acceptance.py:181 ok = worst <= limit
hydrodynamics/diffraction/equilibrium_checks.py:45 if separation > tolerance:
hydrodynamics/diffraction/equilibrium_checks.py:89 if abs(actual - expected) > limit:
hydrodynamics/diffraction/g4_acceptance.py:128 status="PASS" if residual <= evidence.relative_tolerance else "FAIL",
hydrodynamics/diffraction/geometry_quality.py:320 elif spread > 1e-5 * scale:
hydrodynamics/diffraction/geometry_quality.py:348 if num_panels > self.max_panels:
hydrodynamics/diffraction/geometry_quality.py:354 if num_panels < 100:
hydrodynamics/diffraction/geometry_quality.py:461 if coeff_var > self.element_size_tolerance:
hydrodynamics/diffraction/geometry_quality.py:471 size_ok = coeff_var <= self.element_size_tolerance
hydrodynamics/diffraction/geometry_quality.py:576 elif report.passed_checks >= 3:
hydrodynamics/diffraction/long_wave_limits.py:176 verdict = "not_implausible" if abs(observed) <= absolute_tolerance else "implausible"
hydrodynamics/diffraction/multi_solver_comparator.py:1071 comparison.magnitude_stats.rms_error
hydrodynamics/diffraction/multi_solver_comparator.py:1076 and comparison.magnitude_stats.correlation
hydrodynamics/diffraction/multi_solver_comparator.py:1079 and comparison.relative_rms_error
hydrodynamics/diffraction/multi_solver_comparator.py:1185 elif levels.count("FULL") + levels.count("MAJORITY") >= 4:
hydrodynamics/diffraction/output_validator.py:259 if max_mag > 5.0:
hydrodynamics/diffraction/output_validator.py:266 if max_mag > 20.0:
hydrodynamics/diffraction/output_validator.py:313 if min_phase < -180 or max_phase > 360:
hydrodynamics/diffraction/output_validator.py:313 if min_phase < -180 or max_phase > 360:
hydrodynamics/diffraction/output_validator.py:321 if max_val > 1e10:
hydrodynamics/diffraction/output_validator.py:328 if max_val > 1e10:
hydrodynamics/diffraction/output_validator.py:351 if freqs.min_freq > 0.1:
hydrodynamics/diffraction/output_validator.py:358 if freqs.max_freq < 1.5:
hydrodynamics/diffraction/output_validator.py:368 if max_diff / min_diff > 5.0:
hydrodynamics/diffraction/output_validator.py:374 if freqs.count < 20:
hydrodynamics/diffraction/output_validator.py:398 if angular_range < 350:
hydrodynamics/diffraction/output_validator.py:408 if max_diff > 45:
hydrodynamics/diffraction/output_validator.py:414 if heads.count < 8:
hydrodynamics/diffraction/output_validator.py:441 if factor is not None and max_val > amp_limit:
hydrodynamics/diffraction/output_validator.py:477 if symmetry_error > 0.01 * np.max(np.abs(matrix.matrix)):
hydrodynamics/diffraction/output_validator.py:485 if symmetry_error > 0.01 * np.max(np.abs(matrix.matrix)):
hydrodynamics/diffraction/report_builders_header.py:206 mq_status = "PASS" if mq.area_ratio < 10 and mq.panel_count >= 100 else "WARN"
hydrodynamics/diffraction/report_builders_header.py:206 mq_status = "PASS" if mq.area_ratio < 10 and mq.panel_count >= 100 else "WARN"
hydrodynamics/diffraction/report_builders_header.py:248 zeta_status = "LOW" if zeta < 2.0 else "OK"
hydrodynamics/diffraction/report_builders_header.py:339 count_status = "PASS" if mq.panel_count >= 100 else "WARNING"
hydrodynamics/diffraction/report_computations.py:318 elif report_data.gm_transverse < 1.0:
hydrodynamics/diffraction/report_computations.py:326 if report_data.mesh_quality.area_ratio > 10:
hydrodynamics/diffraction/report_computations.py:334 if report_data.mesh_quality.panel_count < 100:
hydrodynamics/diffraction/report_computations.py:353 elif zeta < 2.0:
hydrodynamics/diffraction/wamit_l00_validation.py:154 if calc_peak > bands.null_abs_floor:
hydrodynamics/hull_library/analysis_setup.py:380 if not worst <= max_rao_scale_deviation:
hydrodynamics/hull_library/column_pontoon_form.py:236 passed=bool(np.all(relative <= 0.005)))
hydrodynamics/hull_library/column_pontoon_form.py:267 report.edge_ratio_passed = report.max_aspect_ratio <= report.edge_ratio_bound
hydrodynamics/hull_library/mesh_scaler.py:217 return abs(actual - target) / target < tol
hydrodynamics/hull_library/parametric_rao_pilot.py:140 if lower <= frequency <= upper:
hydrodynamics/hull_library/parametric_rao_pilot.py:223 return {"passed": bool(np.all(delta <= bounds)), "omega_rad_s": reference["omega_rad_s"],
hydrodynamics/hull_library/parametric_rao_pilot.py:240 "passed": delta <= criteria["convergence_absolute_tolerance_m_per_m"],
hydrodynamics/hull_library/rao_database.py:290 if val < lo or val > hi:
hydrodynamics/hull_library/rao_database.py:290 if val < lo or val > hi:
hydrodynamics/hull_library/rao_fixture_comparison.py:77 within = bool(np.all(np.abs(difference) <= bounds))
hydrodynamics/hull_library/schematic_generator.py:433 is_forward = station.x_position >= mid_x
hydrodynamics/passing_ship/configuration.py:62 return self.water_depth < 20.0  # Arbitrary threshold
hydrodynamics/passing_ship/preparation.py:207 "passed": all(error <= limit for error, limit in zip(errors, limits))}
hydrodynamics/quad_mesh_quality.py:266 "PASS" if ratio <= criteria.max_edge_ratio else "FAIL", criteria.basis,
hydrodynamics/quad_mesh_quality.py:306 jacobian_ok = jacobian_ok and minimum >= criteria.min_jacobian
hydrodynamics/quad_mesh_quality.py:326 or min(angles) >= criteria.min_angle_deg)
hydrodynamics/quad_mesh_quality.py:328 or max(angles) <= criteria.max_angle_deg))
hydrodynamics/rao_tabulation/reliability.py:87 status = "low_freq_artifact" if frequency < cutoff else "screening_range"
installation/pipelay/ils/surrogate.py:176 if strain > part["maximum_strain"]:
installation/pipelay/ils/train.py:141 fails, accepted = hstrain > limit, usable & (upper <= limit)
installation/pipelay/ils/train.py:141 fails, accepted = hstrain > limit, usable & (upper <= limit)
marine_ops/artificial_lift/dynacard/benchmark/measurements.py:68 if total < minimum_count:
marine_ops/artificial_lift/dynacard/benchmark/measurements.py:84 elif total < minimum_count:
marine_ops/artificial_lift/dynacard/everitt_jennings/adapter.py:251 if float(np.min(loads)) < BUCKLING_DETECTION_LOAD_THRESHOLD_LBS:
marine_ops/artificial_lift/dynacard/finite_difference.py:220 if np.min(loads) < -500:
marine_ops/artificial_lift/dynacard/gear_box_loading.py:366 if time.time() - start_time > 5:
marine_ops/artificial_lift/dynacard/geometry.py:267 return point[axis] <= threshold if keep_below else point[axis] >= threshold
marine_ops/artificial_lift/dynacard/geometry.py:267 return point[axis] <= threshold if keep_below else point[axis] >= threshold
marine_ops/artificial_lift/dynacard/physics.py:192 if np.min(loads) < BUCKLING_DETECTION_LOAD_THRESHOLD_LBS:
marine_ops/artificial_lift/dynacard/poc_settings.py:340 return static_peak_load_lbs < rod_weight_air_lbs * buoyancy_factor
marine_ops/artificial_lift/dynacard/rod_buckling.py:514 compressive_load > sinusoidal_critical
marine_ops/artificial_lift/dynacard/rod_buckling.py:516 self.result.helical_buckling_detected = compressive_load > helical_critical
marine_ops/artificial_lift/dynacard/rod_pump/card_metrics.py:87 if minimum_load_lb > rod_weight_in_air_lb:
marine_ops/artificial_lift/dynacard/rod_pump/card_metrics.py:100 and minimum_load_lb > buoyant_rod_weight_lb
marine_ops/artificial_lift/dynacard/rod_pump/kinematics.py:51 return abs(self.value - other.value) <= (self.uncertainty + other.uncertainty)
marine_ops/artificial_lift/dynacard/rod_pump/surface_undulations.py:190 if all(i.lower_s <= period <= i.upper_s for i in intervals)
marine_ops/artificial_lift/dynacard/solver.py:368 metrics["load_nrmse_pct"] <= COMPARISON_LOAD_NRMSE_LIMIT_PCT
marine_ops/installation/hanging_monopile_checks.py:221 "limit": limit, "passed": bool(error <= limit)})
marine_ops/marine_analysis/hydrodynamic_coefficients/coefficients.py:126 is_valid = bool(max_error < tolerance)
marine_ops/marine_analysis/parsers/aqwa_lis_parser.py:362 if set(stripped) <= {'-'}:
marine_ops/marine_analysis/parsers/aqwa_lis_parser.py:376 return -180 <= direction <= 360
marine_ops/marine_analysis/rao_validators.py:1056 if amplitude_error <= amplitude_tolerance * 100 and phase_error <= phase_tolerance:
marine_ops/marine_analysis/rao_validators.py:1056 if amplitude_error <= amplitude_tolerance * 100 and phase_error <= phase_tolerance:
marine_ops/marine_analysis/rao_validators.py:1059 elif amplitude_error <= amplitude_tolerance * 200 or phase_error <= phase_tolerance * 2:
marine_ops/marine_analysis/rao_validators.py:1059 elif amplitude_error <= amplitude_tolerance * 200 or phase_error <= phase_tolerance * 2:
marine_ops/marine_analysis/rao_validators.py:1067 if actual_amplitude < 0.1:
marine_ops/marine_analysis/rao_validators.py:1070 elif actual_amplitude < 0.3:
marine_ops/marine_analysis/rao_validators.py:1148 is_within = expected_range[0] <= peak_period <= expected_range[1]
marine_ops/marine_analysis/rao_validators.py:1159 if distance < 2.0:  # Within 2s of expected range
marine_ops/marine_analysis/validation/validate_catenary.py:98 print(f"  Error:     {H_error:>12.3f}%  {'✓ PASS' if H_error < 1.0 else '✗ FAIL'}")
marine_ops/marine_analysis/validation/validate_catenary.py:103 print(f"  Error:     {V_error:>12.3f}%  {'✓ PASS' if V_error < 1.0 else '✗ FAIL'}")
marine_ops/marine_analysis/validation/validate_catenary.py:108 print(f"  Error:     {T_error:>12.3f}%  {'✓ PASS' if T_error < 1.0 else '✗ FAIL'}")
marine_ops/marine_analysis/validation/validate_catenary.py:111 all_pass = H_error < 1.0 and V_error < 1.0 and T_error < 1.0
marine_ops/marine_analysis/validation/validate_catenary.py:111 all_pass = H_error < 1.0 and V_error < 1.0 and T_error < 1.0
marine_ops/marine_analysis/validation/validate_catenary.py:111 all_pass = H_error < 1.0 and V_error < 1.0 and T_error < 1.0
marine_ops/marine_analysis/validation/validate_catenary.py:210 elongation_ok = abs(calc_elong - results.elongation) / calc_elong < 1e-4
marine_ops/marine_analysis/validation/validate_catenary.py:219 length_ok = abs(total_length - params.length) / params.length < 1e-3
marine_ops/marine_analysis/validation/validate_phase2.py:372 if results['statistics']['max_error'] > tolerance:
marine_ops/marine_analysis/validation/validate_phase2.py:473 if results['statistics']['added_mass']['max_error'] > tolerance:
marine_ops/marine_analysis/validation/validate_phase2.py:477 if results['statistics']['damping']['max_error'] > tolerance:
marine_ops/marine_analysis/validation/validate_phase2.py:1075 {'✅ Pass' if self.ocimf_results.get('statistics', {}).get('mean_error', 0) < 1.0 else '❌ Fail'}
marine_ops/marine_analysis/validation/validate_phase2.py:1083 {'✅ Pass' if self.ocimf_results.get('statistics', {}).get('max_error', 0) < 1.0 else '❌ Fail'}
marine_ops/marine_analysis/validation/validate_phase2.py:1121 {'✅ Pass' if self.hydro_results.get('statistics', {}).get('added_mass', {}).get('max_error', 0) < 5.0 else '❌
marine_ops/marine_analysis/validation/validate_phase2.py:1130 {'✅ Pass' if self.hydro_results.get('statistics', {}).get('damping', {}).get('max_error', 0) < 5.0 else '❌ Fai
marine_ops/marine_engineering/hydrodynamic_coefficients/coefficients.py:126 is_valid = bool(max_error < tolerance)
marine_ops/vessel_db/audit.py:94 return abs(a - b) / base > tol
marine_ops/vessel_db/loader.py:252 if fs <= cs or cs <= fs:
marine_ops/vessel_db/loader.py:252 if fs <= cs or cs <= fs:
naval_architecture/heeled_hydrostatics.py:242 step_ok = lo < d_new < hi
naval_architecture/hull_cap.py:314 and min(a[0], b[0]) <= p[0] <= max(a[0], b[0])
naval_architecture/hull_cap.py:315 and min(a[1], b[1]) <= p[1] <= max(a[1], b[1])
naval_architecture/hull_cap.py:353 _cross2(a, b, p) >= -eps
naval_architecture/hull_cap.py:354 and _cross2(b, c, p) >= -eps
naval_architecture/hull_cap.py:355 and _cross2(c, a, p) >= -eps
naval_architecture/hull_cap.py:430 if turn < (eps if strict else -eps):
naval_architecture/hull_girder_screening.py:719 closure_ok = abs(frac_sf) <= closure_tolerance and abs(frac_bm) <= closure_tolerance
naval_architecture/hull_girder_screening.py:719 closure_ok = abs(frac_sf) <= closure_tolerance and abs(frac_bm) <= closure_tolerance
naval_architecture/hull_ingest.py:255 return low <= length_m <= high
naval_architecture/kcs_geometry.py:446 nonmanifold_edge_count=sum(1 for c in edges.values() if c > 2),
naval_architecture/resistance_trim_comparison.py:143 return abs(residual) <= tolerance
naval_architecture/solid_occlusion.py:141 self.bbox_min[k] - pad <= point[k] <= self.bbox_max[k] + pad
naval_architecture/solid_occlusion.py:305 lo[k] <= solid.bbox_max[k] and hi[k] >= solid.bbox_min[k]
naval_architecture/solid_occlusion.py:305 lo[k] <= solid.bbox_max[k] and hi[k] >= solid.bbox_min[k]
naval_architecture/symmetry_cut.py:224 self.kept.consistency <= VOLUME_CONSISTENCY_TOLERANCE
naval_architecture/symmetry_cut.py:225 and self.discarded.consistency <= VOLUME_CONSISTENCY_TOLERANCE
naval_architecture/symmetry_cut.py:226 and self.closure_error <= VOLUME_CONSISTENCY_TOLERANCE
orcawave/panel_mesh.py:241 v[2] >= -0.001 for panel in mesh.panels for v in panel.vertices
orcawave/reporting/sections/qa_summary.py:64 ok = 0.8 <= heave <= 1.2
parametric/generate.py:722 "passes": worst <= tolerance,
residual/skill.py:47 return skill_gain(rmse_before, rmse_after) > noise_sigma
signal_processing/signal_analysis/orcaflex/error_handling.py:397 if z_max > 10:
solvers/benchmark/compare.py:128 row["timing"] = ("SLOWER" if ratio > slower_ratio
solvers/benchmark/compare.py:129 else "FASTER" if ratio < 1 / slower_ratio else "OK")
solvers/benchmark/report.py:133 if isinstance(repeats, int) and n_ok < repeats:
solvers/blender_automation/converters/mesh_exporter.py:327 result["meets_target"] = file_size_mb <= target_size_mb
solvers/ghs/comparison.py:83 passed=abs(actual-expected[key])<=tol
solvers/ghs/runner.py:58 if count>=MAX_EVENTS:failures.append('event_limit');break
solvers/gmsh_meshing/_tank_fixture_gmsh.py:306 return abs(ymin - top) <= tolerance and abs(ymax - top) <= tolerance
solvers/gmsh_meshing/_tank_fixture_gmsh.py:306 return abs(ymin - top) <= tolerance and abs(ymax - top) <= tolerance
solvers/gmsh_meshing/models.py:73 self.min_jacobian > 0.1 and
solvers/gmsh_meshing/models.py:74 self.max_aspect_ratio < 10.0 and
solvers/gmsh_meshing/models.py:75 self.max_skewness < 0.9
solvers/gmsh_meshing/models.py:82 self.min_jacobian > 0.3 and
solvers/gmsh_meshing/models.py:83 self.max_aspect_ratio < 5.0 and
solvers/gmsh_meshing/models.py:84 self.max_skewness < 0.7
solvers/gmsh_meshing/spool_pilot.py:166 if not isfinite(actual) or abs(actual - expected) / expected > VOLUME_REL_TOL:
solvers/gmsh_meshing/spool_pilot.py:177 if not isfinite(actual) or abs(actual - expected) > tolerance:
solvers/gmsh_meshing/spool_pilot.py:187 if not ELEMENT_COUNT_BAND[0] <= n <= ELEMENT_COUNT_BAND[1]:
solvers/gmsh_meshing/spool_pilot.py:194 not isfinite(v) or v < MIN_SIGNED_INVERSE_CONDITION_NUMBER
solvers/mystran/convergence.py:80 return last is not None and last <= self.tolerance
solvers/mystran/convergence.py:93 return all(b <= a for a, b in zip(changes, changes[1:]))
solvers/openfoam/convergence_audit.py:54 amp_ok = row["amp_ok_at"] is not None and row["amp_ok_at"] <= r["last_iteration"]
solvers/openfoam/convergence_audit.py:55 cyc_ok = row["cycle_change_pct"] is not None and row["cycle_change_pct"] < gate
solvers/openfoam/effective_time_controls.py:350 if difference <= limit:
solvers/openfoam/force_cycle_average.py:122 within = np.abs(means - final_mean) <= tolerance
solvers/openfoam/force_cycle_average.py:239 verdict = "decaying" if ratio < 0.8 else "rising" if ratio > 1.25 else "flat"
solvers/openfoam/force_cycle_average.py:239 verdict = "decaying" if ratio < 0.8 else "rising" if ratio > 1.25 else "flat"
solvers/openfoam/force_cycle_average.py:356 period_ok = 0.3 <= fit["period"] / measured_period <= 3.0
solvers/openfoam/force_cycle_average.py:386 out.get("cycle_power_gate", False) or (agreement is not None and agreement <= 2.0)
solvers/openfoam/gravity_conduit.py:644 return max(z_source, z_dest) > conduit.invert_elevation
solvers/openfoam/hull_domain.py:354 aft_ok, lateral_ok = lo[0] <= aft_x, lateral >= width
solvers/openfoam/hull_domain.py:354 aft_ok, lateral_ok = lo[0] <= aft_x, lateral >= width
solvers/openfoam/hull_free_surface.py:106 return self.cells_per_wavelength >= self.required_cells_per_wavelength
solvers/openfoam/hull_refinement_edges.py:124 return xy_transition_angle_deg(
solvers/openfoam/ladder_mesh_gate.py:198 passed = record.severe_faces <= limit and record.error_faces == 0
solvers/openfoam/near_wall_acceptance.py:92 y_pass = (lower <= Fraction(str(measurement.y_plus_min))
solvers/openfoam/near_wall_acceptance.py:98 coverage_pass = coverage >= Fraction(str(criteria.minimum_coverage))
solvers/openfoam/near_wall_acceptance.py:138 and spread <= Fraction(str(criteria.maximum_coverage_spread)))
solvers/openfoam/phase_volume_gate.py:258 passed = drifts[i_max] <= tol
solvers/openfoam/region_refinement.py:142 return self.level_required > self.level
solvers/openfoam/resistance_campaign.py:257 "status": "PASS" if gci["gci_medium_pct"] <= threshold else "FAIL",
solvers/openfoam/runner.py:794 return self.elapsed_seconds > self.budget_seconds
solvers/openfoam/time_history.py:817 mass_ok = rel_residual <= cfg.mass_balance_rtol
solvers/openfoam/validation/__init__.py:194 return self.relative_error(quantity, measured) <= self.tolerance
solvers/openfoam/validation/double_body_form_factor.py:211 violated = one_plus_k < FORM_FACTOR_FLOOR
solvers/openfoam/validation/double_body_form_factor.py:256 elif lo <= one_plus_k <= hi:
solvers/openfoam/validation/double_body_form_factor.py:266 elif one_plus_k < lo:
solvers/openfoam/validation/double_body_form_factor.py:363 stable = max(drift, half_range) <= FORCE_STABILITY_BUDGET
solvers/openfoam/validation/kcs_step1.py:140 "passed": drift <= limits["maximum_relative_drift"] and fluctuation <= limits["maximum_relative_std"]}
solvers/openfoam/validation/kcs_step1.py:140 "passed": drift <= limits["maximum_relative_drift"] and fluctuation <= limits["maximum_relative_std"]}
solvers/openfoam/validation/kcs_step1.py:154 "passed": drift <= limit["maximum_absolute_drift"] and std <= limit["maximum_absolute_std"]}
solvers/openfoam/validation/kcs_step1.py:154 "passed": drift <= limit["maximum_absolute_drift"] and std <= limit["maximum_absolute_std"]}
solvers/openfoam/validation/kcs_step1.py:171 passed = (yp["max"] <= mesh["maximum_y_plus"]
solvers/openfoam/validation/kcs_step1.py:172 and surface["dx_m"] / lpp <= mesh["maximum_dx_over_lpp"]
solvers/openfoam/validation/kcs_step1.py:173 and surface["dz_m"] / lpp <= mesh["maximum_dz_over_lpp"]
solvers/openfoam/validation/kcs_step1.py:174 and all(residuals[k] <= limit for k, limit in policy["residual_limits"].items()))
solvers/openfoam/validation/kcs_step1.py:248 "absolute_tolerance": bound, "passed": abs(actual - expected) <= bound}
solvers/openfoam/validation/kcs_step1.py:359 gci_passed = all(g["gci_fine_pct"] <= policy["gci"]["maximum_fine_percent"] for g in gci.values())
solvers/openfoam/validation/maccamy_fuchs.py:741 within_force = force_rel_error <= MACCAMY_FUCHS_FORCE_TOLERANCE
solvers/openfoam/validation/maccamy_fuchs.py:742 within_phase = abs(phase_lead_error) <= PHASE_TOLERANCE_DEG
solvers/openfoam/validation/maccamy_fuchs.py:747 within_period = math.isfinite(period_error) and period_error <= LOADING_PERIOD_TOLERANCE
solvers/openfoam/validation/referent_free_resistance.py:267 adequate = samples >= AVERAGING_WINDOW_MIN_SAMPLES
solvers/openfoam/validation/referent_free_resistance.py:459 base["refinement_ratio_adequate"] = r21 >= MIN_REFINEMENT_RATIO
solvers/openfoam/validation/referent_free_resistance.py:503 base["refinement_ratio_adequate"] = min(r21, r32) >= MIN_REFINEMENT_RATIO
solvers/openfoam/validation/referent_free_resistance.py:666 if lo <= implied_k1 <= hi:
solvers/openfoam/validation/ship_resistance.py:336 "passed": abs(error) <= SHIP_RESISTANCE_CT_TOLERANCE,
solvers/openfoam/validation/ship_resistance.py:355 "passed_low_bound": error >= SHIP_RESISTANCE_CP_TOLERANCE_LOW,
solvers/openfoam/validation/ship_resistance.py:356 "passed_high_bound": error <= SHIP_RESISTANCE_CP_TOLERANCE_HIGH,
solvers/openfoam/validation/ship_resistance.py:358 SHIP_RESISTANCE_CP_TOLERANCE_LOW
solvers/openfoam/validation/ship_resistance.py:381 "passed": abs(error) <= SHIP_RESISTANCE_CV_TOLERANCE,
solvers/openfoam/validation/ship_resistance.py:424 "passed": epsilon <= SHIP_RESISTANCE_MESH_CONSISTENCY_THRESHOLD,
solvers/openfoam/validation/ship_resistance.py:1073 "holds": abs(coeffs["cp"] + coeffs["cv"] - coeffs["ct"])
solvers/openfoam/validation/sloshing_2d_analysis.py:208 "within_tolerance": float(rel_err <= SLOSHING_FREQ_TOLERANCE),
solvers/openfoam/validation/wave_excited_body_rao.py:267 "within_band": bool(rel_err <= band),
solvers/openfoam/validation/wave_tank.py:123 valid = math.isfinite(kh) and 0.0 < kh < SHALLOW_WATER_KH_LIMIT
solvers/openfoam/vent_runup.py:100 checks["volume"] = "PASS" if max_deviation <= tolerance_pct else "FAIL"
solvers/openfoam/vent_runup.py:103 and max(gaps) <= max_sample_gap_s):
solvers/openfoam/wall_treatment.py:64 return min(self.values) > LOG_LAW_MIN and max(self.values) < LOG_LAW_MAX
solvers/openfoam/wall_treatment.py:64 return min(self.values) > LOG_LAW_MIN and max(self.values) < LOG_LAW_MAX
solvers/openfoam/warm_start/admissibility.py:270 fit_cycle_ok = fit_cycle_delta is not None and fit_cycle_delta <= .02
solvers/openfoam/warm_start/checks.py:82 if visc_ref is not None and current >= checkpoint:
solvers/openfoam/warm_start/checks.py:88 if current <= .75 * n_cold:
solvers/openfoam/warm_start/cli.py:49 float(processor_latest.name) > float(serial_latest.name)))
solvers/openfoam/warm_start/decision.py:53 decision = "WARM" if ev >= margin else "COLD_BY_EV"
solvers/openfoam/warm_start/record.py:39 int(h.get("iterations", self.n_cold + 1)) <= .75 * self.n_cold]
solvers/openfoam/wave_cut.py:39 return (max(y_values) - min(y_values) > 1.0e-6
solvers/openfoam/wave_cut.py:40 and max(abs(value - 0.5) for value in alpha_values) < 0.05)
solvers/openfoam/wave_cut.py:181 "eta_range_within_1p5_m": min(eta) >= -1.5 and max(eta) <= 1.5,
solvers/openfoam/wave_cut.py:181 "eta_range_within_1p5_m": min(eta) >= -1.5 and max(eta) <= 1.5,
solvers/openfoam/wave_cut.py:183 first_rms is not None and 0.1 <= first_rms <= 0.5),
solvers/openfoam/wave_cut.py:186 and abs(crest_wavelength - wavelength) <= 0.15 * wavelength),
solvers/orcaflex/model_generator/__init__.py:413 elif hs > 20.0:
solvers/orcaflex/modular_generator/slay_probe.py:243 "wire_length": (5 <= wire_length <= 15, "Tensioner wire must remain between 5 and 15 m"),
solvers/orcaflex/modular_generator/slay_probe.py:246 0 <= overbend_strain <= s1_limit and last_support_force == 0,
solvers/orcaflex/modular_input_validation/utils.py:92 return diff_percent <= tolerance_percent
solvers/orcaflex/modular_input_validation/utils.py:107 if min_value is not None and value < min_value:
solvers/orcaflex/modular_input_validation/utils.py:109 if max_value is not None and value > max_value:
solvers/orcaflex/mooring.py:563 if tension_difference > tolerance:
solvers/orcaflex/mooring_analysis/comprehensive_analysis/config.py:220 if self.fender.warning_utilization >= self.fender.critical_utilization:
solvers/orcaflex/mooring_analysis/comprehensive_analysis/pretension.py:194 elif metrics.convergence_percentage >= 75:
solvers/orcaflex/mooring_tension_iteration/tension_analyzer.py:97 return error_pct <= tolerance or error <= min_tolerance_kn
solvers/orcaflex/mooring_tension_iteration/tension_analyzer.py:97 return error_pct <= tolerance or error <= min_tolerance_kn
solvers/orcaflex/operability_analysis.py:322 else f'⚠️ WARNING{note}' if x > 0.9
solvers/orcaflex/reporting/extractors/aggregator.py:153 verdict="PASS" if worst < 3.0 else "WARNING",
solvers/orcaflex/reporting/extractors/mesh_extractor.py:42 verdict="PASS" if worst_ratio < 3.0 else "WARNING",
solvers/orcaflex/reporting/models/mesh.py:24 return "PASS" if self.max_adjacent_ratio < MESH_ADJACENT_RATIO_LIMIT else "WARNING"
solvers/orcaflex/visualization.py:1248 status = '✓ Balanced' if balance < 10 else '⚠ Imbalanced'
structural/fatigue_apps/validate_load_scaling_interactive.py:142 is_correct = abs(calculated - expected) < 0.001
structural/fatigue_apps/validate_load_scaling_interactive.py:212 is_correct = abs(calculated - expected) < 0.001
structural/fatigue_apps/validate_load_scaling_interactive.py:390 wind_check = abs(wind_ratio - wind_scale) < 0.01
structural/fatigue_apps/validate_load_scaling_interactive.py:395 wave_check = abs(wave_ratio - wave_scale) < 0.01
structural/fatigue_apps/validate_load_scaling_interactive.py:475 occurrence_check = abs(total_occurrence - 100.0) < 0.1
structural/load_balance.py:80 return abs(value) < 10 ** (-significant)
structural/pressure_transfer.py:184 passed = all(abs(delta) <= limit for delta, limit in zip(differences, limits))
structural/result_comparison.py:310 status="PASS" if magnitude <= allowed else "FAIL",
subsea/capping_stack/interface_check.py:119 if abs(stack.bore_inch - wellhead.bore_inch) > bore_tolerance_inch:
subsea/pipeline/calculations/pipe_properties.py:216 return abs(wall_thickness - expected_wall_thickness) <= tolerance
well/hydrostatics.py:185 return abs(_finite(return_line_pa, "return_line_pa") - expected) <= tolerance_pa
```

### Input validation or range of validity

Refuses an input, or states whether a formula applies.

```text
asset_integrity/assessment/measurement_sufficiency.py:210 if metrics["n_readings"] < self.min_readings:
asset_integrity/circumferential_defect.py:257 "within_lambda_limit": bool(lam <= _PART5_LAMBDA_MAX),
asset_integrity/dnv_rp_f101.py:796 return (lo < value if lo_open else lo <= value) and value <= hi
asset_integrity/dnv_rp_f101.py:796 return (lo < value if lo_open else lo <= value) and value <= hi
asset_integrity/dnv_rp_f101.py:796 return (lo < value if lo_open else lo <= value) and value <= hi
code_checks/stored_energy.py:56 value >= minimum if inclusive else value > minimum
code_checks/stored_energy.py:56 value >= minimum if inclusive else value > minimum
drilling_riser/operations_envelope.py:413 np.degrees(np.abs(slope)).max() <= SMALL_ANGLE_LIMIT_DEG
drilling_riser/riser_response.py:134 return largest > self.small_angle_limit_deg
infrastructure/base_solvers/structural/buckling/elastic_buckling.py:94 if self.num_modes < 1:
infrastructure/base_solvers/structural/config.py:202 if 'min' in schema and value < schema['min']:
infrastructure/base_solvers/structural/config.py:207 if 'max' in schema and value > schema['max']:
infrastructure/base_solvers/structural/stress/von_mises.py:77 if 'nu' not in self.material_properties or not (0 <= self.material_properties['nu'] <= 0.5):
marine_ops/reservoir/analysis.py:121 return min(self.top_depth, self.base_depth) <= depth <= max(self.top_depth, self.base_depth)
materials/ffs_material_library.py:330 if abs(dt) > _MC_WINDOW_DEGC:
naval_architecture/compliance.py:53 valid = 0 < value <= 1
naval_architecture/hull_girder_strength.py:69 return WAVE_LENGTH_RANGE_M[0] <= length_m <= WAVE_LENGTH_RANGE_M[1]
naval_architecture/ship_dimensions.py:127 if not _is_number(cb) or not 0 < float(cb) <= 1:
naval_architecture/ship_dimensions.py:135 and float(full_load) < float(displacement)
naval_architecture/tanker_size_classes.py:104 return (not self.is_point) and self.min <= value < self.max
structural/fatigue_apps/__main__.py:238 if not all(1 <= s <= 8 for s in strut_list):
subsea/lift_flow_screening.py:43 return finite_number(value) and self.lower <= value <= self.upper
subsea/pipeline/free_span/span_natural_frequency.py:72 valid = valid and value >= minimum
```

### State, band or class; not a pass or fail

Selects a formula, regime, colour band or label, or the next trial of a search.

```text
ansys/mudmat.py:86 if ecc_mm * 2.0 >= self.mat_length_mm:
ansys/padeye.py:64 if not (r < xc < self.plate_width_mm - r):
ansys/padeye.py:66 if not (r < yc < self.plate_height_mm - r):
asset_integrity/assessment/crack_fad.py:337 return result.lr <= result.lr_max and result.kr <= result.f_lr
asset_integrity/assessment/crack_fad.py:337 return result.lr <= result.lr_max and result.kr <= result.f_lr
asset_integrity/assessment/ffs_decision.py:456 if m < m_a + b.monitor_band:
asset_integrity/assessment/ffs_decision.py:488 if life < b.repair_life_yr:
asset_integrity/assessment/level3_escalation.py:150 if rsf is not None and rsf < floor:
asset_integrity/assessment/measurement_sufficiency.py:186 if rsf < _SEVERE_RSF_FLOOR:
asset_integrity/assessment/measurement_sufficiency.py:223 if atype == "GML" and metrics["cov"] is not None and metrics["cov"] > self.max_cov_gml:
asset_integrity/assessment/measurement_sufficiency.py:236 if atype == "LML" and 0 < metrics["profile_cells"] < self.min_lml_profile_cells:
asset_integrity/circumferential_defect.py:343 if d >= t else Applicability()
asset_integrity/custom/PipeCapacity.py:951 if sigma[index] > x >= sigma[index + 1]:
asset_integrity/custom/PipeCapacity.py:959 if self.get_stress() > x:
asset_integrity/dent_assessment.py:328 if dent_depth_in / length > 0.5:
asset_integrity/ffs_acceptance_curves.py:276 if mid['pressure_margin_psi'] >= 0:
asset_integrity/pipeline_skill.py:229 if metal_loss_fraction >= 0.80:
cathodic_protection/abs_ships.py:352 "mass": selected >= counts["mass"],
cathodic_protection/abs_ships.py:353 "initial_current_output": selected >= counts["initial_current_output"],
cathodic_protection/abs_ships.py:354 "mean_current_output": selected >= counts["mean_current_output"],
cathodic_protection/abs_ships.py:355 "final_current_output": selected >= counts["final_current_output"],
cathodic_protection/anode_depletion.py:194 is_depleted = mass_consumed >= usable_mass or measured_depleted
cathodic_protection/anode_selection.py:162 if limits.max_count is not None and count > limits.max_count:
cathodic_protection/anode_sizing.py:105 return length >= ratio * width and length >= ratio * thickness
cathodic_protection/anode_sizing.py:105 return length >= ratio * width and length >= ratio * thickness
cathodic_protection/b401_structures_phases.py:231 family["mass_shortfall_kg"] > 0.0
cathodic_protection/iccp_design.py:433 exceeds = units_required > 1
fatigue/_scf_details.py:158 if 0.1 <= ratio <= 2.0:
fatigue/_scf_details.py:160 elif 2.0 < ratio <= 20.0:
fatigue/sn_library.py:1302 result = [c for c in result if c.m1 >= min_slope]
fatigue/sn_library.py:1304 result = [c for c in result if c.m1 <= max_slope]
geotechnical/gravity_base.py:213 if base.embedment_m > short:
geotechnical/scour.py:253 status = "AT_OR_ABOVE_THRESHOLD" if current >= critical else "BELOW_THRESHOLD"
geotechnical/tabulated_py_curves.py:281 if result < multiple:
hull_wastage_screen/buckling.py:48 if any(local[k]["lower_bound_mm"] > local[k]["as_built_mm"] for k in keys):
hull_wastage_screen/pitting.py:45 if intensity >= limit and status != "RENEW":
hull_wastage_screen/screen.py:74 "AGE_THRESHOLD_MET" if age > 10 else "NOT_APPLICABLE")
hydrodynamics/fender_design.py:1556 passed = [r for en, r in zip(energies, reactions) if en <= e]
infrastructure/base_solvers/hydrodynamics/cathodic_protection.py:1803 if not (0.7 <= utilization_factor <= 0.95):
infrastructure/base_solvers/hydrodynamics/cp_sacrificial_anode_b401.py:109 return L >= kernel.FLUSH_LENGTH_RATIO * max(width_m, thickness_m)
infrastructure/base_solvers/structural/utils/post_processing.py:111 'status': 'critical' if sf < 0.5 else 'warning'
marine_ops/marine_engineering/mooring_analysis/component_database.py:436 suitable = candidates[candidates['mbl'] >= target_mbl]
naval_architecture/appendage_submergence.py:116 return self.min_clearance_m > 0.0
naval_architecture/barge_longitudinal_strength.py:189 special_consideration=barge.breadth_m / barge.depth_m > 4,
naval_architecture/imo_weather_criterion.py:371 if beam_m / draft_m >= 3.5:
naval_architecture/imo_weather_criterion.py:373 if not -0.3 <= kg_m / draft_m - 1.0 <= 0.5:
naval_architecture/imo_weather_criterion.py:375 if period >= 20.0:
naval_architecture/loading_computer.py:506 if status == "pass" and abs(damage.x_center_m - hull.length_m / 2.0) > tol:
naval_architecture/maneuverability.py:102 return directional_stability_criterion(
naval_architecture/vessel_stability_screening.py:1102 return criterion.margin is not None and criterion.margin >= 0.0
orcaflex/installation_analysis.py:374 if self.sling_angle_deg > 60:
orcaflex/installation_analysis.py:378 if self.portable_unit_mgw_t is not None and self.portable_unit_mgw_t > 100:
orcaflex/installation_analysis.py:382 if self.num_slings > 4:
structural/analysis/wall_thickness_codes/dnv_st_f201.py:210 if pi - pe > details["p_b"]:
structural/fatigue/__init__.py:346 if damage < 0.1:
structural/fatigue/analysis.py:560 'is_above_fatigue_limit': stress_range > self.sn_curve.fatigue_limit,
structural/fatigue/analysis.py:911 if total_damage < 0.1:
structural/fatigue/fatigue_reliability.py:176 "safety_margin_std": float(np.sqrt(sigma_g_sq)) if sigma_g_sq > 0 else 0.0,
structural/pipe_capacity/common/PipeCapacity.py:1171 if sigma[index] > x >= sigma[index + 1]:
structural/pipe_capacity/common/PipeCapacity.py:1179 if self.get_stress() > x:
structural/pipe_capacity/custom/PipeCapacity.py:1479 if sigma[index] > x >= sigma[index + 1]:
structural/pipe_capacity/custom/PipeCapacity.py:1487 if self.get_stress() > x:
subsea/flexible_pipes/configuration_comparison.py:239 result.value <= limit.value
subsea/flexible_pipes/configuration_comparison.py:241 else result.value >= limit.value
subsea/hipps/sil_analysis.py:197 meets_target=int(sil) >= int(target),
subsea/pipeline/free_span/__init__.py:312 if result_i.damage_per_year > max_damage:
subsea/pipeline/free_span/span_natural_frequency.py:179 return self._inp.effective_axial_force_N > -self.critical_compressive_load_N
subsea/viv_analysis/screening.py:167 elif reduced_velocity > 0 and margin > -1.0:
subsea/viv_analysis/screening.py:167 elif reduced_velocity > 0 and margin > -1.0:
subsea/viv_analysis/screening.py:500 return lo <= value <= hi
viv_screening/in_line_f105.py:105 return v_r_high * self.gamma_f > low and v_r_low * self.gamma_f < high
viv_screening/in_line_f105.py:105 return v_r_high * self.gamma_f > low and v_r_low * self.gamma_f < high
viv_screening/workflow.py:194 if any(row["cf_lock_in"] and row["A_over_D"] > 0.8 for row in rows):
viv_screening/workflow.py:201 if last_vr >= min(CF_LOCK_IN_VR[0], il_lower):
viv_screening/workflow.py:206 if not 300 <= viv.reynolds_number <= 1e7:
well/drilling/casing_seats.py:508 if max_lo > min_hi:
well/drilling/casing_seats.py:520 if lo_n > min_hi:
wind_energy/installation.py:59 is_bad = i < hs.size and bad[i]
wind_energy/monopile.py:207 governs = "strength" if t_req >= t_min else "API minimum wall"
wind_energy/monopile_checks.py:479 c.governs = "frequency" if extra else ("strength" if t >= t_min else "API minimum wall")
wind_energy/monopile_checks.py:518 if length > z_max:
wind_energy/monopile_checks.py:549 if length > z_max:
```
