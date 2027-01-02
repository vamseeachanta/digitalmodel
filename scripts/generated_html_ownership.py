# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Reasoned classifications used by the generated HTML freshness census.

This census is scoped to ``docs/api/**`` and it is **no longer the only
census** (#1961).

Two holes were found in it by manual sweep rather than by any check. One
leaking page sat inside ``docs/api/**`` but inside ``PAGE_EXCLUSIONS``, which
means a producer exists but is not deterministically reproducible -- so the
drift gate never regenerates it and no PR that hand-edits it fails. A second,
near-duplicate page sat outside ``docs/api/**`` entirely and was therefore
outside this census altogether.

``scripts/legal/check_protected_identifiers.py`` covers the complete tracked
tree returned by ``git ls-files``, with every path classified and an
unanticipated path scanned rather than skipped, so a leak cannot survive by
living somewhere this file does not look. A named subset of generated artifacts
is additionally digested by ``scripts/legal/public_surface_snapshot.py``, so a
hand-edit to one of them moves the public-surface snapshot even when nothing
regenerates it; that subset is declared in
``scripts/legal/protected-surface-v1.json`` under ``generated_census`` and is
deliberately not limited to ``docs/api/**``.

Nothing here changes what this census does. It records what it does *not* do,
so the next reader does not mistake its scope for coverage.
"""

from pathlib import Path


DISCOVERY_FALSE_POSITIVES = {
    "scripts/audits/edition_labels.py": (
        "scans src files (html among them) for edition labels and writes the "
        "docs/audits edition-label Markdown and JSON, not docs/api pages"
    ),
    "scripts/attestation_manifest.py": (
        "writes a caller-selected attestation summary, not committed docs/api pages"
    ),
    "scripts/capabilities/build_onepagers.py": (
        "writes JSON capability cards, not docs/api HTML"
    ),
    "scripts/cfd/build_calm_water_study.py": (
        "writes native records and docs/domains HTML, not docs/api pages"
    ),
    "scripts/riser_capability/build_cwo_riser_worked_configurations.py": (
        "writes one caller-selected HTML case, or the committed JSON, Markdown and SVG "
        "under docs/domains/risers/worked-configurations, not docs/api; "
        "tests/riser_capability/test_cwo_riser_worked_configurations.py verifies "
        "byte reproduction"
    ),
    "scripts/reporting/build_reference_jacket_analysis.py": (
        "renders the reference-jacket analysis under docs/domains, not docs/api; "
        "dedicated reporting tests verify byte reproduction"
    ),
    "scripts/reporting/report_evidence_audit.py": (
        "writes docs/audits/module-report-evidence.json and "
        "docs/audits/module-report-evidence.html, not docs/api pages; "
        "command: python scripts/reporting/report_evidence_audit.py --root . "
        "--observations docs/audits/module-report-evidence.json "
        "--out-dir docs/audits; inputs: the JSON observations, the Git tree at "
        "its inspection_revision and current bytes of its frozen source_files; "
        "tests/reporting/test_report_evidence_audit.py checks output stability "
        "and stale-input handling without executing report builders"
    ),
    "scripts/reports/build_bha_database_module_report.py": (
        "renders the BHA database analysis under "
        "docs/reports/modules/bha_database, not docs/api; "
        "tests/reporting/test_bha_database_module_report.py verifies "
        "byte reproduction, digest bindings and hand arithmetic"
    ),
    "scripts/reports/build_capping_stack_module_report.py": (
        "renders the scalar capping-stack analysis under docs/reports/modules/capping_stack, "
        "not docs/api; tests/reporting/test_capping_stack_module_report.py verifies "
        "byte-identical rebuilds and independent hand balances"
    ),
    "scripts/reports/build_catenary_riser_module_report.py": (
        "renders the catenary riser static-path analysis under "
        "docs/reports/modules/catenary_riser, not docs/api; "
        "tests/reporting/test_catenary_riser_module_report.py verifies "
        "byte reproduction, digest bindings and hand arithmetic"
    ),
    "scripts/reports/build_offshore_container_module_report.py": (
        "renders the offshore-container screening analysis under "
        "docs/reports/modules/offshore_container, not docs/api; "
        "tests/reporting/test_offshore_container_module_report.py verifies "
        "byte reproduction, digest bindings and hand arithmetic"
    ),
    "scripts/reports/build_structural_analysis_buckling_module_report.py": (
        "renders the structural_analysis buckling analysis under "
        "docs/reports/modules/structural_analysis_buckling, not docs/api; it "
        "matches only through the DNV-RP-C201 PDF link (rules.dnv.com/docs/...); "
        "tests/reporting/test_structural_analysis_buckling_module_report.py "
        "verifies byte-identical rebuilds, digest bindings and hand values"
    ),
    "scripts/reports/build_structural_analysis_beams_module_report.py": (
        "renders the structural_analysis beam-case and section analysis under "
        "docs/reports/modules/structural_analysis_beams, not docs/api; "
        "tests/reporting/test_structural_analysis_beams_module_report.py verifies "
        "byte reproduction, digest bindings and hand calculations"
    ),
    "scripts/reports/build_structural_fe_module_report.py": (
        "renders the structural FE workflow analysis under "
        "docs/reports/modules/structural_fe, not docs/api; "
        "tests/reporting/test_structural_fe_module_report.py verifies "
        "byte reproduction, digest bindings and hand arithmetic"
    ),
    "scripts/reports/build_manifolds_module_report.py": (
        "renders the subsea manifolds analysis under "
        "docs/reports/modules/manifolds, not docs/api; "
        "tests/reporting/test_manifolds_module_report.py verifies "
        "byte reproduction, digest bindings and hand arithmetic"
    ),
    "scripts/reports/build_materials_module_report.py": (
        "renders the materials grade-matrix and line-pipe analysis under "
        "docs/reports/modules/materials, not docs/api; "
        "tests/reporting/test_materials_module_report.py verifies "
        "byte reproduction, digest bindings and hand arithmetic"
    ),
    "scripts/reports/build_production_engineering_module_report.py": (
        "renders the production engineering inflow performance analysis under "
        "docs/reports/modules/production_engineering, not docs/api; "
        "tests/reporting/test_production_engineering_module_report.py verifies "
        "byte reproduction, digest bindings and hand arithmetic"
    ),
    "scripts/reports/build_process_diagrams_module_report.py": (
        "renders the process_diagrams P&ID grammar, geometry and sheet-check analysis under "
        "docs/reports/modules/process_diagrams, not docs/api; "
        "tests/reporting/test_process_diagrams_module_report.py verifies "
        "byte reproduction, digest bindings and hand derivations"
    ),
    "scripts/reports/build_safety_case_module_report.py": (
        "renders the safety-case ALARP and MAH register analysis under "
        "docs/reports/modules/safety_case, not docs/api; "
        "tests/reporting/test_safety_case_module_report.py verifies "
        "byte reproduction, digest bindings and hand arithmetic"
    ),
    "scripts/reports/build_well_barriers_module_report.py": (
        "renders the well barriers pressure-test and cement-bond analysis under "
        "docs/reports/modules/well_barriers, not docs/api; "
        "tests/reporting/test_well_barriers_module_report.py verifies "
        "byte reproduction, digest bindings and hand arithmetic"
    ),
    "scripts/reports/build_seismic_module_report.py": (
        "renders the seismic analysis under docs/reports/modules/seismic, "
        "not docs/api; tests/reporting/test_seismic_module_report.py verifies "
        "byte reproduction, digest bindings and hand calculations"
    ),
    "scripts/reports/build_signal_processing_module_report.py": (
        "renders the signal-processing core rainflow and spectral analysis under "
        "docs/reports/modules/signal_processing, not docs/api; "
        "tests/reporting/test_signal_processing_module_report.py verifies "
        "byte reproduction, digest bindings and hand arithmetic"
    ),
    "scripts/reports/build_riser_bom_module_report.py": (
        "renders the riser BOM costing analysis under "
        "docs/reports/modules/riser_bom, not docs/api; "
        "tests/reporting/test_riser_bom_module_report.py verifies "
        "byte reproduction, digest bindings and hand arithmetic"
    ),
    "scripts/reports/build_viv_screening_module_report.py": (
        "renders the viv_screening analysis under docs/reports/modules/viv_screening, "
        "not docs/api; tests/reporting/test_viv_screening_module_report.py verifies "
        "byte reproduction, digest bindings and hand calculations"
    ),
    "scripts/reports/build_w2w_gangway_module_report.py": (
        "renders the walk-to-work gangway analysis under "
        "docs/reports/modules/w2w_gangway, not docs/api; "
        "tests/reporting/test_w2w_gangway_module_report.py verifies "
        "byte reproduction, digest bindings and hand arithmetic"
    ),
    "scripts/reports/build_viv_analysis_module_report.py": (
        "renders the VIV analysis vortex shedding core analysis under "
        "docs/reports/modules/viv_analysis, not docs/api; "
        "tests/reporting/test_viv_analysis_module_report.py verifies "
        "byte reproduction, digest bindings and hand arithmetic"
    ),
    "scripts/reports/build_nde_module_report.py": (
        "renders the NDE pulse timing analysis under "
        "docs/reports/modules/nde, not docs/api; "
        "tests/reporting/test_nde_module_report.py verifies "
        "byte reproduction, digest bindings and hand arithmetic"
    ),
    "scripts/reports/build_tank_gauging_module_report.py": (
        "renders the tank gauging sounding-to-GM-loss analysis under "
        "docs/reports/modules/tank_gauging, not docs/api; "
        "tests/reporting/test_tank_gauging_module_report.py verifies "
        "byte reproduction, digest bindings and hand arithmetic"
    ),
    "scripts/reports/build_rov_module_report.py": (
        "renders the ROV intervention module report under "
        "docs/reports/modules/rov, not docs/api; "
        "tests/reporting/test_rov_module_report.py verifies "
        "byte reproduction, digest bindings and hand arithmetic"
    ),
    "scripts/reports/build_current_loads_module_report.py": (
        "renders the current loads module report under "
        "docs/reports/modules/current_loads, not docs/api; "
        "tests/reporting/test_current_loads_module_report.py verifies "
        "byte reproduction, digest bindings and hand arithmetic"
    ),
    "scripts/reports/build_installation_pamphlet_module_report.py": (
        "renders the installation pamphlet splash-zone analysis under "
        "docs/reports/modules/installation_pamphlet, not docs/api; "
        "tests/reporting/test_installation_pamphlet_module_report.py verifies "
        "byte reproduction, digest bindings and hand arithmetic"
    ),
    "scripts/reports/build_riser_database_module_report.py": (
        "renders the riser_database core review under "
        "docs/reports/modules/riser_database, not docs/api; "
        "tests/reporting/test_riser_database_module_report.py verifies "
        "byte reproduction, digest bindings and hand counts"
    ),
    "scripts/reports/build_riser_results_module_report.py": (
        "renders the riser results exchange analysis under "
        "docs/reports/modules/riser_results, not docs/api; "
        "tests/reporting/test_riser_results_module_report.py verifies "
        "byte reproduction, digest bindings and hand arithmetic"
    ),
    "scripts/reports/build_jumper_installation_module_report.py": (
        "renders the jumper installation load-screen analysis under "
        "docs/reports/modules/jumper_installation, not docs/api; "
        "tests/reporting/test_jumper_installation_module_report.py verifies "
        "byte reproduction, digest bindings and hand arithmetic"
    ),
    "scripts/reports/build_vessel_db_module_report.py": (
        "renders the vessel_db mass-properties analysis under "
        "docs/reports/modules/vessel_db, not docs/api; "
        "tests/reporting/test_vessel_db_module_report.py verifies "
        "byte reproduction, digest bindings and hand arithmetic"
    ),
    "scripts/reports/build_pipe_cross_section_module_report.py": (
        "renders the pipe cross-section analysis under "
        "docs/reports/modules/pipe_cross_section, not docs/api; "
        "tests/reporting/test_pipe_cross_section_module_report.py verifies "
        "byte reproduction, digest bindings and hand arithmetic"
    ),
    "scripts/reports/build_pump_down_module_report.py": (
        "renders the pump-down conveyance analysis under "
        "docs/reports/modules/pump_down, not docs/api; "
        "tests/reporting/test_pump_down_module_report.py verifies "
        "byte reproduction, digest bindings and hand arithmetic"
    ),
    "scripts/reports/build_control_systems_module_report.py": (
        "renders the subsea control-systems analysis under "
        "docs/reports/modules/control_systems, not docs/api; "
        "tests/reporting/test_control_systems_module_report.py verifies "
        "byte reproduction, digest bindings and hand arithmetic"
    ),
    "scripts/reports/build_intervention_module_report.py": (
        "renders the well intervention analysis under "
        "docs/reports/modules/intervention, not docs/api; "
        "tests/reporting/test_intervention_module_report.py verifies "
        "byte reproduction, digest bindings and hand arithmetic"
    ),
    "scripts/reports/build_on_bottom_stability_module_report.py": (
        "renders the on-bottom stability absolute-check analysis under "
        "docs/reports/modules/on_bottom_stability, not docs/api; "
        "tests/reporting/test_on_bottom_stability_module_report.py verifies "
        "byte reproduction, digest bindings and hand arithmetic"
    ),
    "scripts/reports/build_riser_fatigue_module_report.py": (
        "renders the riser fatigue touchdown-core analysis under "
        "docs/reports/modules/riser_fatigue, not docs/api; "
        "tests/reporting/test_riser_fatigue_module_report.py verifies "
        "byte reproduction, digest bindings and hand arithmetic"
    ),
    "scripts/reports/build_cathodic_protection_module_report.py": (
        "renders the cathodic protection formula-kernel analysis under "
        "docs/reports/modules/cathodic_protection, not docs/api; "
        "tests/reporting/test_cathodic_protection_module_report.py verifies "
        "byte reproduction, digest bindings and hand arithmetic"
    ),
    "scripts/reports/build_jumper_tools_module_report.py": (
        "renders the subsea jumper tools analysis under "
        "docs/reports/modules/jumper_tools, not docs/api; "
        "tests/reporting/test_jumper_tools_module_report.py verifies "
        "byte reproduction, digest bindings and hand arithmetic"
    ),
    "scripts/reports/build_mooring_analysis_module_report.py": (
        "renders the mooring catenary analysis under "
        "docs/reports/modules/mooring_analysis, not docs/api; "
        "tests/reporting/test_mooring_analysis_module_report.py verifies "
        "byte reproduction, digest bindings and hand arithmetic"
    ),
    "scripts/reports/build_motion_forecast_module_report.py": (
        "renders the motion_forecast analysis under docs/reports/modules/motion_forecast, "
        "not docs/api; tests/reporting/test_motion_forecast_module_report.py verifies "
        "byte reproduction, digest bindings and hand calculations"
    ),
    "scripts/reports/build_parachute_module_report.py": (
        "renders the parachute analysis under docs/reports/modules/parachute, "
        "not docs/api; tests/reporting/test_parachute_module_report.py verifies "
        "byte reproduction, digest bindings and independent arithmetic"
    ),
    "scripts/reports/build_passing_ship_module_report.py": (
        "renders the passing-ship analysis under docs/reports/modules/passing_ship, "
        "not docs/api; tests/reporting/test_passing_ship_module_report.py verifies "
        "byte reproduction, digest bindings and independent hand integrals"
    ),
    "scripts/reports/build_vertical_riser_module_report.py": (
        "renders the vertical riser joint-property analysis under "
        "docs/reports/modules/vertical_riser, not docs/api; "
        "tests/reporting/test_vertical_riser_module_report.py verifies "
        "byte reproduction, digest bindings and hand arithmetic"
    ),
    "scripts/reports/build_subsea_trees_connectors_module_report.py": (
        "renders docs/reports/modules/subsea_trees_connectors. "
        "tests/reporting/test_subsea_trees_connectors_module_report.py checks "
        "rebuilds, source digests and independent calculations"
    ),
    "scripts/reports/build_hipps_module_report.py": (
        "renders the HIPPS analysis under docs/reports/modules/hipps, "
        "not docs/api; tests/reporting/test_hipps_module_report.py verifies "
        "byte reproduction, digest bindings and hand calculations"
    ),
    "scripts/reports/build_economics_module_report.py": (
        "renders the economics analysis under docs/reports/modules/economics, "
        "not docs/api; tests/reporting/test_economics_module_report.py verifies "
        "byte reproduction, digest bindings and hand calculations"
    ),
    "scripts/reports/build_uncertainty_module_report.py": (
        "renders the uncertainty analysis under docs/reports/modules/uncertainty, "
        "not docs/api; tests/reporting/test_uncertainty_module_report.py verifies "
        "byte reproduction, digest bindings and hand calculations"
    ),
    "scripts/reports/build_corrosion_allowance_module_report.py": (
        "renders the corrosion_allowance analysis under docs/reports/modules/corrosion_allowance, "
        "not docs/api; tests/reporting/test_corrosion_allowance_module_report.py verifies "
        "byte reproduction, digest bindings and hand calculations"
    ),
    "scripts/reports/build_cross_sections_module_report.py": (
        "renders the subsea cross-sections analysis under "
        "docs/reports/modules/cross_sections, not docs/api; "
        "tests/reporting/test_cross_sections_module_report.py verifies "
        "byte reproduction, digest bindings and hand arithmetic"
    ),
    "scripts/reports/build_hull_wastage_screen_module_report.py": (
        "renders the hull_wastage_screen analysis under docs/reports/modules/hull_wastage_screen, "
        "not docs/api; tests/reporting/test_hull_wastage_screen_module_report.py verifies "
        "byte reproduction, digest bindings and hand calculations"
    ),
    "scripts/reports/build_rao_analysis_module_report.py": (
        "renders the RAO-analysis check review under "
        "docs/reports/modules/rao_analysis, not docs/api; "
        "tests/reporting/test_rao_analysis_module_report.py verifies "
        "byte reproduction, digest bindings and hand arithmetic"
    ),
    "scripts/reports/build_reservoir_module_report.py": (
        "renders the reservoir analysis under docs/reports/modules/reservoir, "
        "not docs/api; tests/reporting/test_reservoir_module_report.py verifies "
        "byte reproduction, digest bindings and hand calculations"
    ),
    "scripts/reports/build_code_checks_module_report.py": (
        "renders the code_checks analysis under docs/reports/modules/code_checks, "
        "not docs/api; tests/reporting/test_code_checks_module_report.py verifies "
        "byte reproduction, digest bindings and hand calculations"
    ),
    "scripts/reports/build_code_sensitivity_module_report.py": (
        "renders the code_sensitivity analysis under docs/reports/modules/code_sensitivity, "
        "not docs/api; tests/reporting/test_code_sensitivity_module_report.py verifies "
        "byte reproduction, digest bindings and hand calculations"
    ),
    "scripts/reports/build_field_development_module_report.py": (
        "renders the field_development analysis under "
        "docs/reports/modules/field_development, not docs/api; "
        "tests/reporting/test_field_development_module_report.py verifies "
        "byte reproduction, digest bindings and hand calculations"
    ),
    "scripts/reports/build_field_development_cost_estimators_module_report.py": (
        "renders the field_development CAPEX and OPEX estimator analysis under "
        "docs/reports/modules/field_development_cost_estimators, not docs/api; "
        "tests/reporting/test_field_development_cost_estimators_module_report.py verifies "
        "byte reproduction, digest bindings and hand calculations"
    ),
    "scripts/reports/build_field_development_depth_workability_module_report.py": (
        "renders the field_development depth workability analysis under "
        "docs/reports/modules/field_development_depth_workability, not docs/api; "
        "tests/reporting/test_field_development_depth_workability_module_report.py verifies "
        "byte reproduction, digest bindings and hand calculations"
    ),
    "scripts/reports/build_field_development_cost_estimation_module_report.py": (
        "renders the field_development topsides cost analysis under "
        "docs/reports/modules/field_development_cost_estimation, not docs/api; "
        "tests/reporting/test_field_development_cost_estimation_module_report.py verifies "
        "byte reproduction, digest bindings and hand calculations"
    ),
    "scripts/reports/build_field_development_facility_sizing_module_report.py": (
        "renders the field_development water-injection pump power analysis under "
        "docs/reports/modules/field_development_facility_sizing, not docs/api; "
        "tests/reporting/test_field_development_facility_sizing_module_report.py verifies "
        "byte reproduction, digest bindings and hand calculations"
    ),
    "scripts/reports/build_field_development_architecture_patterns_module_report.py": (
        "renders the field_development subsea architecture pattern statistics under "
        "docs/reports/modules/field_development_architecture_patterns, not docs/api; "
        "tests/reporting/test_field_development_architecture_patterns_module_report.py verifies "
        "byte reproduction, digest bindings and hand calculations"
    ),
    "scripts/reports/build_field_development_subsea_architecture_module_report.py": (
        "renders the field_development manifold selection over supplied candidates under "
        "docs/reports/modules/field_development_subsea_architecture, not docs/api; "
        "tests/reporting/test_field_development_subsea_architecture_module_report.py verifies "
        "byte reproduction, digest bindings and hand calculations"
    ),
    "scripts/reports/build_field_development_water_production_module_report.py": (
        "renders the field_development conditional water and liquid rates under "
        "docs/reports/modules/field_development_water_production, not docs/api; "
        "tests/reporting/test_field_development_water_production_module_report.py verifies "
        "byte reproduction, digest bindings and hand calculations"
    ),
    "scripts/reports/build_field_development_stranded_barrels_module_report.py": (
        "renders the field_development stranded and deferred barrels range under "
        "docs/reports/modules/field_development_stranded_barrels, not docs/api; "
        "tests/reporting/test_field_development_stranded_barrels_module_report.py verifies "
        "byte reproduction, digest bindings and hand calculations"
    ),
    "scripts/reports/build_field_development_lng_train_energy_module_report.py": (
        "renders the field_development LNG train energy and mass balance analysis under "
        "docs/reports/modules/field_development_lng_train_energy, not docs/api; "
        "tests/reporting/test_field_development_lng_train_energy_module_report.py verifies "
        "byte reproduction, digest bindings and hand calculations"
    ),
    "scripts/reports/build_field_development_concept_selection_module_report.py": (
        "renders the field_development host concept ranking under "
        "docs/reports/modules/field_development_concept_selection, not docs/api; "
        "tests/reporting/test_field_development_concept_selection_module_report.py verifies "
        "byte reproduction, digest bindings and hand calculations"
    ),
    "scripts/reports/build_field_development_concept_screening_module_report.py": (
        "renders the field_development four-axis concept screening under "
        "docs/reports/modules/field_development_concept_screening, not docs/api; "
        "tests/reporting/test_field_development_concept_screening_module_report.py verifies "
        "byte reproduction, digest bindings and hand calculations"
    ),
    "scripts/reports/build_field_development_economics_module_report.py": (
        "renders docs/reports/modules/field_development_economics/index.html "
        "outside docs/api. The economics module report test checks byte reproduction, "
        "hand calculations and the published NPV and IRR examples."
    ),
    "scripts/reports/build_field_development_hp_modu_supply_module_report.py": (
        "renders the field_development HP-MODU supply analysis under "
        "docs/reports/modules/field_development_hp_modu_supply, not docs/api; "
        "tests/reporting/test_field_development_hp_modu_supply_module_report.py verifies "
        "byte reproduction, digest bindings and hand calculations"
    ),
    "scripts/reports/build_field_development_rig_capability_module_report.py": (
        "renders the field_development rig capability analysis under "
        "docs/reports/modules/field_development_rig_capability, not docs/api; "
        "tests/reporting/test_field_development_rig_capability_module_report.py verifies "
        "byte reproduction, digest bindings and hand calculations"
    ),
    "scripts/reports/build_field_development_screening_module_report.py": (
        "renders the field_development cable and flowline sizing screens under "
        "docs/reports/modules/field_development_screening, not docs/api; "
        "tests/reporting/test_field_development_screening_module_report.py verifies "
        "byte reproduction, digest bindings and hand calculations"
    ),
    "scripts/reports/build_field_development_timeline_module_report.py": (
        "renders the field_development timeline analysis under "
        "docs/reports/modules/field_development_timeline, not docs/api; "
        "tests/reporting/test_field_development_timeline_module_report.py verifies "
        "byte reproduction, digest bindings and hand calculations"
    ),
    "scripts/reports/build_floating_wind_module_report.py": (
        "renders the floating_wind analysis under docs/reports/modules/floating_wind, "
        "not docs/api; tests/reporting/test_floating_wind_module_report.py verifies "
        "byte reproduction, digest bindings and hand calculations"
    ),
    "scripts/reports/build_custom_module_report.py": (
        "renders the asset_integrity/custom pipe-sizing analysis under "
        "docs/reports/modules/custom, not docs/api; "
        "tests/reporting/test_custom_module_report.py verifies "
        "byte reproduction, digest bindings and hand arithmetic"
    ),
    "scripts/reports/build_drilling_riser_module_report.py": (
        "renders the drilling_riser analysis under docs/reports/modules/drilling_riser, "
        "not docs/api; tests/reporting/test_drilling_riser_module_report.py verifies "
        "byte reproduction, digest bindings and hand calculations"
    ),
    "scripts/reports/build_geotechnical_module_report.py": (
        "renders the geotechnical analysis under docs/reports/modules/geotechnical, "
        "not docs/api; tests/reporting/test_geotechnical_module_report.py verifies "
        "byte reproduction, digest bindings and hand calculations"
    ),
    "scripts/reports/build_riser_study_module_report.py": (
        "renders the riser_study analysis under docs/reports/modules/riser_study, "
        "not docs/api; tests/reporting/test_riser_study_module_report.py verifies "
        "byte reproduction, digest bindings and hand calculations"
    ),
    "scripts/reports/build_technical_safety_module_report.py": (
        "renders the technical_safety analysis under docs/reports/modules/technical_safety, "
        "not docs/api; tests/reporting/test_technical_safety_module_report.py verifies "
        "byte reproduction, digest bindings and hand calculations"
    ),
    "scripts/reports/build_power_module_report.py": (
        "renders the power analysis under docs/reports/modules/power, "
        "not docs/api; tests/reporting/test_power_module_report.py verifies "
        "byte reproduction, digest bindings and hand calculations"
    ),
    "scripts/reports/build_thermal_module_report.py": (
        "renders the thermal analysis under docs/reports/modules/thermal, "
        "not docs/api; tests/reporting/test_thermal_module_report.py verifies "
        "byte reproduction, digest bindings and hand calculations"
    ),
    "scripts/reports/build_wave_loads_module_report.py": (
        "renders the wave_loads analysis under docs/reports/modules/wave_loads, "
        "not docs/api; tests/reporting/test_wave_loads_module_report.py verifies "
        "byte reproduction, digest bindings and hand calculations"
    ),
    "scripts/reports/build_alt_fuel_ship_sizing_module_report.py": (
        "renders the alt_fuel_ship_sizing analysis under docs/reports/modules/alt_fuel_ship_sizing, "
        "not docs/api; tests/reporting/test_alt_fuel_ship_sizing_module_report.py verifies "
        "byte reproduction, digest bindings and hand calculations"
    ),
    "scripts/reports/build_weather_window_module_report.py": (
        "renders the weather_window analysis under docs/reports/modules/weather_window, "
        "not docs/api; tests/reporting/test_weather_window_module_report.py verifies "
        "byte reproduction, digest bindings and hand calculations"
    ),
    "scripts/reports/module_report_kit.py": (
        "shared renderer of the deterministic module reports under "
        "docs/reports/modules, not docs/api; each report test verifies byte "
        "reproduction, digest bindings and hand calculations"
    ),
    "scripts/reports/build_pipe_capacity_module_report.py": (
        "renders the pipe_capacity analysis under docs/reports/modules/pipe_capacity, "
        "not docs/api; tests/reporting/test_pipe_capacity_module_report.py verifies "
        "byte reproduction, digest bindings and hand calculations"
    ),
    "scripts/reports/build_jacket_topside_module_report.py": (
        "renders the jacket_topside analysis under docs/reports/modules/jacket_topside, "
        "not docs/api; tests/reporting/test_jacket_topside_module_report.py verifies "
        "byte reproduction, digest bindings and hand calculations"
    ),
    "scripts/reports/build_subsea_pipeline_module_report.py": (
        "renders the subsea pipeline analysis under docs/reports/modules/subsea_pipeline, "
        "not docs/api; tests/reporting/test_subsea_pipeline_module_report.py verifies "
        "byte reproduction, digest bindings and hand calculations"
    ),
    "scripts/reports/build_pipelay_module_report.py": (
        "renders the pipelay analysis under docs/reports/modules/pipelay, "
        "not docs/api; tests/reporting/test_pipelay_module_report.py verifies "
        "byte reproduction, digest bindings and hand calculations"
    ),
    "scripts/reports/build_river_currents_module_report.py": (
        "renders the river-currents analysis under docs/reports/modules/river_currents, "
        "not docs/api; tests/reporting/test_river_currents_module_report.py verifies "
        "byte reproduction, digest bindings and hand calculations"
    ),
    "scripts/reports/build_bemrosetta_module_report.py": (
        "renders the BEMRosetta analysis under docs/reports/modules/bemrosetta, "
        "not docs/api; tests/reporting/test_bemrosetta_module_report.py verifies "
        "byte reproduction, digest bindings and independent values"
    ),
    "scripts/reports/build_capytaine_module_report.py": (
        "renders the Capytaine analysis under docs/reports/modules/capytaine, "
        "not docs/api; tests/reporting/test_capytaine_module_report.py verifies "
        "byte reproduction, digest bindings and hand calculations"
    ),
    "scripts/reports/build_wind_energy_module_report.py": (
        "renders the wind_energy physics-layer analysis under docs/reports/modules/wind_energy, "
        "not docs/api; tests/reporting/test_wind_energy_module_report.py verifies "
        "byte reproduction, digest bindings and hand calculations"
    ),
    "scripts/reports/build_aqwa_module_report.py": (
        "renders the AQWA analysis under docs/reports/modules/aqwa, "
        "not docs/api; tests/reporting/test_aqwa_module_report.py verifies "
        "byte reproduction, digest bindings and independent values"
    ),
    "scripts/reports/build_well_tubulars_module_report.py": (
        "renders the well-tubulars analysis under docs/reports/modules/well_tubulars, "
        "not docs/api; tests/reporting/test_well_tubulars_module_report.py verifies "
        "byte reproduction, digest bindings and hand arithmetic"
    ),
    "scripts/reports/build_vessel_seakeeping_module_report.py": (
        "renders the seakeeping analysis under docs/reports, not docs/api; "
        "dedicated reporting tests verify byte reproduction and worked values"
    ),
    "scripts/reports/build_structural_analysis_module_report.py": (
        "renders the wall-thickness analysis under "
        "docs/reports/modules/structural_analysis, not docs/api; "
        "tests/reporting/test_structural_analysis_module_report.py verifies "
        "byte reproduction, digest bindings and hand arithmetic"
    ),
    "scripts/benchmark/compare_hydro_properties.py": (
        "writes a user-selected benchmark report, not a committed docs/api page"
    ),
    "scripts/benchmark/qtf_postprocessing.py": (
        "writes OrcaWave benchmark plots under docs/modules, not docs/api"
    ),
    "scripts/benchmark/run_spar_benchmark.py": (
        "orchestrates a benchmark report under docs/domains, not docs/api"
    ),
    "scripts/benchmark/run_validation_benchmark.py": (
        "orchestrates benchmark reports outside docs/api"
    ),
    "scripts/benchmark/solver_metadata.py": (
        "provides report metadata but does not write docs/api HTML"
    ),
    "scripts/benchmark/validate_owd_vs_spec.py": (
        "writes validation reports outside docs/api; docs/api HTML is input only"
    ),
    "scripts/brand_guard.py": (
        "reads docs/api HTML to enforce brand tokens; it does not write pages"
    ),
    "scripts/benchmark_model_library.py": (
        "writes model-library reports under outputs and docs/domains, not docs/api"
    ),
    "scripts/capabilities/build_capabilities_inventory.py": (
        "writes JSON and Markdown; it only discovers existing docs/api HTML"
    ),
    "scripts/check_generated_html.py": (
        "executes registered generators; it does not emit a docs/api HTML page"
    ),
    "scripts/ci/detect_touched_domains.py": (
        "maps changed paths to CI test domains; it names "
        "docs/api/hydro/short-horizon-motion-forecast.html only as a routing "
        "key and does not write docs/api HTML"
    ),
    "scripts/consolidate_docs.py": (
        "moves legacy docs content into docs/domains; it does not generate docs/api HTML"
    ),
    "scripts/debug_html_report.py": (
        "debugs an existing docs/reports HTML file; it does not target docs/api"
    ),
    "scripts/generate_implementation_map.py": (
        "writes a YAML implementation inventory, not committed docs/api HTML pages"
    ),
    "scripts/generated_html_ownership.py": (
        "contains this ownership census; it does not write HTML"
    ),
    "scripts/ingest_orcina_help.py": (
        "ingests Orcina help as Markdown under docs/domains, not docs/api HTML"
    ),
    "scripts/inventory/orcaflex_legacy_inventory.py": (
        "writes a Markdown inventory and only classifies HTML-producing scripts"
    ),
    "scripts/maintenance/archive_candidates.py": (
        "lists archive candidates (html is a matched extension, docs/api an excluded "
        "prefix); it writes CSV/JSON under docs/archive and no HTML"
    ),
    "scripts/python/digitalmodel/legacy/generate_integration_charts.py": (
        "writes legacy charts under docs/charts, not docs/api"
    ),
    "scripts/python/digitalmodel/analysis/poisson.py": (
        "mentions documentation and an API example but does not write HTML"
    ),
    "scripts/semantic_validate.py": (
        "writes caller-selected validation reports, not committed docs/api pages"
    ),
    "scripts/studies/surface_crack_verdict.py": (
        "renders the surface-crack analysis under docs/domains, not docs/api; "
        "tests/solvers/calculix/test_surface_crack_verdict.py verifies reproduction"
    ),
    "docs/api/cfd/report_build/house.py": (
        "shared HTML rendering helpers; it does not write a page"
    ),
}

# Active generators which cannot run from repository-owned deterministic inputs.
EXCLUDED_GENERATORS = {
    "scripts/cfd/generate-kcs-verification.py": (
        "requires a caller-supplied solved OpenFOAM case"
    ),
    "docs/api/cfd/report_build/build_dam_break.py": (
        "requires a caller-supplied solved OpenFOAM case"
    ),
    "docs/api/cfd/report_build/build_decay_report.py": (
        "requires a caller-supplied decay-results snapshot"
    ),
    "docs/api/cfd/report_build/build_floating_body.py": (
        "requires caller-supplied solved case and results directories"
    ),
    "docs/api/cfd/report_build/build_kleefsman.py": (
        "requires caller-supplied solved case and experimental-data paths"
    ),
    "docs/api/cfd/report_build/build_wave_excited_body.py": (
        "requires caller-supplied solved case and results directories"
    ),
    "docs/api/cfd/report_build/build_wave_excited_body_rao.py": (
        "requires a caller-supplied RAO sweep-results snapshot"
    ),
    "docs/api/cfd/report_build/build_wave_tank.py": (
        "requires caller-supplied solved case and results directories"
    ),
    "docs/api/cfd/report_build/upgrade_reports.py": (
        "requires four caller-supplied solved runs and is intentionally non-idempotent"
    ),
}

# Generated-looking pages which cannot yet be reproduced deterministically.
PAGE_EXCLUSIONS = {
    "docs/api/installation/installation-forecast.html": (
        "builder requires reviewed inputs held outside the repository"
    ),
    "docs/api/cfd/cylinder-re100-verification.html": (
        "upgrade_reports.py requires a caller-supplied solved cylinder run"
    ),
    "docs/api/cfd/dam-break-verification.html": (
        "build_dam_break.py requires a caller-supplied solved OpenFOAM case"
    ),
    "docs/api/cfd/flat-plate-blasius-verification.html": (
        "upgrade_reports.py requires a caller-supplied solved flat-plate run"
    ),
    "docs/api/cfd/floating-body-decay-verification.html": (
        "build_floating_body.py requires caller-supplied solved case and results"
    ),
    "docs/api/cfd/kleefsman-impact-verification.html": (
        "build_kleefsman.py requires caller-supplied solved case and experiment data"
    ),
    "docs/api/cfd/naca0012-airfoil-verification.html": (
        "upgrade_reports.py requires a caller-supplied solved airfoil run"
    ),
    "docs/api/cfd/turbulent-flat-plate-verification.html": (
        "upgrade_reports.py requires a caller-supplied solved turbulent-plate run"
    ),
    "docs/api/cfd/wave-excited-body-decay-verification.html": (
        "build_decay_report.py requires a caller-supplied decay-results snapshot"
    ),
    "docs/api/cfd/wave-excited-body-rao-verification.html": (
        "build_wave_excited_body_rao.py requires a caller-supplied sweep snapshot"
    ),
    "docs/api/cfd/wave-excited-body-verification.html": (
        "build_wave_excited_body.py requires caller-supplied solved case and results"
    ),
    "docs/api/cfd/wave-tank-verification.html": (
        "build_wave_tank.py requires caller-supplied solved case and results"
    ),
    "docs/api/hydro/ocimf-coefficient-explorer.html": (
        "producer needs a caller-supplied workbook and emits random Plotly div ids"
    ),
    "docs/api/hydro/unit-box-benchmark/benchmark_amplitude.html": (
        "no active producer targets this committed copy; Plotly div id is random"
    ),
    "docs/api/hydro/unit-box-benchmark/benchmark_combined.html": (
        "no active producer targets this committed copy; Plotly div id is random"
    ),
    "docs/api/hydro/unit-box-benchmark/benchmark_heatmap.html": (
        "no active producer targets this committed copy; Plotly div id is random"
    ),
    "docs/api/hydro/unit-box-benchmark/benchmark_phase.html": (
        "no active producer targets this committed copy; Plotly div id is random"
    ),
    "docs/api/hydro/unit-box-benchmark/benchmark_report.html": (
        "no active producer targets this committed copy; output embeds a timestamp"
    ),
    "docs/api/hydro/rao-comparison/index.html": (
        "producer targets another docs path and embeds datetime.now()"
    ),
    "docs/api/hydro/passing-ship-benchmark.html": (
        "producer targets another docs path and embeds datetime.now()"
    ),
    "docs/api/orcaflex/riser-mesh-sensitivity.html": (
        "licensed OrcFxAPI benchmark output embeds a timestamp"
    ),
    "docs/api/orcaflex/riser-validation-report.html": (
        "licensed OrcFxAPI benchmark output embeds a timestamp"
    ),
}

# Every remaining HTML page is classified explicitly. This page census, rather
# than source-text heuristics alone, prevents new docs/api output from silently
# bypassing ownership.
MANUAL_PAGES = {
    "docs/api/cfd/kcs-calm-water-resistance-verification.html": (
        "emitted from a solved case by scripts/cfd/generate-kcs-verification.py; "
        "the solve output is not in the repo, so CI cannot regenerate it"
    ),
    "docs/api/buckling/ship-panel-buckling.html": (
        "hand-maintained interactive report; no scripts producer found"
    ),
    "docs/api/buckling/ship-plate-buckling.html": (
        "hand-maintained interactive report; no scripts producer found"
    ),
    "docs/api/capabilities/index.html": (
        "hand-maintained capabilities portal"
    ),
    "docs/api/cfd/index.html": "hand-maintained CFD verification index",
    "docs/api/cfd/tank-sloshing-verification.html": (
        "committed verification report; no scripts producer found"
    ),
    "docs/api/ffs/build-wave-2026-07.html": (
        "hand-maintained build-wave status page"
    ),
    "docs/api/ffs/ffs-field-dashboard.html": (
        "hand-maintained field dashboard; no scripts producer found"
    ),
    "docs/api/hydro/rudder-maneuvering-explorer.html": (
        "hand-maintained explorer; no scripts producer found"
    ),
    "docs/api/hydro/short-horizon-motion-forecast.html": (
        "hand-maintained explorer; no scripts producer found"
    ),
    "docs/api/subsea/offshore-cross-section-report.html": (
        "hand-maintained report; no scripts producer found"
    ),
}


# No current generators emit uncommitted docs/api HTML print sources.
BUILD_OUTPUT_GENERATORS = {}


def _specification_ids(script, label: str) -> set[str]:
    """Read literal specification ids and explain unsupported source forms."""
    import ast

    tree = ast.parse(script.read_text(encoding="utf-8"), filename=label)
    spec_node = next(
        (node for node in tree.body
         if isinstance(node, ast.AnnAssign)
         and isinstance(node.target, ast.Name) and node.target.id == "SPECS"),
        None,
    )
    if spec_node is None:
        raise ValueError(
            f"{label}: expected annotated assignment named SPECS; "
            "found no annotated SPECS assignment"
        )
    specs = spec_node.value
    if not isinstance(specs, ast.List):
        raise ValueError(
            f"{label}: expected SPECS to be a literal list; "
            f"found {type(specs).__name__}"
        )
    ids: dict[str, int] = {}
    for index, entry in enumerate(specs.elts):
        spec_id = _literal_specification_id(entry, label, index)
        if spec_id in ids:
            raise ValueError(
                f"{label}: duplicate specification id {spec_id!r} at "
                f"SPECS[{ids[spec_id]}] and SPECS[{index}]"
            )
        ids[spec_id] = index
    if not ids:
        raise ValueError(
            f"{label}: expected at least one specification id; found empty list"
        )
    return set(ids)


def _literal_specification_id(entry, label: str, index: int) -> str:
    """Require lowercase alphanumeric groups separated by single hyphens."""
    import ast
    import re

    expected = f"{label}: expected dict(...) call with a literal id at SPECS[{index}]"
    if not (isinstance(entry, ast.Call) and isinstance(entry.func, ast.Name)
            and entry.func.id == "dict"):
        raise ValueError(f"{expected}; found {type(entry).__name__}")
    values = [keyword.value for keyword in entry.keywords if keyword.arg == "id"]
    if len(values) != 1:
        raise ValueError(f"{expected}; found missing id or multiple id keywords")
    value = values[0]
    if not isinstance(value, ast.Constant):
        raise ValueError(f"{expected}; found {type(value).__name__}")
    if not isinstance(value.value, str) or not re.fullmatch(r"[a-z0-9]+(?:-[a-z0-9]+)*", value.value):
        if not isinstance(value.value, str):
            found = f"{type(value.value).__name__} {value.value!r}"
        else:
            found = "empty string ''" if value.value == "" else repr(value.value)
        raise ValueError(f"{expected} matching [a-z0-9]+(?:-[a-z0-9]+)*; found {found}")
    return value.value


def build_output_pages(repo: Path) -> set[str]:
    """Enumerate registered print-source paths within the supplied repository."""
    pages = set()
    for script, entry in BUILD_OUTPUT_GENERATORS.items():
        ids = _specification_ids(repo / script, script)
        pages.update(entry["output_pattern"].replace("<specification-id>", spec_id)
                     for spec_id in ids)
    return pages
