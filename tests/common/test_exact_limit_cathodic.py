"""Exact-limit verdicts of the cathodic protection checks."""

import copy

import pytest

from digitalmodel.cathodic_protection import abs_ships_layout as layout_mod
from digitalmodel.cathodic_protection import anode_selection as sel
from digitalmodel.cathodic_protection import api_651_tank_bottom as tank
from digitalmodel.cathodic_protection import api_rp_1632 as rp1632
from digitalmodel.cathodic_protection import astm_g95
from digitalmodel.cathodic_protection import b401_anode_families as fam
from digitalmodel.cathodic_protection import b401_component_allocations as alloc
from digitalmodel.cathodic_protection import b401_structures_phases as phases
from digitalmodel.cathodic_protection import b401_structures_phases_retrofit as retro
from digitalmodel.cathodic_protection import cp_reporting, cp_survey, dnv_rp_f103, dnv_rp_f106
from digitalmodel.cathodic_protection import engine_adapter, iso_15589_2, marine_structure_cp
from digitalmodel.cathodic_protection import pipeline_anode_bank as bank_mod
from digitalmodel.cathodic_protection import pipeline_cp, report_elevation, report_reference
from digitalmodel.cathodic_protection import report_verification as verification
from digitalmodel.cathodic_protection import stray_current
from digitalmodel.cathodic_protection.f103_tables import Exposure, LinepipeCoating

from tests.common.limit_probe import Probe, assert_exact_limit

CP = "cathodic_protection."


_LIMITS = sel.SelectionConstraints(max_individual_mass_kg=100.0, max_total_mass_kg=500.0)


def _layout(spacing):
    return layout_mod.evaluate_layout({
        "actual_max_spacing_m": spacing, "selected_locations": 4, "anodes_per_location": 2,
        "high_current_or_low_resistivity": False, "mechanical_damage_risk": False,
        "uniform_distribution_confirmed": True, "bilge_damage_avoided": True,
        "bilge_keel_fitted": False})["status"]


def _tank(x, key):
    values = dict(
        diameter_m=40, current_density_mA_m2=25, ribbon_output_A_m=0.047, ribbon_spacing_m=1.8,
        max_spacing_m=2.0, ribbon_resistance_ohm_m=0.1, ribbon_feed_span_m=8,
        busbar_resistance_ohm_m=0.01, busbar_feed_length_m=20, busbar_current_A=10,
        foundation_resistivity_ohm_m=100, max_foundation_resistivity_ohm_m=200)
    values[key] = x
    return tank.assess_tank_bottom(tank.TankBottomInput(**values))


def _tank_run(key, field):
    return lambda x: field(_tank(x, key))


_FAMILY = fam.AnodeFamily(name="a", individual_mass_kg=200.0, length_m=1.0, radius_m=0.08,
                          electrolyte_resistivity_ohm_m=0.3, utilization_factor=0.9,
                          installed_count=10)
_DEMAND = fam.FamilyDemand(initial=0.01, mean=1.0, final=0.01)

_ALLOC_FAMILY = {"anode_count": 10, "individual_mass_kg": 200.0, "capacity_Ah_kg": 2000.0,
                 "utilization_factor": 0.9, "current_output_initial_A": 5.0,
                 "current_output_final_A": 5.0}


def _allocation_check(current_years=10.0, initial=1.0, final=1.0):
    load = {"current_years": current_years, "initial": initial, "final": final}
    return alloc.allocation_check(_ALLOC_FAMILY, load, 0.5)["checks"]


def _bracelet(**changes):
    values = dict(
        outer_diameter_m=0.3239, wall_thickness_m=0.0127, length_m=10000.0,
        linepipe_coating=LinepipeCoating.FBE, exposure=Exposure.NON_BURIED,
        fluid_temperature_c=20.0, design_life_years=25.0, seawater_resistivity_ohm_m=0.30,
        bracelet_net_mass_kg=40.0, bracelet_length_m=0.30, bracelet_thickness_m=0.04)
    return dnv_rp_f103.design_bracelet_cp(dnv_rp_f103.BraceletDesignInput(**(values | changes)))


def _survey(v):
    point = cp_survey.CISSurveyPoint(distance_m=0.0, on_potential_V=v)
    return cp_survey.analyze_cis_survey(
        [point], use_off_potential=False, protection_criterion_V=-0.85,
        overprotection_limit_V=-1.2).protected_points


def _potential(v):
    return cp_reporting.compliance_check_potential(v, criterion_V=-0.85, tolerance_V=0.02).status


def _engine_b401(area, life, key):
    cfg = {"inputs": {
        "calculation_type": "DNV_RP_B401_offshore",
        "design_data": {"edition": "2010", "design_life": life},
        "environment": {"seawater_resistivity_ohm_m": 0.3},
        "structure": {"zones": [{"zone": "submerged", "area_m2": area,
                                 "coating_category": "bare"}]},
        "anode": {"type": "stand_off", "length_m": 2.0, "utilization_factor": 0.9,
                  "individual_anode_mass_kg": 200.0, "count": 1}}}
    results = engine_adapter.run_cathodic_protection(cfg)["results"]
    return results["current_output_verification"][key]


def _engine_f103(drop):
    inputs = {
        "calculation_type": "DNV_RP_F103", "design_data": {"edition": "2010", "design_life": 25},
        "design": {"metallic_voltage_drop_V": drop},
        "pipeline": {"outer_diameter_m": 0.3239, "wall_thickness_m": 0.0127, "length_m": 10000,
                     "internal_fluid_temperature_C": 20, "coating_type": "FBE",
                     "burial_condition": "non_buried"},
        "anode": {"material": "aluminium", "individual_anode_mass_kg": 40, "length_m": 0.30,
                  "thickness_m": 0.04, "max_spacing_m": 1e6}}
    results = engine_adapter.run_cathodic_protection({"inputs": inputs})["results"]
    return results["anode_spacing_m"]["spacing_ok"]


def _bank(length=100.0, cable=0.0, net_mass=100.0, utilisation=0.9, initial_density=0.15,
          installed=1, max_count=2):
    return bank_mod.AnodeBankDesignInput(
        design_life_years=20.0, max_anode_count=max_count,
        banks=[bank_mod.BankInput(
            bank_id="a", installed_anode_count=installed,
            structure=bank_mod.StructureDemandInput(
                area_m2=10.0, initial_current_density_A_m2=initial_density,
                mean_current_density_A_m2=0.10, final_current_density_A_m2=0.12,
                initial_breakdown_factor=0.10, mean_breakdown_factor=0.20,
                final_breakdown_factor=0.30),
            anode=bank_mod.BankAnodeInput(
                material="aluminium", net_mass_kg=net_mass, length_m=1.0, density_kg_m3=2750.0,
                utilisation_factor=utilisation, electrolyte_resistivity_ohm_m=0.30,
                cable_resistance_ohm=cable),
            sides=[bank_mod.PipelineSideInput(
                side_id="s", outer_diameter_m=0.5, wall_thickness_m=0.025, length_m=length,
                linepipe_coating="single_or_dual_layer_fbe", exposure="Non-Buried",
                fluid_temperature_c=40.0, concrete_weight_coating=True)])])


def _bank_run(**fixed):
    return lambda x, key: bank_mod.design_anode_bank_cp(_bank(**{key: x, **fixed})).banks[0]


def _spacing_feasible(demand):
    try:
        pipeline_cp.anode_spacing(1000.0, demand, 1.0, min_spacing_m=500.0)
    except ValueError:
        return False
    return True


def _retrofit(v):
    return marine_structure_cp.retrofit_assessment(
        1000.0, 5.0, 25.0, 1.0, measured_potential_V=v).potential_status


def _report_config(printed_output=3.0):
    targets = [("initial_demand", 2.0), ("final_demand", 1.3),
               ("initial_output", printed_output), ("final_output", 2.0)]
    return {"inputs": {
        "calculation_type": "DNV_RP_B401_offshore",
        "design_data": {"edition": "2010", "design_life": 5},
        "environment": {"seawater_resistivity_ohm_m": 0.3},
        "structure": {
            "zones": [{"zone": "submerged", "area_m2": 10, "coating_category": "bare"}],
            "verification_evidence": {"targets": [
                {"quantity": q, "printed": v, "unit": "A", "locator": "t"} for q, v in targets]}},
        "anode": {"type": "stand_off", "length_m": 2.0, "utilization_factor": 0.9,
                  "individual_anode_mass_kg": 200.0, "count": 2}}}


def _report(change=None, printed_output=3.0):
    cfg = _report_config(printed_output)
    results = copy.deepcopy(engine_adapter.run_cathodic_protection(cfg)["results"])
    if change:
        change(results)
    return cfg, results


def _table_cell(row, column, printed_output=3.0, field=None):
    def run(x):
        if field is None:
            cfg, results = _report(printed_output=x)
        else:
            cfg, results = _report(lambda r: field(r, x), printed_output)
        return verification.aggregate_table(cfg["inputs"], results).rows[row][column]
    return run


def _reference_cell(row, field):
    def run(x):
        cfg, results = _report(lambda r: field(r, x))
        return report_reference.reference_checks(
            cfg, {"stated": results, "rechecked": None}).rows[row][5]
    return run


def _set(path):
    def change(results, x):
        node = results
        for key in path[:-1]:
            node = node[key]
        node[path[-1]] = x
    return change


def _depth_raw(potential):
    return {"type": "depth_true", "basis": "published_source", "datum": "still-water level",
            "waterline_m": 0, "mudline_m": -80, "citation": "Published survey",
            "attribution": "Survey authors", "criterion_V": -0.8,
            "criterion_source": "Protection criterion",
            "zones": [{"name": "deep", "calculation_zone": "submerged", "lower_m": -80,
                       "upper_m": 0}],
            "monitoring": [{"elevation_m": -20, "elapsed_days": 52, "potential_V": potential,
                            "approximate": False}]}


def _monitoring(potential):
    inputs = {"structure": {"report_geometry": _depth_raw(potential)}}
    return report_elevation.monitoring_conclusion(inputs)


def _depth_check(potential):
    inputs = {"structure": {"report_geometry": _depth_raw(potential)}}
    return report_elevation.design_blocks(inputs)[1].rows[0][3]


def _monitored(potential):
    reading = {"elevation_m": -20, "elapsed_days": 1, "potential_V": potential}
    return {"structure": {"report_geometry": {"criterion_V": -0.8, "monitoring": [reading]}}}


def _quantity(demands, **results):
    full = {"anode_requirements": {"individual_mass_kg": 100.0,
                                   "electrochemical_capacity_Ah_kg": 2000.0,
                                   "utilization_factor": 0.9},
            "published_initial_output": 2.0, "published_final_output": 2.0,
            "model_initial_output": 2.0, "model_final_output": 2.0, **results}
    rows = verification._quantity_rows(demands, 8760.0, full, retrofit=True)
    return {row[0]: row[1] for row in rows}


def _stray_dc(shift):
    return stray_current.assess_stray_current(stray_current.StrayCurrentInput(
        interference_type=stray_current.InterferenceType.DC_TRANSIT, soil_resistivity_ohm_m=100.0,
        measured_shift_mV=shift, allowable_shift_mV=20.0), experimental=True).passes


def _stray_ac(**changes):
    values = dict(interference_type=stray_current.InterferenceType.AC_POWERLINE,
                  cathodically_protected=True, protection_potentials_satisfied=True,
                  soil_resistivity_ohm_m=1000.0, ac_voltage_V=10.0, pipeline_od_m=0.5)
    return stray_current.assess_stray_current(
        stray_current.StrayCurrentInput(**(values | changes)), experimental=True).passes


PROBES = [
    Probe(CP + "abs_ships_layout", _layout, 5.0, 12.0, "abs_layout_spacing"),
    Probe(CP + "anode_selection", lambda x: bool(sel._exclusions(x, 1, 1.0, _LIMITS)),
          50.0, 200.0, "selection_individual"),
    Probe(CP + "anode_selection", lambda x: bool(sel._exclusions(1.0, 1, x, _LIMITS)),
          100.0, 900.0, "selection_total"),
    Probe(CP + "api_651_tank_bottom", _tank_run(
        "foundation_resistivity_ohm_m", lambda r: bool(r.warnings[2:])), 100.0, 300.0,
        "tank_foundation"),
    Probe(CP + "api_651_tank_bottom", _tank_run(
        "ribbon_output_A_m", lambda r: r.ribbon_capacity_meets_demand), 0.1, 0.01, "tank_capacity"),
    Probe(CP + "api_651_tank_bottom", _tank_run(
        "max_spacing_m", lambda r: r.spacing_within_input_limit), 2.0, 1.0, "tank_spacing"),
    Probe(CP + "api_651_tank_bottom", lambda v: tank.check_center_edge_polarization(
        v, -1.0, criterion_V=-0.85).center_meets_criterion, -1.0, -0.5, "tank_center"),
    Probe(CP + "api_651_tank_bottom", lambda v: tank.check_center_edge_polarization(
        -1.0, v, criterion_V=-0.85).edge_meets_criterion, -1.0, -0.5, "tank_edge"),
    Probe(CP + "api_rp_1632", lambda v: rp1632.check_protection_potential(v)["pass"],
          -1.0, -0.5, "rp1632_potential"),
    Probe(CP + "astm_g95", lambda x: astm_g95.check_disbondment_limit(x, 10.0), 5.0, 20.0,
          "g95_disbondment"),
    Probe(CP + "b401_anode_families", lambda life: fam._verification(
        _FAMILY, _DEMAND, life, 2000.0, 0.25, 0.9)["checks"]["mass"], 5.0, 500.0, "families_mass"),
    Probe(CP + "b401_anode_families", lambda d: fam._verification(
        _FAMILY, fam.FamilyDemand(initial=d, mean=1.0, final=0.01), 25.0, 2000.0, 0.25,
        0.9)["checks"]["initial"], 0.01, 500.0, "families_initial"),
    Probe(CP + "b401_anode_families", lambda d: fam._verification(
        _FAMILY, fam.FamilyDemand(initial=0.01, mean=1.0, final=d), 25.0, 2000.0, 0.25,
        0.9)["checks"]["final"], 0.01, 500.0, "families_final"),
    Probe(CP + "b401_structures_phases", lambda d: phases._output_checks(
        {"initial_current_A": d}, {"total_output_initial_A": 10.0, "total_output_final_A": 10.0}
    )["initial_output"]["result"], 5.0, 20.0, "phases_initial"),
    Probe(CP + "b401_structures_phases", lambda d: phases._output_checks(
        {"final_current_A": d}, {"total_output_initial_A": 10.0, "total_output_final_A": 10.0}
    )["final_output"]["result"], 5.0, 20.0, "phases_final"),
    Probe(CP + "b401_structures_phases_retrofit", lambda d: retro._combined_checks(
        {"future_initial_current_A": d, "future_final_current_A": 1.0},
        {"current_output_initial_A": 2.0, "current_output_final_A": 2.0}, 5.0, 3
    )["initial"]["result"], 5.0, 20.0, "retrofit_initial"),
    Probe(CP + "b401_structures_phases_retrofit", lambda d: retro._combined_checks(
        {"future_initial_current_A": 1.0, "future_final_current_A": d},
        {"current_output_initial_A": 2.0, "current_output_final_A": 2.0}, 5.0, 3
    )["final"]["result"], 5.0, 20.0, "retrofit_final"),
    Probe(CP + "cp_reporting", _potential, -0.9, -0.84, "reporting_compliant"),
    Probe(CP + "cp_reporting", _potential, -0.84, -0.5, "reporting_marginal"),
    Probe(CP + "cp_survey", _survey, -0.9, -0.5, "survey_protected"),
    Probe(CP + "dnv_rp_f103", lambda d: _bracelet(delta_E_me_V=d).spacing_ok, 0.15, 0.0001,
          "f103_spacing"),
    Probe(CP + "dnv_rp_f106", lambda m: dnv_rp_f106.validate_thickness(
        "FBE", m, project_min_thickness_mm=0.4).is_valid, 0.5, 0.1, "f106_thickness"),
    Probe(CP + "engine_adapter", lambda a: _engine_b401(a, 1, "initial_meets_demand"), 10.0, 16.5,
          "engine_b401_initial"),
    Probe(CP + "engine_adapter", lambda a: _engine_b401(a, 1, "final_meets_demand"), 16.5, 30.0,
          "engine_b401_final"),
    Probe(CP + "engine_adapter", lambda t: _engine_b401(10.0, t, "mass_meets_requirement"), 10.0,
          100.0, "engine_b401_mass"),
    Probe(CP + "engine_adapter", _engine_f103, 0.15, 0.00001, "engine_f103_spacing"),
    Probe(CP + "iso_15589_2", lambda v: iso_15589_2.check_protection_potential(v)["pass"],
          -0.9, -0.5, "iso_upper"),
    Probe(CP + "iso_15589_2", lambda v: iso_15589_2.check_protection_potential(v)["pass"],
          -0.9, -1.5, "iso_lower"),
    Probe(CP + "marine_structure_cp", _retrofit, -0.9, -0.5, "retrofit_potential"),
    Probe(CP + "pipeline_anode_bank", lambda x: _bank_run()(x, "length").sides[0].protection_ok,
          100.0, 3000.0, "bank_far_potential"),
    Probe(CP + "pipeline_anode_bank", lambda x: bank_mod.design_anode_bank_cp(
        _bank(cable=x, net_mass=1.0)).banks[0].anode_requirements["search_outcome"],
        0.35, 0.4, "bank_cable_limit"),
    Probe(CP + "pipeline_anode_bank", lambda x: bank_mod.design_anode_bank_cp(
        _bank(utilisation=x, net_mass=30.0, installed=3, max_count=1)).banks[0].status.result,
        0.9, 0.2, "bank_status"),
    Probe(CP + "pipeline_anode_bank", lambda x: bank_mod.design_anode_bank_cp(_bank(
        net_mass=10.0, initial_density=x, installed=3, max_count=1)).banks[0].status.checks[
        "initial_output"], 0.15, 5.0, "bank_check_initial", -2),  # last change is now attenuation
    Probe(CP + "pipeline_cp", _spacing_feasible, 1.5, 2.5, "spacing_supply"),
    Probe(CP + "pipeline_cp", lambda v: pipeline_cp.check_potential_criteria(v).is_protected,
          -1.0, -0.5, "pipeline_protected"),
    Probe(CP + "pipeline_cp", lambda v: pipeline_cp.check_potential_criteria(v).is_overprotected,
          -1.0, -1.5, "pipeline_overprotected"),
    Probe(CP + "report_verification", _table_cell(0, 5), 3.0, 0.5, "aggregate_published"),
    Probe(CP + "report_verification", _table_cell(
        0, 9, 30.0, _set(["current_output_verification", "initial_current_demand_A"])),
        2.0, 10.0, "aggregate_model"),
    Probe(CP + "report_verification", _table_cell(
        2, 5, 3.0, _set(["anode_requirements", "total_mass_kg"])), 24.0, 500.0,
        "aggregate_mass"),
    Probe(CP + "report_reference",
          _reference_cell(0, _set(["current_demand_A", "total_initial_A"])), 2.0, 10.0,
          "reference_initial"),
    Probe(CP + "report_reference", _reference_cell(2, _set(["current_demand_A", "total_mean_A"])),
          1.0, 100.0, "reference_mass"),
    Probe(CP + "report_elevation", _monitoring, -0.9, -0.5, "elevation_monitoring"),
    Probe(CP + "report_elevation", _depth_check, -0.9, -0.5, "elevation_depth_table"),
    Probe(CP + "report_verification", lambda v: verification.measured_failure(_monitored(v)),
          -0.9, -0.5, "measured_failure"),
    Probe(CP + "report_verification", lambda v: verification.measured_statement(
        _monitored(v)).startswith("Measured under-protection"), -0.9, -0.5, "measured_statement"),
    Probe(CP + "report_verification", lambda m: _quantity([1.0, m, 1.0])[
        "Published outputs final-only mass check"], 1.0, 100.0, "quantity_final_only_mass"),
    Probe(CP + "report_verification", lambda d: _quantity([d, 1.0, 1.0])[
        "Published outputs final-only initial check"], 1.0, 100.0, "quantity_final_only_initial"),
    Probe(CP + "stray_current", _stray_dc, 10.0, 30.0, "stray_dc"),
    Probe(CP + "stray_current", lambda v: _stray_ac(ac_voltage_V=v, dc_current_density_A_m2=0.0),
          10.0, 20.0, "stray_ac_voltage"),
    Probe(CP + "stray_current", lambda rho: _stray_ac(soil_resistivity_ohm_m=rho),
          1000.0, 10.0, "stray_ac_density"),
    Probe(CP + "b401_component_allocations",
          lambda x: _allocation_check(current_years=x)["mass"], 10.0, 5000.0, "allocation_mass"),
    Probe(CP + "b401_component_allocations", lambda d: _allocation_check(initial=d)["initial"],
          1.0, 500.0, "allocation_initial"),
    Probe(CP + "b401_component_allocations", lambda d: _allocation_check(final=d)["final"],
          1.0, 500.0, "allocation_final"),
]


@pytest.mark.parametrize("probe", PROBES, ids=lambda p: p.id)
def test_exact_limit(probe):
    assert_exact_limit(probe)
