"""Exact-limit verdicts of the dent, riser joint, pit, fender, tow, hydrotest and AC checks."""

from dataclasses import replace

import numpy as np
import pandas as pd
import pytest

from digitalmodel.asset_integrity import dent_assessment, riser_joint_ffs
from digitalmodel.asset_integrity.assessment import crack_fad, pitting, pitting_workflow
from digitalmodel.cathodic_protection import pipeline_anode_bank, stray_current
from digitalmodel.fatigue import fatigue_reporting
from digitalmodel.hydrodynamics import berthing_energy
from digitalmodel.infrastructure.base_solvers.structural.utils import post_processing
from digitalmodel.marine_ops.preload_sequence import PreloadCriteria, PreloadSample
from digitalmodel.marine_operations.towing import TowEquipment, optimize_tow
from digitalmodel.orcaflex.weather_window import ScatterDiagram, SeasonalOperability
from digitalmodel.process_piping import pressure
from digitalmodel.solvers.orcaflex.operability_analysis import OperabilityAnalyzer
from digitalmodel.subsea.on_bottom_stability import e305_simplified
from digitalmodel.subsea.umbilicals.lay_analysis import analyze_lay

from tests.common.limit_probe import Probe, assert_exact_limit
from tests.common.test_exact_limit_cathodic import _bank
from tests.marine_ops.test_preload_sequence import screen, sequence
from tests.naval_architecture.test_alt_fuel_ship_sizing import TANK, SeaLeg, _voyage
from tests.structural.pipe_capacity.test_rigid_pipe_f101 import WALL, make_pipe, set_loads
from tests.subsea.on_bottom_stability.test_e305_parity import case
from tests.subsea.umbilicals.test_lay_analysis import case as lay_case
from tests.well.drilling.test_casing_seats import tolerance

AI = "asset_integrity."


def _accepted(call):
    try:
        return call()
    except ValueError:
        return None


def _dent(limit_name, on_weld, **others):
    def run(limit):
        return dent_assessment.assess_dent(
            24.0, 0.5, 0.5, 20.0, 20.0, on_weld=on_weld, restrained=False,
            with_gouge_or_metal_loss=False, **{limit_name: limit}, **others).verdict
    return run


def _joint(**changes):
    values = dict(od_in=21.0, wt_min_in=0.8, grade="X80", min_life_years=100.0,
                  campaign_water_depth_ft=1000.0, campaign_years=1.0) | changes
    return riser_joint_ffs.place_joint("j", **values)


def _pit_field():
    grid = np.full((30, 40), 0.5)
    grid[5, 5] = grid[10, 10] = 0.40
    return pitting.characterize_pit_field(pd.DataFrame(grid), 0.5)


def _pit_flagged(rt_min):
    result = pitting.assess_pitting_level2_equivalent_lta(
        _pit_field(), nominal_od_in=24.0, nominal_wt_in=0.5, t_min_in=0.3, rt_min=rt_min)
    return "pitting.deep_ligament" in result["applicability"].flags


def _pit_disposition(rt_min):
    grid, char = pd.DataFrame(np.full((30, 40), 0.5)), _pit_field()
    applicability = pitting_workflow._applicability(grid, char, 0.3, 0.0, rt_min, {})
    return "pitting.deep_ligament" in applicability.flags


def _fender(**limits):
    row = berthing_energy.FenderRating(
        "F", "generic", "pneumatic", None, None, None, 400.0, 1000.0, 150.0, None, "synthetic")
    return bool(berthing_energy.select_fenders(
        [row], required_energy_knm=100.0, reaction_tolerance=0.1, **limits))


def _tow(**changes):
    values = dict(
        equipment=TowEquipment(200_000, 0.8, 650_000, 800_000), horizontal_pull_n=100_000,
        weight_n_m=100, lengths_m=[100], apex_angles_deg=[60], padeye_spacing_m=12,
        min_span_m=90, max_sag_m=5, minimum_safety_factor=2) | changes
    return _accepted(lambda: optimize_tow(**values).apex_angle_deg)


def _hydrotest(**changes):
    values = dict(
        design_pressure_pa=5e6, design_allowable_pa=138e6, test_allowable_pa=150e6,
        design_temperature_k=423.15, test_temperature_k=293.15, outside_diameter_m=0.168275,
        minimum_test_wall_m=0.006223, test_yield_pa=240e6, other_longitudinal_stress_pa=0,
        component_test_limit_pa=10e6) | changes
    return _accepted(lambda: pressure.hydrotest_pressure(**values).component_limit_satisfied)


def _ac(**changes):
    values = dict(
        interference_type=stray_current.InterferenceType.AC_POWERLINE, ac_voltage_V=10.0,
        cathodically_protected=True, protection_potentials_satisfied=True,
        soil_resistivity_ohm_m=10.0, pipeline_od_m=0.5) | changes
    return stray_current.assess_stray_current(
        stray_current.StrayCurrentInput(**values), experimental=True).passes


def _supplied_pass(utilisation):
    return _accepted(lambda: fatigue_reporting.FatigueCheckLocation(
        location_id="a", utilisation=utilisation, pass_fail="PASS").pass_fail)


def _f101(check, *args, loads=None, **pressure):
    """One RigidPipe check; its verdict is the only attribute ending in CheckPass."""
    pipe = make_pipe(**pressure)
    if loads:
        set_loads(pipe, **loads)
    getattr(pipe, check)(*args)
    return next(value for name, value in sorted(vars(pipe).items())
                if name.endswith("CheckPass") and not name.startswith("system"))


def _on_bottom(weight):
    return e305_simplified.evaluate_case(
        case(), diameter_m=1.0, rho_water_kg_m3=2.0, available_weight_n_m=weight).demand_pass


def _suspended(clearance):
    return analyze_lay(lay_case(
        configuration="suspended", vertical_drop=0, horizontal_span=263.39,
        lower_support_clearance=clearance, available_length=400)).contact_check.status


def _punch_through(depth):
    stages = sequence(preload=(PreloadSample(0.1, 48, 0.5), PreloadSample(0.2, 50, depth)))
    return screen(
        stages, criteria=PreloadCriteria(small_load_increment_fraction=0.1)).punch_through


F101 = "structural.pipe_capacity.custom.DNV_OS_F101.RigidPipe"

PROBES = [
    Probe(F101, lambda x: _f101("pressureContainment", "operation", pli=x),
          0.6, 60.0, "f101_incident_pressure"),
    Probe(F101, lambda x: _f101("localBucklingUnderExternalPressure", WALL, "Seamless",
                                external=x, minimumInternal=0.0), 0.1, 50.0, "f101_collapse"),
    Probe(F101, lambda x: _f101("propagationBuckling", WALL, "Seamless",
                                external=x, minimumInternal=0.0), 0.1, 50.0, "f101_propagation"),
    Probe(F101, lambda x: _f101(
        "localBucklingCombinedLoadingLoadControlled", WALL, "Seamless", "operation",
        loads={"moment": {"functional": x}, "tension": {}, "strain": {}}),
        1.0, 1e5, "f101_load_controlled"),
    Probe(F101, lambda x: _f101(
        "localBucklingCombinedLoadingDisplacementControlled", WALL, "Seamless", "operation",
        loads={"moment": {}, "tension": {}, "strain": {"functional": x}}),
        1e-5, 1.0, "f101_displacement_controlled"),
    Probe("subsea.on_bottom_stability.e305_simplified", _on_bottom, 1e3, 1.0, "on_bottom_weight"),
    Probe("subsea.umbilicals.lay_analysis", _suspended, 150.0, 50.0, "lay_seabed_clearance"),
    Probe("infrastructure.base_solvers.structural.utils.post_processing",
          lambda sf: len(post_processing.extract_critical_elements({1: sf}, 1.5)),
          2.0, 1.0, "element_safety_factor"),
    Probe("marine_ops.preload_sequence", _punch_through, 0.5, 5.0, "preload_penetration_rate"),
    Probe("well.drilling.casing_seats", lambda x: tolerance(minimum_volume_bbl=x).status,
          1.0, 1e4, "kick_volume"),
    Probe("alt_fuel_ship_sizing.lh2_fuel_chain", lambda flux: _voyage(
        [SeaLeg(distance_nm=2000.0, speed_kn=12.0)],
        tank=replace(TANK, insulation_heat_flux_w_per_m2=flux),
    ).bog_exceeds_consumption, 1.5, 1500.0, "boil_off"),
    Probe(AI + "dent_assessment", _dent("plain_dent_depth_limit", False, weld_dent_depth_limit=1e-3),
          0.1, 0.01, "dent_depth"),
    Probe(AI + "dent_assessment", _dent("weld_dent_depth_limit", True, plain_dent_depth_limit=0.2),
          0.1, 0.01, "dent_weld"),
    Probe(AI + "riser_joint_ffs", lambda y: _joint(
        min_life_years=y, zone_margins={"mid": 1.0}).eligible_zones,
          100.0, 0.5, "joint_zone_life"),
    Probe(AI + "riser_joint_ffs", lambda d: _joint(campaign_water_depth_ft=d).eligible_zones,
          1000.0, 1e5, "joint_depth"),
    Probe(AI + "assessment.pitting", _pit_flagged, 0.5, 0.95, "pit_ligament"),
    Probe(AI + "assessment.pitting_workflow", _pit_disposition, 0.5, 0.95, "pit_workflow"),
    Probe("hydrodynamics.berthing_energy", lambda x: _fender(max_reaction_kn=x),
          2000.0, 500.0, "fender_reaction"),
    Probe("hydrodynamics.berthing_energy", lambda x: _fender(max_hull_pressure_kpa=x),
          300.0, 100.0, "fender_pressure"),
    Probe("marine_operations.towing.config_optimizer", lambda x: _tow(min_span_m=x),
          90.0, 101.0, "tow_span"),
    Probe("marine_operations.towing.config_optimizer", lambda x: _tow(max_sag_m=x),
          5.0, 0.1, "tow_sag"),
    Probe("process_piping.pressure", lambda x: _hydrotest(component_test_limit_pa=x),
          20e6, 1e6, "hydrotest_component"),
    Probe("cathodic_protection.stray_current", lambda x: _ac(dc_current_density_A_m2=x),
          0.5, 2.0, "dc_density"),
    Probe("cathodic_protection.stray_current",
          lambda x: _ac(dc_current_density_A_m2=x), 100.0, 50.0, "ac_dc_ratio"),
    Probe("fatigue.fatigue_reporting", _supplied_pass, 0.5, 2.0, "supplied_pass"),
    Probe("orcaflex.weather_window", lambda x: SeasonalOperability().best_months(x),
          89.0, 89.999 + 0.5, "best_months"),
    Probe("orcaflex.weather_window",
          lambda x: ScatterDiagram(hs_bins=[1.0, 2.0], tp_bins=[5.0, 9.0], occurrences=[
              [0.25, 0.25], [0.25, 0.25]]).total_probability_below(x), 2.5, 1.5, "scatter_hs"),
    Probe("orcaflex.weather_window",
          lambda x: ScatterDiagram(hs_bins=[1.0, 2.0], tp_bins=[5.0, 9.0], occurrences=[
              [0.25, 0.25], [0.25, 0.25]]).total_probability_below(2.5, x), 10.0, 7.0, "scatter_tp"),
]


@pytest.mark.parametrize("probe", PROBES, ids=lambda p: p.id)
def test_exact_limit(probe):
    assert_exact_limit(probe)


def test_lr_cutoff_of_the_failure_assessment_diagram():
    """The probe varies the stress; Kr stays low so that the cutoff governs."""
    def run(stress):
        return crack_fad.assess_crack_like_flaw(
            a_mm=1.0, c_mm=5.0, t_mm=22.0, sigma_m_mpa=stress, sigma_b_mpa=0.0,
            sigma_y_mpa=448.0, sigma_u_mpa=531.0, k_mat=1e4).acceptable
    assert_exact_limit(Probe(AI + "assessment.crack_fad", run, 100.0, 1500.0))


def test_hydrotest_refuses_a_wall_of_exactly_one_sixth_diameter():
    for i in range(20):
        d = 0.2 + 0.013 * i
        for wall, accepted in ((d / 6, False), (d / 6 * (1 - 1e-6), True)):
            result = _hydrotest(outside_diameter_m=d, minimum_test_wall_m=wall)
            assert (result is not None) == accepted


def test_weather_downtime_counts_a_sea_state_at_the_limit_as_workable():
    table = pd.DataFrame({"Hs": [1.0, 2.0 * (1 + 4e-16)], "occurrence_pct": [60.0, 40.0]})
    analyzer = OperabilityAnalyzer.__new__(OperabilityAnalyzer)
    assert analyzer.calculate_weather_downtime(table, 2.0)["downtime_percentage"] == 0.0
    table["Hs"] = [1.0, 2.0 * (1 + 1e-6)]
    assert analyzer.calculate_weather_downtime(table, 2.0)["downtime_percentage"] == pytest.approx(40.0)


def test_recommended_anode_count_passes_the_bank_check():
    """The count search and the bank verdict use one comparison."""
    for mass in (30.0, 45.0, 60.0):
        bank = pipeline_anode_bank.design_anode_bank_cp(_bank(net_mass=mass, max_count=50)).banks[0]
        count = bank.anode_requirements["recommended_anode_count"]
        if count:
            again = pipeline_anode_bank.design_anode_bank_cp(
                _bank(net_mass=mass, max_count=50, installed=count)).banks[0]
            assert again.status.result == "PASS"
