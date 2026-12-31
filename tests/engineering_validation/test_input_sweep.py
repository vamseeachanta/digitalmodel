"""Invalid-input regressions and unchanged calculation values for #5364."""

from dataclasses import replace
from inspect import signature
from math import nan, pi

import numpy as np
import pytest

from digitalmodel.code_checks import dnv_os_f101 as pipe
from digitalmodel.installation.pipelay import integrity, stress
from digitalmodel.marine_ops.installation import crane_tip_motion as tip
from digitalmodel.structural.fatigue import worked_examples as fatigue
from digitalmodel.structural.jacket_topside.member_checks import (
    MemberLoads, TubularSection, axial_compression_uc, axial_tension_uc, bending_uc,
    combined_axial_bending_uc, hydrostatic_pressure_checks, member_checks,
)
from digitalmodel.structural.structural_analysis import plate_metal_loss_ffs as plate
from digitalmodel.subsea.capping_stack import containment_capacity as cap, deployment
from digitalmodel.subsea.connectors import bending_analysis as bend
from digitalmodel.subsea.flexible_pipes import design_checks_17J as flex
from digitalmodel.subsea.hipps.overpressure import overpressure_envelope
from digitalmodel.subsea.mooring_analysis import dynmoor
from digitalmodel.weather_window import workflow
from digitalmodel.wind_energy.installation import Operation, simulate_operation

STEEL = plate.MaterialProperties(355, 490, 206000, 0.3, 7850)
PLATE = plate.PlateGeometry(2400, 800, 12)


@pytest.mark.parametrize("field", ["width", "thickness", "yield_strength", "metal_loss_mm"])
def test_uniform_loss(field):
    check = plate.assess_plate_uniform_loss
    valid = check(PLATE, STEEL, 2, sigma_x=320)
    assert valid.utilization == pytest.approx(3.16244858825)
    assert not valid.passes
    with pytest.raises(ValueError, match=field):
        geometry = replace(PLATE, **{field: nan}) if field in ("width", "thickness") else PLATE
        material = replace(STEEL, yield_strength=nan) if field == "yield_strength" else STEEL
        check(geometry, material, nan if field == "metal_loss_mm" else 2, sigma_x=320)


@pytest.mark.parametrize("field", ["thickness", "yield_strength", "width"])
def test_local_loss(field):
    check = plate.assess_plate_local_loss
    valid = check(PLATE, STEEL, 2, 600, 300, sigma_x=243)
    assert valid.details["patch_utilization"] == pytest.approx(0.88175313711)
    full_plate = 4 * pi**2 * 206000 * (12 / 800)**2 / (12 * (1 - 0.3**2))
    assert valid.utilization == pytest.approx(243 * 1.15 / full_plate)
    assert not valid.passes
    with pytest.raises(ValueError, match=field):
        geometry = replace(PLATE, **{field: nan}) if field != "yield_strength" else PLATE
        material = replace(STEEL, yield_strength=nan) if field == "yield_strength" else STEEL
        check(geometry, material, 2, 600, 300, sigma_x=243)


def test_panel_loss():
    stiffener = plate.StiffenerGeometry(200, 10, 90, 12, 800)
    panel = plate.StiffenedPanelGeometry(2400, 12, stiffener)
    check = plate.assess_panel_uniform_loss
    assert check(panel, STEEL, 2, sigma_x=320).utilization == pytest.approx(3.16244858825)
    with pytest.raises(ValueError, match="spacing"):
        check(replace(panel, stiffener=replace(stiffener, spacing=nan)), STEEL, 2, sigma_x=320)


def test_loss_budget():
    assert plate.max_acceptable_loss(PLATE, STEEL, 100)["metal_loss_mm"] == pytest.approx(2.05883583)
    with pytest.raises(ValueError, match="fca_mm"):
        plate.max_acceptable_loss(PLATE, STEEL, 100, fca_mm=nan)


def test_axial_compression():
    section = TubularSection(24, 0.5, 50)
    result = axial_compression_uc(section, 40)
    assert result.unity_check == pytest.approx(40 / (0.6 * 50))
    assert not result.passes
    with pytest.raises(ValueError, match="outer_diameter"):
        axial_compression_uc(replace(section, outer_diameter=nan), 40)


# Full Weibull moments at 20 years, with the pipeline split at its S-N knee.
@pytest.mark.parametrize("example,damage", [
    (fatigue.scr_touchdown, 557.868508085),
    (fatigue.pipeline_girth_weld, 1733.734120094),
    (fatigue.mooring_chain, 5732.192979956),
])
@pytest.mark.parametrize("life", [nan, -20])
def test_fatigue_life(example, damage, life):
    result = example(20)
    assert result.damage == pytest.approx(damage)
    assert not result.passes
    with pytest.raises(ValueError, match="design_life_years"):
        example(life)


@pytest.mark.parametrize("field", [
    "outer_diameter", "bend_radius", "crushing_strain_limit",
    "strain_concentration_factor", "factor_of_safety",
])
def test_concrete_crushing(field):
    inputs = dict(outer_diameter=0.5, bend_radius=100, crushing_strain_limit=0.002)
    result = integrity.concrete_crushing_check(**inputs)
    assert result.utilisation == pytest.approx(0.25 / 100 / 0.002)
    assert not result.passes
    with pytest.raises(ValueError, match=field):
        integrity.concrete_crushing_check(**dict(inputs, **{field: nan}))


@pytest.mark.parametrize("field", ["outer_diameter", "youngs_modulus"])
def test_smys(field):
    inputs = dict(outer_diameter=0.5, bend_radius=180, youngs_modulus=207e9,
                  smys=450e6, allowable_fraction=0.72)
    assert stress.smys_stress_check(**inputs).utilisation == pytest.approx(287.5 / 324)
    inputs[field] *= -1
    with pytest.raises(ValueError, match=field):
        stress.smys_stress_check(**inputs)


def test_minimum_bend_radius():
    armour = flex.TensileArmour(0.01, 30, 500e6, 0.1)
    result = flex.verify_flexible_pipe(armour, 1e6, 4, 5, edition="2008")
    assert result.u_curvature == 5 / 4 and not result.passes
    with pytest.raises(ValueError, match="minimum_bend_radius"):
        flex.verify_flexible_pipe(armour, 1e6, 4, -5, edition="2008")


def test_connector_bending():
    section = bend.PipeSection(0.2, 0.01)
    result = bend.bending_from_radius(section, 50, 207e9, 200e6)
    assert result.utilisation == pytest.approx(414 / 200)
    assert not result.passed
    with pytest.raises(ValueError, match="youngs_modulus"):
        bend.bending_from_radius(section, 50, -207e9, 200e6)


def test_deployment():
    scenario = deployment.DeploymentScenario(1.66e6, 1000, 1, 2)
    result = deployment.feasibility(deployment.CappingStack(100000), scenario)
    assert result.lift_utilisation == pytest.approx(2 * 100000 * 9.80665 / 1.66e6)
    assert not result.feasible
    specified = deployment.feasibility(deployment.CappingStack(100000, 25), scenario)
    assert specified.lift_utilisation == pytest.approx(2 * (100000 - 1025 * 25) * 9.80665 / 1.66e6)
    with pytest.raises(ValueError, match="mass_air"):
        deployment.feasibility(deployment.CappingStack(-100000), scenario)


def test_containment():
    result = cap.check_containment(69e6, 96e6, 3000)
    assert result.utilisation == pytest.approx((96e6 - 200 * 9.80665 * 3000) / 69e6)
    assert not result.is_contained
    with pytest.raises(ValueError, match="reservoir_pressure"):
        cap.check_containment(69e6, -96e6, 3000)


def test_overpressure():
    result = overpressure_envelope(80, 100, 3, 8)
    assert result.utilisation == (80 + 3 * 8) / 100 and not result.passed
    with pytest.raises(ValueError, match="p_initial"):
        overpressure_envelope(-80, 100, 3, 8)


def test_weather_window():
    valid = workflow.assess_weather_window([1, 0, 1], 2, 9)
    assert valid["workability_pct"] == 100 and valid["screening_status"] == "pass"
    result = workflow.assess_weather_window([1, -99, 1], 2, 9)
    assert result["screening_status"] == "fail" and result["workability_pct"] == 0
    assert result["num_windows"] == 2
    assert result["mean_window_hours"] == result["longest_window_hours"] == 3
    assert result["calm_hours_pct"] == pytest.approx(200 / 3)


def test_installation_waits_for_unbroken_window():
    op = Operation("lift", 1, [2], 2, "crane")
    assert simulate_operation([1, -99, 1, 1], op)["waiting_hours"] == 2


def test_collapse_pressure():
    assert pipe.collapse_pressure(500, 20, 450, 207000, 0.02) == pytest.approx(18.730451466)
    with pytest.raises(ValueError, match="ovality"):
        pipe.collapse_pressure(500, 20, 450, 207000, -0.02)


def test_perpendicular_passing_force():
    args = (30000, 650, 35, 140000, 0, 10.5772, 50, 800)
    assert dynmoor.pership_forces(600, *args).surge_lb == pytest.approx(-54219.583239)
    with pytest.raises(ValueError, match="moored_length_ft"):
        dynmoor.pership_forces(nan, *args)


def test_parallel_passing_force():
    args = (650, 300, 50, 150, 10, 3000, 3200)
    assert dynmoor.parship_forces(600, *args).surge_lb == pytest.approx(13882.849788)
    with pytest.raises(ValueError, match="moored_length_ft"):
        dynmoor.parship_forces(-600, *args)


@pytest.mark.parametrize("response,expected", [
    (tip.crane_tip_significant_motion, 0.99808478969),
    (tip.crane_tip_significant_velocity, 0.97545695323),
])
@pytest.mark.parametrize("height", [nan, -2])
def test_crane_response(response, expected, height):
    omega = np.linspace(0, 3, 200)
    rao = np.ones_like(omega)
    assert response(rao, 2, 8, omega) == pytest.approx(expected)
    with pytest.raises(ValueError, match="hs_m"):
        response(rao, height, 8, omega)


@pytest.mark.parametrize("function,args,expected,field", [
    (pipe.plastic_axial_capacity, (10, 1, 5), 45 * pi, "diameter"),
    (pipe.plastic_moment_capacity, (10, 1, 5), 405, "diameter"),
    (pipe.pressure_containment_resistance, (10, 1, 5, 6), 20 / (9 * 3**0.5), "f_u"),
    (pipe.elastic_collapse_pressure, (10, 1, 100, 0), 0.2, "diameter"),
    (pipe.plastic_collapse_pressure, (10, 1, 5), 1, "diameter"),
    (integrity.bending_strain_from_radius, (0.5, 100), 0.0025, "outer_diameter"),
    (integrity.concrete_crushing_strain, (0.001, 2), 0.002, "bending_strain"),
    (integrity.minimum_route_radius, (200, 0.5, 10), 40, "bottom_tension"),
    (integrity.route_radius_factor_of_safety, (60, 40), 1.5, "planned_radius"),
    (integrity.weld_repair_allowable_length, (1, 0.2, 0.05), 0.2, "minimum_repair_length"),
    (integrity.is_weld_repair_acceptable, (0.1, 1, 0.2, 0.05), True, "minimum_repair_length"),
    (integrity.displaced_weight_per_length, (2, 1000, 10), 10000 * pi, "outer_diameter"),
    (integrity.submerged_weight_per_length, (40000, 2, 1000, 10), 40000 - 10000 * pi, "dry_weight_per_length"),
    (integrity.horizontal_lay_tension, (10, 40), 400, "submerged_weight_per_length"),
    (integrity.top_lay_tension, (10, 60, 40), 1000, "water_depth"),
    (stress.bending_stress_from_radius, (0.5, 100, 200000), 500, "youngs_modulus"),
    (stress.allowable_bend_radius, (0.5, 200000, 500, 0.5), 200, "outer_diameter"),
    (cap.shut_in_wellhead_pressure, (1e6, 100, 200), 1e6 - 196133, "reservoir_pressure"),
    (deployment.submerged_weight, (2000, 1, 1000), 9806.65, "mass_air"),
    (flex.armour_tension_stress, (flex.TensileArmour(2, 60, 500, 1), 5), 5, "effective_tension"),
    (flex.armour_bending_stress, (flex.TensileArmour(2, 60, 500, 1, 0.1, 200), 5), 2, "applied_radius"),
    (workflow.calm_hours_pct, ([1, 2], 6), 50, "record_hours"),
    (dynmoor.wind_height_coefficient, (51,), 1.1, "height_ft"),
])
def test_sibling_inputs(function, args, expected, field):
    assert function(*args) == pytest.approx(expected)
    inputs = signature(function).bind(*args).arguments
    inputs[field] = nan if field in {"f_u", "effective_tension", "applied_radius", "height_ft"} else -1
    with pytest.raises(ValueError, match=field):
        function(**inputs)


def test_allowable_wire_stress():
    assert flex.allowable_wire_stress(500, edition="2008") == 335
    with pytest.raises(ValueError, match="smys"):
        flex.allowable_wire_stress(-500, edition="2008")


def test_workable_hours():
    assert workflow.window_workability([1, 2], 2, 4) == (1, 50)
    with pytest.raises(ValueError, match="required_duration_hours"):
        workflow.window_workability([1, 2], -1, 4)


def test_window_lengths():
    assert workflow.window_lengths_hours([1, -99, 1], 2, 3) == [3, 3]


@pytest.mark.parametrize("check,field,expected", [
    (axial_tension_uc, "fa", 0.5),
    (bending_uc, "fb", 15 / (50 * (0.84 - 1.74 * 50 * 48 / 29000))),
])
def test_member_stress_magnitudes(check, field, expected):
    section = TubularSection(24, 0.5, 50)
    assert check(section, 15).unity_check == pytest.approx(expected)
    with pytest.raises(ValueError, match=field):
        check(section, -15)


@pytest.mark.parametrize("check,key,expected", [
    (combined_axial_bending_uc, None, 0.5),
    (member_checks, "governing", 0.5),
    (hydrostatic_pressure_checks, "axial_pressure", 0),
])
def test_member_load_magnitudes(check, key, expected):
    section = TubularSection(24, 0.5, 50)
    loads = MemberLoads(fa=15, fb=0, is_tension=True, hydrostatic_pressure=0)
    result = check(section, loads)
    assert (result[key] if key else result).unity_check == expected
    with pytest.raises(ValueError, match="fa"):
        check(section, replace(loads, fa=-15))


def test_fender_deflection():
    fender = dynmoor.Fender(0, 0, (1, 2, 3, 4), (5, 10, 15, 20))
    assert dynmoor.fender_forces([fender], 0.5, 0)[0] == -2500
    with pytest.raises(ValueError, match="sway_ft"):
        dynmoor.fender_forces([fender], nan, 0)


def test_passing_sweep_rejects_invalid_length_before_tracking():
    args = dict(mode="perpendicular", nsteps=1, start_step=1, direction=-1, speed_knots=6,
                moored_length_ft=600, moored_beam_ft=100, moored_displacement_kips=30000,
                passing_length_ft=650, passing_beam_ft=100, water_depth_ft=50,
                separation_ft=800, passing_draft_ft=35, passing_displacement_kips=140000)
    assert dynmoor.passing_ship_sweep(**args)[0].x_over_l == 2
    with pytest.raises(ValueError, match="moored_length_ft"):
        dynmoor.passing_ship_sweep(**dict(args, moored_length_ft=nan))
