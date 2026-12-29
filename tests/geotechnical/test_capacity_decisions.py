"""Synthetic capacity, measurement and soil-property counterexamples."""

import math

import numpy as np
import pytest
import yaml

from digitalmodel.geotechnical import anchor_cases as anchors, cfg_inputs, cfg_workflows as cfg
from digitalmodel.geotechnical import cpt, crosscheck as check, database
from digitalmodel.geotechnical import gravity_base as gravity, gravity_anchor_sliding as sliding


def test_layer_sum(tmp_path):
    layer = dict(thickness_m=20, Su_kpa=25, sigma_v_kpa=100)
    block = dict(pile=dict(diameter_m=1, embedded_length_m=10, tip_condition="closed"),
                 soil_layers=[layer], design=dict(applied_load_kn=600, factor_of_safety=2))
    data = dict(pile_capacity=block, _config_dir_path=tmp_path)
    with pytest.raises(ValueError, match="embedded_length_m"):
        cfg.PileCapacityWorkflow().router(data)
    layer["thickness_m"] = 10
    design = cfg.PileCapacityWorkflow().router(data)["pile_capacity"]["design"]
    assert design["allowable_capacity_kn"] == pytest.approx((250 + 225 / 4) * math.pi / 2)
    assert design["status"] == "FAIL"


def test_layer_correction(tmp_path):
    layer = dict(depth_m=10, sigma_v_kpa=180, sigma_v_eff_kpa=90, N1_60cs=26, k_sigma=.7)
    block = dict(seismic=dict(pga_g=.2, magnitude=7.5), layers=[layer])
    data = dict(liquefaction=block, _config_dir_path=tmp_path)
    with pytest.raises(ValueError, match="k_sigma"):
        cfg_inputs.refuse_unknown_geotechnical_keys(data, "liquefaction")
    with pytest.raises(ValueError, match="k_sigma"):
        cfg.LiquefactionWorkflow().router(data)
    block["design"] = dict(k_sigma=layer.pop("k_sigma"))
    assert cfg.LiquefactionWorkflow().router(data)["screening_status"] == "fail"


@pytest.mark.parametrize("demand,fos", [(-150, 1.5), (150, True), (150, 0)])
def test_anchor_design(tmp_path, demand, fos):
    drag = dict(anchor_type="danforth", soil_type="sand", weight_kn=10,
                design=dict(required_holding_kn=demand, factor_of_safety=fos))
    with pytest.raises((TypeError, ValueError)):
        cfg.AnchorCapacityWorkflow().router(dict(anchor_capacity=dict(drag_anchor=drag),
                                                 _config_dir_path=tmp_path))


@pytest.mark.parametrize("bad", [0, np.inf, 170.0855])
def test_stale_capacity(bad):
    case, = anchors.anchor_case_matrix(["danforth"], [10], ["sand"])
    case["geometry"]["weight_in_air_kn"] = 5
    case["result"]["holding_capacity_kn"] = bad
    with pytest.raises(anchors.AnchorCaseError, match="capacity"):
        anchors.anchor_tension_check(case, anchor_tension_kn=120)
    valid, = anchors.anchor_case_matrix(["danforth"], [5], ["sand"])
    # Existing drag power law, 20 times weight in kip raised to 0.8.
    assert anchors.anchor_tension_check(valid, anchor_tension_kn=120)["utilisation"] == pytest.approx(
        120 / (20 * (5 / 4.44822)**.8 * 4.44822), rel=1e-5)


def test_serialize_before_writing(tmp_path):
    cases = anchors.anchor_case_matrix(["danforth", np.str_("boss")], [10], ["sand"])
    first, second = anchors.write_case_specs(cases, tmp_path)
    assert yaml.safe_load(second.read_text())["geometry"]["anchor_model"] == "boss"
    first.write_text("previous")
    cases[1]["bad"] = object()
    with pytest.raises(yaml.YAMLError):
        anchors.write_case_specs(cases, tmp_path)
    assert first.read_text() == "previous"


def test_sand_requires_variable_exponent():
    data = cpt.CPTData([2], [6036], [12], area_ratio=.8, pressure_unit="kPa", u2=[20])
    rows = cpt.correct_cpt(data, total_stress_pa=[40000], equilibrium_pore_pressure_pa=[20000])
    conditions = cpt.SandConditions(*([True] * 7))
    fixed = cpt.sand_state(cpt.normalise_cpt(rows, method="1990")[0], conditions=conditions)
    assert fixed.relative_density.value is fixed.friction_angle.value is None
    variable = cpt.sand_state(cpt.normalise_cpt(rows, method="2009")[0], conditions=conditions)
    # Robertson and Cabal pp. 48–49, 53, Qtn = 60 * 5**0.426826.
    assert variable.relative_density.value == pytest.approx(.5837, abs=.0001)
    assert variable.friction_angle.value == pytest.approx(40.44, abs=.01)


def test_net_zero():
    data = cpt.CPTData([2.5], [.05 - .054 * (1 - .8)], [.001], area_ratio=.8, pressure_unit="MPa", u2=[.054])
    row, = cpt.correct_cpt(data, total_stress_pa=[50000], equilibrium_pore_pressure_pa=[25000])
    assert row.qn_pa == 0 and row.bq is None and row.status == cpt.NOT_EVALUATED
    assert cpt.undrained_strength(row, nkt=15, undrained=True).value is None


@pytest.mark.parametrize("text,units", [("0,015", "m/s"), ("40 to 20", "kPa")])
def test_invalid_measurements(text, units):
    with pytest.raises(ValueError):
        database._printed_value(text, units)


def test_qualified_maximum():
    value, qualifier = database._printed_value("< 20 (remoulded)", "kPa")
    assert qualifier == "< (remoulded)"
    assert value.value is None and value.maximum == 20


def test_matlock_head():
    case = check.LateralCase(1, 20, 1, 10, 1e6, 20, 7, .02)
    # Matlock cube root, 80 samples per decade, same 241-node beam.
    assert check.ours_lateral_head(case).head_deflection_m * 1000 == pytest.approx(.26108, rel=.002)


def test_height_type():
    with pytest.raises((TypeError, ValueError), match="load_height_m"):
        check.LateralCase(1, 20, True, 100, 1e6, 20, 7, .02)


@pytest.mark.parametrize("n", [True, 0, -1, 1.5])
def test_integration_count(n):
    args = dict(diameter_m=1, length_m=40, effective_unit_weight_kn_m3=10, library="digitalmodel")
    with pytest.raises(ValueError, match="slices"):
        check.axial_sand(**args, rp2geo_class="Medium dense", slices=n)
    with pytest.raises(ValueError, match="slices"):
        check.axial_clay(**args, su_kpa=20, slices=n)
    # RP2GEO medium dense, beta=.37 with 81 kPa shaft and 5000 kPa base limits.
    valid = check.axial_sand(**args, rp2geo_class="Medium dense")
    assert valid.total_kn == pytest.approx(math.pi * (81 * (40 - 81 / 7.4) + 1250), rel=1e-5)


def base_check(base, loads, su):
    return gravity.check_gravity_base(base, loads, gravity.BaseSoil("undrained", 8, su),
                                      gravity.SafetyFactors(2, 1.5, 1.5))


def test_load_product():
    loads = gravity.BaseLoads(10000, np.int16(3500), 0, np.int16(20))
    assert loads.base_moment_knm == 70000
    result = base_check(gravity.GravityBase(12, 20), loads, 50)
    assert result.overturning_ratio == pytest.approx(6 / 7) and not result.passes


def test_shape_source():
    # Lyamin et al., Table 1, drained sq.
    assert "Vesic" in gravity.__doc__ and "tan" in gravity.__doc__
    result = gravity.check_gravity_base(gravity.GravityBase(4, 4, 2), gravity.BaseLoads(5500),
                                        gravity.BaseSoil("drained", 9, friction_angle_deg=30),
                                        gravity.SafetyFactors(2, 1.5, 1.5))
    assert result.bearing_capacity_kn == pytest.approx(12169.82, abs=.01)


def test_depth_note():
    result = base_check(gravity.GravityBase(6, 10, 5), gravity.BaseLoads(3000, 0, 6000), 50)
    assert result.bearing_capacity_kn == pytest.approx(8693.17, abs=.01)
    assert any("atan" in note for note in result.notes)
    assert all("capped" not in note for note in result.notes)


def test_negative_reaction():
    with pytest.raises(ValueError, match="reaction_factor"):
        sliding.drained_front_resistance(-1, 9, 2, 5)
    front = sliding.drained_front_resistance(sliding.drained_reaction_factor(0), 9, 2, 5)
    assert sliding.factor_of_safety(front, 100) == 0
