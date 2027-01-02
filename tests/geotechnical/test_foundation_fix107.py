"""Synthetic foundation checks, with forces in kN and lengths in m."""
import math
from dataclasses import replace

import pytest

from digitalmodel.geotechnical import liquefaction, monopile_scour_lateral as scour
from digitalmodel.geotechnical import mudmat, mudmat_sizing, mudmat_vhm


def test_sliding_is_limited_by_soil(tmp_path):
    from digitalmodel.geotechnical.cfg_workflows import MudmatBearingCapacityWorkflow

    # FHWA GEC 011, interface vs internal shear strength.
    result = mudmat.mudmat_bearing_capacity(
        6, 8, 0, "drained", 10, 200, friction_angle_deg=30,
        interface_friction_angle_deg=40, horizontal_load_kn=130)
    assert result.sliding_capacity_kn == pytest.approx(200 * math.tan(math.pi / 6))
    assert result.vertical_capacity_kn == 0
    cfg = {"_config_dir_path": str(tmp_path), "mudmat_bearing_capacity": {
        "foundation": {"width_B_m": 6, "length_L_m": 8},
        "soil": {"condition": "drained", "submerged_unit_weight_kN_m3": 10,
                 "friction_angle_deg": 30, "interface_friction_angle_deg": 40},
        "loads": {"vertical_kN": 200, "horizontal_kN": 130},
        "design": {"factor_of_safety": 1.2}}}
    design = MudmatBearingCapacityWorkflow().router(cfg)["mudmat_bearing_capacity"]["design"]
    assert design["screening_status"] == "fail"


def test_saturated_stresses():
    layer = dict(depth_m=5, sigma_v_kpa=100, sigma_v_eff_kpa=50, N1_60cs=12)
    result = liquefaction.assess_liquefaction(.25, 7.5, [layer])
    # At 5 m, rd = 0.96175 and CSR = 0.65 * 0.25 * 2 * rd = 0.31256875.
    # CRR = 1/22 + 12/135 + 50/165² - 0.005. Use the unrounded MSF (#9689).
    crr = 1 / 22 + 12 / 135 + 50 / 165**2 - 0.005
    expected = crr / 0.31256875 * (10**2.24 / 7.5**2.56)
    assert result.governing_factor_of_safety == pytest.approx(expected, rel=1e-12)
    with pytest.raises(ValueError, match="sigma_v_eff"):
        liquefaction.assess_liquefaction(.25, 7.5, [
            dict(layer, sigma_v_kpa=50, sigma_v_eff_kpa=100)])


def test_factor_cannot_raise_capacity_above_ultimate():
    inputs = dict(width_candidates_m=[2, 3], aspect_ratio=1, vertical_load_kn=300,
                  horizontal_load_kn=0, undrained_shear_strength_kpa=10,
                  submerged_unit_weight_kn_m3=9)
    assert mudmat_sizing.size_mudmat(**inputs, factor_of_safety=1).selected.width_b_m == 3
    with pytest.raises(ValueError, match="factor_of_safety"):
        mudmat_sizing.size_mudmat(**inputs, factor_of_safety=.5)


def test_mesh_belongs_to_scoured_case():
    case = replace(scour.SHEN_D3, scour_depth_m=4.5)
    mesh = scour.build_curves(case)
    result = scour.solve_head_load(case, 1000, mesh=mesh)
    assert result.head_displacement_m == pytest.approx(.016925, abs=1e-6)
    assert result.max_moment_kn_m == pytest.approx(9983, abs=1)
    with pytest.raises(ValueError, match="mesh"):
        scour.solve_head_load(case, 1000, mesh=scour.build_curves(scour.SHEN_D3))


def test_interpolate_at_scour_surface():
    # Shen D3 geometry, surface at 7.55 m. Linear interpolation of beam nodes.
    case = replace(scour.SHEN_D3, scour_depth_m=4.55, mesh_m=1)
    result = scour.solve_head_load(case, 1000)
    assert result.soil_top_displacement_m * 1000 == pytest.approx(
        .45 * 7.12034 + .55 * 5.93474, abs=1e-5)
    assert scour._rotation([0, 1, 2], [0, 1, 4], .55) == pytest.approx(-1.1)


@pytest.mark.parametrize("field,value", [
    ("mesh_m", 0), ("mesh_m", None), ("mesh_m", math.nan), ("mesh_m", -1), ("head_above_mudline_m", -1)])
def test_invalid_mesh_geometry(field, value):
    with pytest.raises(ValueError, match=field):
        scour.solve_head_load(replace(scour.SHEN_D3, **{field: value}), 1000)


def test_dense_sand_excluded_from_triggering():
    # Youd et al. (2001), Eq. 4 domain.
    dense = dict(depth_m=5, sigma_v_kpa=90, sigma_v_eff_kpa=40, N1_60cs=30)
    result = liquefaction.assess_liquefaction(.9, 8.5, [dense])
    assert result.screening_status == "pass"
    assert not result.layers[0].liquefies
    other = dict(dense, depth_m=6, sigma_v_eff_kpa=90, N1_60cs=29)
    mixed = liquefaction.assess_liquefaction(.9, 8.5, [dict(dense, sigma_v_eff_kpa=10), other])
    assert mixed.governing_depth_m == 6


def test_envelope_sliding_endpoint():
    end = mudmat_vhm.vh_envelope(
        dict(width_b_m=3, length_l_m=6, embedment_depth_m=0),
        dict(condition="undrained", undrained_shear_strength_kpa=5.8,
             submerged_unit_weight_kn_m3=9))[-1]
    assert end["horizontal_kn"] == pytest.approx(104.4)
    assert end["vertical_kn"] == pytest.approx(18 * 5.8 * (math.pi + 2) * 1.1 * .5)


def test_drained_shape_source():
    # Lyamin et al., Table 1. Vesic's tangent form.
    result = mudmat.mudmat_bearing_capacity(4, 4, 1, "drained", 9, 1000, friction_angle_deg=30)
    assert result.vertical_capacity_kn == pytest.approx(7085.30, abs=.01)
    assert "Vesic" in mudmat_vhm.METHOD
    assert "Vesic" in mudmat_vhm.__doc__
