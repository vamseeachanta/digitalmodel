"""Worked examples for the subsea risers study (issue 209).

Every expected value is a closed-form hand calculation, written beside the assert.
"""

import math

import pytest

from digitalmodel.subsea.catenary_riser.models import (
    PRODUCTION_OIL,
    STEEL_API_5L_X65,
    RiserConfiguration,
)
from digitalmodel.subsea.catenary_riser.simple_catenary import SimpleCatenaryAnalyzer
from digitalmodel.subsea.flexible_pipes import (
    LoadCase,
    TensileArmour,
    allowable_wire_stress,
    armour_tension_stress,
    developed_min_radius,
    required_effective_ei,
    screen_bend_stiffener,
    verify_flexible_pipe,
)

DEPTH = 1500.0
H = 300e3


@pytest.fixture(scope="module")
def scr():
    riser = RiserConfiguration(
        name="scr-worked",
        outer_diameter=0.2731,
        wall_thickness=0.0206,
        length=2000.0,
        material=STEEL_API_5L_X65,
        internal_fluid=PRODUCTION_OIL,
        water_depth=DEPTH,
    )
    res = SimpleCatenaryAnalyzer().analyze_riser(riser, horizontal_tension=H)
    return riser, res


def test_scr_effective_weight_positive(scr):
    riser, res = scr
    assert res.effective_weight == pytest.approx(riser.effective_weight_per_length)
    assert res.effective_weight == pytest.approx(1021.57, rel=1e-4)


def test_scr_catenary_parameter(scr):
    _, res = scr
    # a = H / w = 300e3 / 1021.5726 = 293.665 m
    assert res.catenary_parameter == pytest.approx(H / res.effective_weight, rel=1e-9)
    assert res.catenary_parameter == pytest.approx(293.665, rel=1e-4)


def test_scr_top_tension_is_h_plus_w_depth(scr):
    _, res = scr
    assert res.top_tension == pytest.approx(H + res.effective_weight * DEPTH, rel=1e-9)
    assert res.top_tension == pytest.approx(1.83236e6, rel=1e-4)


def test_scr_suspended_length_and_offset(scr):
    _, res = scr
    a = res.catenary_parameter
    # s = sqrt(d (d + 2a)) ; x = a acosh(1 + d/a)
    assert res.arc_length == pytest.approx(math.sqrt(DEPTH * (DEPTH + 2 * a)), rel=1e-9)
    assert res.horizontal_offset == pytest.approx(a * math.acosh(1 + DEPTH / a), rel=1e-9)
    assert res.arc_length == pytest.approx(1769.46, rel=1e-4)
    assert res.grounded_length == pytest.approx(2000.0 - res.arc_length, rel=1e-9)


def test_scr_angles(scr):
    _, res = scr
    # sin(theta_top from vertical) = H / T_top ; touchdown tangent horizontal
    assert math.degrees(math.asin(H / res.top_tension)) == pytest.approx(res.top_angle, rel=1e-6)
    assert res.top_angle == pytest.approx(9.423, abs=1e-3)
    assert res.touchdown_angle == pytest.approx(0.0, abs=1e-9)
    assert res.touchdown_tension == pytest.approx(H)


def test_scr_geometry_solve_recovers_horizontal_tension(scr):
    riser, res = scr
    back = SimpleCatenaryAnalyzer().analyze_riser(
        riser, water_depth=DEPTH, horizontal_offset=res.horizontal_offset
    )
    assert back.horizontal_tension == pytest.approx(H, rel=1e-3)


def test_flexible_mbr_screen_fails_and_sizes_ei():
    ei, t, theta, mbr = 50e3, 500e3, 0.2, 2.5
    # R = sqrt(EI/T) / theta = sqrt(0.1) / 0.2 = 1.5811 m
    assert developed_min_radius(ei, t, theta) == pytest.approx(1.58114, rel=1e-5)
    # EI_req = T (theta MBR)^2 = 500e3 * 0.25 = 125e3
    assert required_effective_ei(mbr, t, theta) == pytest.approx(125e3)
    res = screen_bend_stiffener(ei, t, theta, mbr)
    assert not res.passes
    assert res.u_curvature == pytest.approx(mbr / 1.58114, rel=1e-5)
    assert screen_bend_stiffener(125e3, t, theta, mbr).passes


def test_flexible_armour_utilisation_hand_check():
    arm = TensileArmour(
        metallic_area=0.004, lay_angle_deg=35.0, smys=700e6, mean_radius=0.12
    )
    sigma = armour_tension_stress(arm, 500e3)
    # 500e3 / (0.004 cos35) = 152.6 MPa
    assert sigma == pytest.approx(152.6e6, rel=1e-3)
    assert allowable_wire_stress(700e6, LoadCase.NORMAL, edition="2008") == pytest.approx(469e6)
    res = verify_flexible_pipe(arm, 500e3, load_case=LoadCase.NORMAL, edition="2008")
    assert res.u_tension == pytest.approx(sigma / 469e6)
    assert res.passes
    assert not verify_flexible_pipe(arm, 1.6e6, load_case=LoadCase.NORMAL, edition="2008").passes


def test_invalid_inputs_rejected():
    with pytest.raises(ValueError):
        developed_min_radius(0.0, 1.0, 0.1)
    with pytest.raises(ValueError):
        screen_bend_stiffener(1e3, 1e3, 0.1, -1.0)
