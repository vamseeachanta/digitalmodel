"""Soft-clay strength gradient in the stiff-over-soft spudcan screen (#7713).

Expected values are hand arithmetic written here independently. Soft clay:
su_b(z) = su_b + k (z - t). Net soft-clay pressure at a bearing plane follows
Hu et al. (2015) equation 5, the in-repo reference q = 6.34 su + 0.56 k D,
with su taken at the bearing plane. Crust punching rests on that net pressure
at the interface (weak-layer paper equation 6, 4*alpha = 3).
"""

import math

import pytest

from digitalmodel.geotechnical.spudcan_clay_crust import (
    StiffOverSoftClay,
    clay_crust_screen,
    net_pressure_kpa,
    stiff_over_soft_clay_screen,
)
from digitalmodel.geotechnical.spudcan_clay_crust_cases import compare_published_case

D = 20.0
AREA = math.pi / 4 * D * D


def group_ii(**overrides):
    values = dict(crust_thickness_m=10.0, su_crust_kpa=100.0, su_soft_kpa=25.0,
                  soft_bottom_m=140.0, crust_weight_kn_m3=5.88, soft_weight_kn_m3=5.88,
                  soft_gradient_kpa_m=2.0)
    values.update(overrides)
    return StiffOverSoftClay(**values)


def test_gradient_raises_punching_support_by_hu_equation_5():
    screen = clay_crust_screen(group_ii(), D, preload_kn=100000.0)
    method = screen["methods"]["punching_6.34"]
    # 6.34*25 + 0.56*2*20 + 3*100*10/20 = 158.5 + 22.4 + 150 = 330.9 kPa at z = 0.
    assert method["peak_load_kn"] == pytest.approx(330.9 * AREA, rel=1e-9)
    assert method["peak_tip_depth_m"] == pytest.approx(0.0)
    # Interface: 180.9 kPa net plus 5.88*10 overburden.
    assert method["interface_load_kn"] == pytest.approx((180.9 + 58.8) * AREA, rel=1e-9)


def test_soft_clay_strength_increases_below_the_interface():
    screen = clay_crust_screen(group_ii(), D, preload_kn=100000.0, depths_m=[30.0])
    point = next(p for p in screen["methods"]["punching_6.34"]["curve"]
                 if p["tip_depth_m"] == 30.0)
    # su_b(30) = 25 + 2*20 = 65 kPa; 6.34*65 + 22.4 = 434.5 kPa net; 5.88*30 overburden.
    assert point["pressure_kpa"] == pytest.approx(434.5 + 176.4, rel=1e-9)
    assert point["branch"] == "soft_clay_general_shear"


def test_uniform_clay_factor_is_not_established_with_a_gradient():
    screen = clay_crust_screen(group_ii(), D, preload_kn=100000.0)
    assert screen["methods"]["punching_6.05"]["status"] == "not established"
    assert screen["governing_method"] == "punching_6.34"
    assert screen["spread_ratio"] == pytest.approx(1.0)


def test_zero_gradient_is_unchanged():
    base = dict(crust_thickness_m=7.0, su_crust_kpa=50.0, su_soft_kpa=10.0,
                soft_bottom_m=140.0, crust_weight_kn_m3=5.88, soft_weight_kn_m3=5.88)
    old = clay_crust_screen(StiffOverSoftClay(**base), D, preload_kn=1.0)
    new = clay_crust_screen(StiffOverSoftClay(**base, soft_gradient_kpa_m=0.0), D, preload_kn=1.0)
    assert new == old
    assert old["methods"]["punching_6.05"]["status"] == "executed"


def test_negative_gradient_is_rejected():
    with pytest.raises(ValueError):
        clay_crust_screen(group_ii(soft_gradient_kpa_m=-1.0), D, preload_kn=1.0)


def test_direct_pressure_refuses_nan_gradient():
    with pytest.raises(ValueError, match="soft_gradient_kpa_m"):
        net_pressure_kpa(group_ii(soft_gradient_kpa_m=math.nan), D, 10.0, 6.34)


def test_group_ii_is_compared_with_the_published_ldfe_peak():
    result = compare_published_case("lee_2015_group_ii_spudcan_a")
    assert result["status"] == "compared"
    assert result["governing_method"] == "punching_6.34"
    expected = 330.9 * AREA / 1000.0  # 103.96 MN
    assert result["screen_peak_mn"]["punching_6.34"] == pytest.approx(expected, rel=1e-9)
    assert "punching_6.05" not in result["screen_peak_mn"]
    assert result["screen_to_published_ratio"] == pytest.approx(expected / 173.52, rel=1e-9)


def test_mcp_function_accepts_the_gradient():
    result = stiff_over_soft_clay_screen(
        diameter_m=D, crust_thickness_m=10.0, su_crust_kpa=100.0, su_soft_kpa=25.0,
        soft_bottom_m=140.0, crust_weight_kn_m3=5.88, soft_weight_kn_m3=5.88,
        preload_kn=100000.0, soft_gradient_kpa_m=2.0)
    assert result["peak_load_kn"] == pytest.approx(330.9 * AREA, rel=1e-9)
    assert result["assumptions"]["soft_gradient_kpa_m"] == 2.0
    with pytest.raises(ValueError):
        stiff_over_soft_clay_screen(
            diameter_m=D, crust_thickness_m=10.0, su_crust_kpa=100.0, su_soft_kpa=25.0,
            soft_bottom_m=140.0, crust_weight_kn_m3=5.88, soft_weight_kn_m3=5.88,
            preload_kn=1.0, soft_gradient_kpa_m="2")
