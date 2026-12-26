"""Issue #8060: package thermal resistance stack and warpage screen, by hand.

All layer values are synthetic. The resistance check is R = t / (k A)
(Fundamentals of Heat and Mass Transfer, 7th ed., ch. 3). The warpage check
is Timoshenko's bi-metal curvature (J. Opt. Soc. Am. 11(3), 1925, 233-255).
"""

import math

import pytest

from digitalmodel.thermal.package_thermal import (
    package_thermal_resistance_stack,
    package_warpage_screen,
    stack_curvature,
)

TWO_LAYER = [
    # 0.5 mm, k 100, 100 mm2: 0.0005 / (100 x 1e-4) = 0.05 K/W
    {"name": "die", "thickness_mm": 0.5, "conductivity_w_mk": 100.0, "area_mm2": 100.0},
    # 0.05 mm, k 5, 100 mm2: 0.00005 / (5 x 1e-4) = 0.1 K/W
    {"name": "TIM", "thickness_mm": 0.05, "conductivity_w_mk": 5.0, "area_mm2": 100.0},
]


def test_two_layer_stack_matches_t_over_k_a():
    r = package_thermal_resistance_stack(100.0, TWO_LAYER, {"rth_k_w": 0.5}, 25.0, 105.0)
    layers = r["layers"]
    assert layers[0]["resistance_k_w"] == pytest.approx(0.05, rel=1e-12)
    assert layers[1]["resistance_k_w"] == pytest.approx(0.1, rel=1e-12)
    assert r["theta_jc_k_w"] == pytest.approx(0.15, rel=1e-12)
    assert r["theta_ca_k_w"] == pytest.approx(0.5, rel=1e-12)
    assert r["theta_ja_k_w"] == pytest.approx(0.65, rel=1e-12)
    assert r["junction_temp_c"] == pytest.approx(90.0, rel=1e-12)
    assert r["margin_k"] == pytest.approx(15.0, rel=1e-12)
    assert r["status"] == "within limit"
    assert r["dominant"]["name"] == "sink to ambient"
    assert sum(x["fraction_of_theta_ja"] for x in r["layers"]) + r["sink"]["fraction_of_theta_ja"] \
        == pytest.approx(1.0, rel=1e-12)
    assert r["review"] == {}


def test_convection_sink_and_case_side_layers():
    stack = TWO_LAYER + [{"name": "TIM2", "thickness_mm": 0.1, "conductivity_w_mk": 4.0,
                          "area_mm2": 400.0, "segment": "case_to_sink"}]
    # TIM2: 0.0001 / (4 x 4e-4) = 0.0625 K/W; sink 1 / (h A) = 1 / (500 x 0.01) = 0.2 K/W.
    r = package_thermal_resistance_stack(200.0, stack, {"h_w_m2k": 500.0, "area_mm2": 10000.0},
                                         35.0, 100.0)
    assert r["theta_jc_k_w"] == pytest.approx(0.15, rel=1e-12)
    assert r["theta_ca_k_w"] == pytest.approx(0.0625 + 0.2, rel=1e-12)
    tj = 35.0 + 200.0 * (0.15 + 0.2625)
    assert r["junction_temp_c"] == pytest.approx(tj, rel=1e-12)  # 117.5 degC
    assert r["margin_k"] == pytest.approx(100.0 - tj, rel=1e-12)
    assert r["status"] == "exceeds limit"


def _timoshenko(a1, a2, e1, e2, t1, t2, dt):
    m, n, h = t1 / t2, e1 / e2, t1 + t2
    return 6.0 * (a2 - a1) * dt * (1 + m) ** 2 / (
        h * (3 * (1 + m) ** 2 + (1 + m * n) * (m * m + 1.0 / (m * n))))


@pytest.mark.parametrize("t1,t2,e1,e2", [(0.5, 0.5, 100.0, 100.0), (0.3, 0.9, 130.0, 25.0),
                                         (1.2, 0.2, 70.0, 200.0)])
def test_two_layer_curvature_matches_timoshenko(t1, t2, e1, e2):
    a1, a2, dt = 3e-6, 17e-6, -200.0
    k = stack_curvature([a1 * 1e6, a2 * 1e6], [e1, e2], [t1, t2], dt)
    ref = _timoshenko(a1, a2, e1 * 1e9, e2 * 1e9, t1 * 1e-3, t2 * 1e-3, dt)
    assert k["curvature_1_m"] == pytest.approx(ref, rel=1e-9)


def test_equal_layers_give_three_halves_delta_alpha_dt_over_h():
    k = stack_curvature([3.0, 17.0], [100.0, 100.0], [0.5, 0.5], 100.0)
    assert k["curvature_1_m"] == pytest.approx(1.5 * 14e-6 * 100.0 / 1e-3, rel=1e-12)


def test_uniform_cte_stack_does_not_bend():
    k = stack_curvature([10.0, 10.0, 10.0], [100.0, 20.0, 5.0], [0.3, 0.6, 0.1], -200.0)
    assert k["curvature_1_m"] == pytest.approx(0.0, abs=1e-12)
    assert k["mid_plane_strain"] == pytest.approx(10e-6 * -200.0, rel=1e-12)


def test_warpage_is_the_arc_sagitta_over_each_diagonal():
    r = package_warpage_screen([10.0, 10.0], [40.0, 30.0], [3.0, 17.0], [100.0, 100.0],
                               [0.5, 0.5], -200.0)
    kappa = abs(1.5 * 14e-6 * -200.0 / 1e-3)  # 4.2 1/m
    radius = 1.0 / kappa
    for key, diag in (("die", math.hypot(10.0, 10.0)), ("substrate", 50.0)):
        half = diag / 2000.0
        sag_um = (radius - math.sqrt(radius**2 - half**2)) * 1e6
        assert r["warpage"][key]["warpage_um"] == pytest.approx(sag_um, rel=1e-9)
    assert r["cte_mismatch_strain"] == pytest.approx(14e-6 * 200.0, rel=1e-12)
    assert r["limit"]["status"] == "not established"
    assert r["review"] == {}


def test_caller_limit_is_compared():
    r = package_warpage_screen([10.0, 10.0], [40.0, 30.0], [3.0, 17.0], [100.0, 100.0],
                               [0.5, 0.5], -200.0, warpage_limit_um=100.0)
    assert r["limit"]["status"] == "exceeds limit"  # substrate sagitta about 1313 um


@pytest.mark.parametrize("bad", [
    [],
    [{"name": "x", "thickness_mm": -1.0, "conductivity_w_mk": 1.0, "area_mm2": 1.0}],
    [{"name": "x", "thickness_mm": 1.0, "conductivity_w_mk": 1.0, "area_mm2": 1.0,
      "segment": "lid"}],
    [{"name": "x", "thickness_mm": 1.0, "conductivity_w_mk": True, "area_mm2": 1.0}],
])
def test_bad_stacks_are_refused(bad):
    with pytest.raises(ValueError):
        package_thermal_resistance_stack(10.0, bad, {"rth_k_w": 1.0}, 25.0, 100.0)


def test_bad_sink_and_warpage_inputs_are_refused():
    with pytest.raises(ValueError):
        package_thermal_resistance_stack(10.0, TWO_LAYER, {"rth_k_w": 1.0, "h_w_m2k": 5.0},
                                         25.0, 100.0)
    with pytest.raises(ValueError):
        package_thermal_resistance_stack(10.0, TWO_LAYER, 0.5, 25.0, 100.0)
    with pytest.raises(ValueError):
        stack_curvature([3.0], [100.0], [0.5], 100.0)
    with pytest.raises(ValueError):
        stack_curvature([3.0, 17.0], [100.0], [0.5, 0.5], 100.0)
    with pytest.raises(ValueError):
        package_warpage_screen([10.0], [40.0, 30.0], [3.0, 17.0], [100.0, 100.0],
                               [0.5, 0.5], -200.0)
