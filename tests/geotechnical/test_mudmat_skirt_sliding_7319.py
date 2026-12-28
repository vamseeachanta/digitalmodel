"""Skirt side resistance in mudmat sliding (#7319).

Form: API RP 2GEO (2011), as implemented in groundhog 0.15.0
``shallowfoundations.capacity.slidingcapacity_undrained_api`` and
``slidingcapacity_drained_api``; clause locators not established.
Undrained: Delta H = K_ru su_ave A_h (K_ru = 4 for full contact).
Drained: Delta H = 0.5 K_rd gamma' D A_h, K_rd = K_p - 1/K_p,
K_p = tan^2(45 + phi/2). A_h = D x L (skirt section normal to H along B).
"""
import math

import pytest

from digitalmodel.geotechnical.mudmat_vhm import evaluate_case, expand_cases, vh_envelope

CLAY = {"name": "uniform-clay", "status": "synthetic", "basis": "generic example, not a site",
        "condition": "undrained", "submerged_unit_weight_kn_m3": 6.0,
        "undrained_shear_strength_kpa": 20.0}
SAND = {"name": "medium-sand", "status": "synthetic", "basis": "generic example, not a site",
        "condition": "drained", "submerged_unit_weight_kn_m3": 8.0, "friction_angle_deg": 30.0}
LINEAR = {"name": "linear-clay", "status": "synthetic", "basis": "generic example, not a site",
          "condition": "undrained", "su_mudline_kpa": 10.0, "su_gradient_kpa_per_m": 4.0}


def _case(soil, skirt, horizontal, depth=0.5, vertical=500.0, **extra):
    geometry = {"width_b_m": 4.0, "length_l_m": 6.0, "embedment_depth_m": depth}
    if skirt:
        geometry["skirt_side_resistance"] = True
        geometry.update(extra)
    return {"case_id": "c", "geometry": geometry, "soil": dict(soil),
            "load_case": {"name": "l", "vertical_kn": vertical, "horizontal_kn": horizontal,
                          "moment_knm": 0.0},
            "method": "m"}


def test_undrained_skirt_adds_kru_su_ah():
    # Base A su = 24 x 20 = 480 kN; Delta H = 4 x 20 x (0.5 x 6) = 240 kN; total 720 kN.
    bare = evaluate_case(_case(CLAY, False, 600.0))
    skirted = evaluate_case(_case(CLAY, True, 600.0))
    assert bare["sliding_utilisation"] == pytest.approx(600.0 / 480.0)
    assert skirted["sliding_utilisation"] == pytest.approx(600.0 / 720.0)
    assert any("skirt side resistance" in n for n in skirted["notes"])


def test_undrained_reaction_coefficient_two_without_active_side():
    # K_ru = 2: Delta H = 2 x 20 x 3 = 120 kN; total 600 kN.
    case = _case(CLAY, True, 300.0, skirt_reaction_coefficient=2.0)
    assert evaluate_case(case)["sliding_utilisation"] == pytest.approx(300.0 / 600.0)


def test_drained_skirt_adds_half_krd_gamma_d_ah():
    # phi 30: K_p = 3, K_rd = 3 - 1/3 = 8/3; D = 1, A_h = 6 m2:
    # Delta H = 0.5 x 8/3 x 8 x 1 x 6 = 64 kN. Base V tan(phi) = 500 tan 30 = 288.675 kN.
    skirted = evaluate_case(_case(SAND, True, 200.0, depth=1.0))
    base = 500.0 * 0.5773502691896257
    assert skirted["sliding_utilisation"] == pytest.approx(200.0 / (base + 64.0))


def test_linear_su_skirt_uses_average_su_over_skirt():
    # su_base = 10 + 4 x 0.5 = 12 kPa; base 24 x 12 = 288 kN.
    # su_ave = 10 + 4 x 0.25 = 11 kPa; Delta H = 4 x 11 x 3 = 132 kN; total 420 kN.
    skirted = evaluate_case(_case(LINEAR, True, 210.0))
    assert skirted["sliding_utilisation"] == pytest.approx(210.0 / 420.0)


def test_skirt_lifts_envelope_horizontal_limit():
    base = {"width_b_m": 4.0, "length_l_m": 6.0, "embedment_depth_m": 0.5}
    bare = vh_envelope(base, CLAY, n_points=3)
    skirted = vh_envelope({**base, "skirt_side_resistance": True}, CLAY, n_points=3)
    assert bare[-1]["horizontal_kn"] == pytest.approx(480.0, rel=1e-6)
    assert skirted[-1]["horizontal_kn"] == pytest.approx(720.0, rel=1e-6)


def test_no_embedment_gives_no_skirt_resistance():
    skirted = evaluate_case(_case(CLAY, True, 240.0, depth=0.0))
    assert skirted["sliding_utilisation"] == pytest.approx(240.0 / 480.0)


def test_default_is_unchanged_and_option_passes_through_expand_cases():
    load = {"name": "l", "vertical_kn": 500.0, "horizontal_kn": 600.0, "moment_knm": 0.0}
    plain = expand_cases(widths_m=[4.0], lengths_m=[6.0], embedments_m=[0.5],
                         soil_profiles=[CLAY], load_cases=[load])
    skirted = expand_cases(widths_m=[4.0], lengths_m=[6.0], embedments_m=[0.5],
                           soil_profiles=[CLAY], load_cases=[load], skirt_side_resistance=True)
    assert "skirt_side_resistance" not in plain[0]["geometry"]
    assert skirted[0]["geometry"]["skirt_side_resistance"] is True
    assert evaluate_case(skirted[0])["sliding_utilisation"] == pytest.approx(600.0 / 720.0)


@pytest.mark.parametrize("value", [0.5, 7.0, float("nan"), True])
def test_reaction_coefficient_out_of_range_is_refused(value):
    # A boolean is not a real number (TypeError from digitalmodel.common.validate).
    with pytest.raises((TypeError, ValueError), match="skirt_reaction_coefficient"):
        evaluate_case(_case(CLAY, True, 100.0, skirt_reaction_coefficient=value))


def test_linear_sliding_equality_and_excess():
    # Groundhog 0.15.0 undrained form, A su_base = 24 * 4.55, i_c = 0.5.
    soil = dict(LINEAR, su_mudline_kpa=3.8, su_gradient_kpa_per_m=1.5)
    case = _case(soil, False, 109.2, vertical=100.0)
    case["resistance_factors"] = {"sliding": 1.0, "bearing": 1.0, "source": "unity check"}
    result = evaluate_case(case)
    assert result["status"] == result["status_factored"] == "pass"
    assert result["bearing_utilisation"] == pytest.approx(100 / 380.950116)
    assert result["sliding_utilisation"] == pytest.approx(1.0)
    assert vh_envelope(case["geometry"], soil)[-1] == pytest.approx(
        {"horizontal_kn": 109.2, "vertical_kn": 380.950116})
    case["load_case"]["horizontal_kn"] = 109.21
    excess = evaluate_case(case)
    assert excess["status"] == excess["status_factored"] == "fail"
    assert excess["governing"] == "sliding"
    for suffix in ("", "_factored"):
        assert excess["sliding_utilisation" + suffix] == pytest.approx(109.21 / 109.2)
        assert math.isnan(excess["bearing_utilisation" + suffix])


def test_passive_skirt_removes_depth_credit():
    # Groundhog 0.15.0 verticalcapacity_undrained_api with d_c = 0.
    # H_base = 420 - 132 = 288 kN, i_c = 0.5, s_c = 0, su_base = 12 kPa.
    case = _case(LINEAR, True, 420.0, vertical=980.0)
    result = evaluate_case(case)
    assert result["bearing_utilisation"] == pytest.approx(980 / 956.055)
    assert result["status"] == "fail"
    assert vh_envelope(case["geometry"], LINEAR, n_points=3)[-1]["vertical_kn"] == pytest.approx(956.055)


@pytest.mark.parametrize("soil, depth, horizontal, capacity", [
    # General bearing equation at unity depth factors, retaining surcharge.
    # Clay: 24 [20 (pi + 2) (1 + 0.2 B/L) + 3].
    (CLAY, 0.5, 240.0, 2869.026404),
    # Sand: 24 [8 Nq sq + 16 Ngamma sgamma] at phi = 30 degrees.
    (SAND, 1.0, 64.0, 9136.533346),
])
def test_passive_skirt_preserves_overburden(soil, depth, horizontal, capacity):
    result = evaluate_case(_case(soil, True, horizontal, depth))
    assert result["bearing_utilisation"] == pytest.approx(500 / capacity)
    unloaded = evaluate_case(_case(soil, True, 0.0, depth))
    bare = evaluate_case(_case(soil, False, 0.0, depth))
    assert unloaded["bearing_utilisation"] == bare["bearing_utilisation"]


@pytest.mark.parametrize("horizontal, mobilised, residual", [(100, 100, 0), (300, 240, 60)])
def test_skirt_load_split(horizontal, mobilised, residual):
    note = evaluate_case(_case(CLAY, True, horizontal))["notes"][-1]
    assert "240.0 kN available" in note
    assert f"{mobilised:.1f} kN mobilised" in note
    assert f"base carries {residual:.1f} kN" in note
