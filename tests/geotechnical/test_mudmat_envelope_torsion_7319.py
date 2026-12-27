"""Torsion in the mudmat V-H envelope (#7319): Dunne (2016) H-T sliding limit."""
import math

import pytest

from digitalmodel.geotechnical.mudmat_torsion import horizontal_torsion_sliding
from digitalmodel.geotechnical.mudmat_vhm import evaluate_case, vh_envelope

BASE = {"width_b_m": 5.0, "length_l_m": 5.0, "embedment_depth_m": 0.0}
CLAY = {"name": "uniform-clay", "status": "synthetic", "basis": "generic example, not a site",
        "condition": "undrained", "submerged_unit_weight_kn_m3": 6.0,
        "undrained_shear_strength_kpa": 20.0}
SAND = {"name": "medium-sand", "status": "synthetic", "basis": "generic example, not a site",
        "condition": "drained", "submerged_unit_weight_kn_m3": 9.0, "friction_angle_deg": 30.0}


def _sliding(width, length, horizontal, torsion):
    return horizontal_torsion_sliding(width_b_m=width, length_l_m=length, su_kpa=20.0,
                                      horizontal_load_kn=horizontal, torsion_knm=torsion)


def test_zero_torsion_keeps_the_envelope():
    assert vh_envelope(BASE, CLAY, n_points=5, torsion_knm=0.0) == vh_envelope(
        BASE, CLAY, n_points=5)


def test_torsion_caps_the_horizontal_reach_at_the_dunne_limit():
    plain = vh_envelope(BASE, CLAY, n_points=5)
    torsion = 0.5 * _sliding(5.0, 5.0, 0.0, 1.0)["torsion_capacity_knm"]
    points = vh_envelope(BASE, CLAY, n_points=5, torsion_knm=torsion)
    h_last = points[-1]["horizontal_kn"]
    assert h_last < plain[-1]["horizontal_kn"]
    # The last point lies on the H-T sliding limit of the full base (M = 0).
    assert _sliding(5.0, 5.0, h_last, torsion)["utilisation"] == pytest.approx(1.0, abs=1e-6)
    # At M = 0 the H-T limit does not depend on V: below it V_max is unchanged.
    for point in points[:-1]:
        case = {"case_id": "t", "method": "x", "geometry": BASE, "soil": CLAY,
                "load_case": {"vertical_kn": point["vertical_kn"], "moment_knm": 0.0,
                              "horizontal_kn": point["horizontal_kn"], "torsion_knm": torsion}}
        result = evaluate_case(case)
        assert result["bearing_utilisation"] == pytest.approx(1.0, abs=1e-3)
        assert result["torsion_sliding_utilisation"] < 1.0
    assert points[0]["vertical_kn"] == plain[0]["vertical_kn"]


def test_torsion_with_moment_uses_the_effective_base():
    torsion = 300.0
    points = vh_envelope(BASE, CLAY, moment_knm=200.0, n_points=4, torsion_knm=torsion)
    for point in points[1:-1]:
        v, h = point["vertical_kn"], point["horizontal_kn"]
        width = 5.0 - 2.0 * 200.0 / v
        assert _sliding(width, 5.0, h, torsion)["utilisation"] <= 1.0 + 1e-9
        case = {"case_id": "t", "method": "x", "geometry": BASE, "soil": CLAY,
                "load_case": {"vertical_kn": 0.999 * v, "horizontal_kn": h,
                              "moment_knm": 200.0, "torsion_knm": torsion}}
        assert evaluate_case(case)["torsion_sliding_utilisation"] <= 1.0 + 1e-3


def test_torsion_above_the_pure_torsion_capacity_is_refused():
    t_max = _sliding(5.0, 5.0, 0.0, 1.0)["torsion_capacity_knm"]
    with pytest.raises(ValueError, match="torsion"):
        vh_envelope(BASE, CLAY, n_points=3, torsion_knm=1.01 * t_max)


def test_torsion_sign_does_not_matter():
    assert vh_envelope(BASE, CLAY, n_points=3, torsion_knm=-400.0) == vh_envelope(
        BASE, CLAY, n_points=3, torsion_knm=400.0)


def test_drained_torsion_is_refused():
    with pytest.raises(ValueError, match="undrained"):
        vh_envelope(BASE, SAND, n_points=3, torsion_knm=100.0)


@pytest.mark.parametrize("bad", [math.nan, math.inf, "1"])
def test_non_finite_torsion_is_refused(bad):
    with pytest.raises((ValueError, TypeError)):
        vh_envelope(BASE, CLAY, n_points=3, torsion_knm=bad)


def test_narrow_feasible_band_near_the_torsion_limit_is_found():
    # Under a moment, torsion sets a minimum V (B' grows with V) and bearing a
    # maximum; the band can fall between scan points (Codex review on #8427).
    torsion = 918.478703
    points = vh_envelope(BASE, CLAY, moment_knm=200.0, n_points=2, torsion_knm=torsion)
    v = points[0]["vertical_kn"]
    case = {"case_id": "t", "method": "x", "geometry": BASE, "soil": CLAY,
            "load_case": {"vertical_kn": v, "horizontal_kn": 0.0, "moment_knm": 200.0,
                          "torsion_knm": torsion}}
    result = evaluate_case(case)
    assert result["bearing_utilisation"] == pytest.approx(1.0, abs=1e-6)
    assert result["torsion_sliding_utilisation"] <= 1.0


def test_factored_torsion_uses_the_envelopes_horizontal_load():
    factors = {"bearing": 1.3, "sliding": 1.5, "source": "example"}
    points = vh_envelope(BASE, CLAY, torsion_knm=800.0, resistance_factors=factors)
    assert points[-1]["horizontal_factored_kn"] == pytest.approx(155.772459)
    case = {"case_id": "t", "method": "test", "geometry": BASE, "soil": CLAY,
            "resistance_factors": factors,
            "load_case": dict(vertical_kn=1000, horizontal_kn=200, moment_knm=0, torsion_knm=800)}
    result = evaluate_case(case)
    assert result["status"] == "pass"
    assert result["torsion_sliding_utilisation"] == pytest.approx(0.960848)
    assert result["status_factored"] == "fail"
    assert result["torsion_sliding_utilisation_factored"] == pytest.approx(1.085972)


def test_envelope_at_and_just_below_pure_torsion():
    # Dunne (2016), square base. Near the centre H' = 4 su b asinh(a/b)
    # and T_max - T = H^2 / (2 H') to leading order.
    limit = _sliding(5.0, 5.0, 0.0, 1.0)["torsion_capacity_knm"]
    for torsion, reach in [(limit, 0.0), (956.49464558, 0.000306155893)]:
        points = vh_envelope(BASE, CLAY, torsion_knm=torsion)
        assert points[-1]["horizontal_kn"] == pytest.approx(reach, rel=0.001)
        for point in points:
            ic = (1.0 + math.sqrt(1.0 - point["horizontal_kn"] / 500.0)) / 2.0
            assert point["vertical_kn"] == pytest.approx(500.0 * (2 + math.pi) * 1.2 * ic)
    # At exactly T_max any positive H is outside, even if the loss is sub-ulp.
    case = {"case_id": "pure", "method": "test", "geometry": BASE, "soil": CLAY,
            "load_case": dict(vertical_kn=1000, horizontal_kn=1e-6, moment_knm=0, torsion_knm=limit)}
    case["resistance_factors"] = {"sliding": 1.0, "bearing": 1.0, "source": "unity check"}
    result = evaluate_case(case)
    assert result["status"] == result["status_factored"] == "fail"
