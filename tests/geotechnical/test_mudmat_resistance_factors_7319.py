"""Caller-supplied resistance factors on the mudmat V-H-M envelope and cases (#7319).

No code factor is built in: the values and their source come from the caller
(the code's factor values are not established in this module). The factored
envelope divides V by the bearing factor and H by the sliding factor, the
convention of groundhog 0.15.0 ``envelope_undrained_api``.
"""
import math

import pytest

from digitalmodel.geotechnical.mudmat_vhm import evaluate_case, vh_envelope

BASE = {"width_b_m": 6.0, "length_l_m": 10.0, "embedment_depth_m": 0.0}
SOIL = {"condition": "undrained", "su_mudline_kpa": 5.0, "su_gradient_kpa_per_m": 1.5}
FACTORS = {"bearing": 2.0, "sliding": 1.5, "source": "caller example, not a code value"}


def test_envelope_without_factors_has_no_factored_keys():
    points = vh_envelope(BASE, SOIL, n_points=3)
    assert all(set(p) == {"horizontal_kn", "vertical_kn"} for p in points)


def test_factored_envelope_divides_v_and_h():
    plain = vh_envelope(BASE, SOIL, n_points=3)
    factored = vh_envelope(BASE, SOIL, n_points=3, resistance_factors=FACTORS)
    # Unfactored V at H = 0 is 2133.19 kN (groundhog 0.15.0 benchmark): 1066.60 kN factored.
    assert factored[0]["vertical_factored_kn"] == pytest.approx(2133.19 / 2.0, abs=0.01)
    for p, f in zip(plain, factored):
        assert f["vertical_kn"] == p["vertical_kn"]
        assert f["vertical_factored_kn"] == pytest.approx(p["vertical_kn"] / 2.0)
        assert f["horizontal_factored_kn"] == pytest.approx(p["horizontal_kn"] / 1.5)
        assert f["resistance_factor_source"] == FACTORS["source"]


def _case(**load):
    return {"case_id": "c", "geometry": dict(BASE), "soil": dict(SOIL), "method": "m",
            "load_case": {"name": "l", "vertical_kn": 800.0, "horizontal_kn": 120.0,
                          "moment_knm": 0.0, **load}}


def test_case_factored_utilisations_and_status():
    plain = evaluate_case(_case())
    case = _case()
    case["resistance_factors"] = FACTORS
    out = evaluate_case(case)
    assert out["bearing_utilisation"] == plain["bearing_utilisation"]
    # Envelope convention: 2 x 800 / V_ult(H = 1.5 x 120 = 180 kN). x = 1.8,
    # F = 1.26456, i_c = 0.5 - 0.5 sqrt(1 - 180/300) = 0.18377, s_c = 0.0098457
    # x (1 - 2 i_c) x 0.6 = 0.0037362, K_c = 0.81996, q_u = 1.26456 x 27.95 x
    # 0.81996 = 28.981 kPa, V_ult = 60 x 28.981 = 1738.87 kN: 1600/1738.87 = 0.92014.
    assert out["bearing_utilisation_factored"] == pytest.approx(0.92014, abs=5e-5)
    # 120 kN against A su = 60 x 5 = 300 kN: 0.4 unfactored, 0.6 factored.
    assert out["sliding_utilisation_factored"] == pytest.approx(0.6)
    assert out["status_factored"] == "pass"
    assert out["resistance_factor_source"] == FACTORS["source"]


def test_overturned_case_factored_status_fails():
    case = _case(moment_knm=2400.0)  # e = 3 m = B/2: B - 2e = 0
    case["resistance_factors"] = FACTORS
    out = evaluate_case(case)
    assert out["status_factored"] == "fail"
    assert math.isinf(out["bearing_utilisation_factored"])


@pytest.mark.parametrize("bad", [
    {"bearing": 0.9, "sliding": 1.5, "source": "x"},
    {"bearing": 2.0, "sliding": float("nan"), "source": "x"},
    {"bearing": 2.0, "sliding": 1.5},
    {"bearing": 2.0, "sliding": 1.5, "source": ""},
    {"bearing": True, "sliding": 1.5, "source": "x"},
])
def test_invalid_factors_are_refused(bad):
    # TypeError for a value that is not a real number (digitalmodel.common.validate).
    with pytest.raises((TypeError, ValueError)):
        vh_envelope(BASE, SOIL, n_points=2, resistance_factors=bad)
