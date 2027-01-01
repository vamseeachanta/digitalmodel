"""V-H-M paths forward or refuse the unsupported bottom-area share (issue #6494).

The second reader's case: 3 x 4 m base, D = 0, su = 25 kPa, gamma' = 8 kN/m3,
V = 1600 kN, H = M = 0, share 0.20. Hand check: phi = 0, Nc = 2 + pi,
sc = 1 + 0.2 * 3/4 = 1.15, q_ult = 25 * 5.14159 * 1.15 = 147.8208 kPa;
supported area 0.8 * 12 = 9.6 m2; V_ult = 1419.0796 kN; 1600 / 1419.0796 =
1.12749, so the case fails. Without forwarding the share the module reported
0.9020 (1600 / 1773.849) and pass. Synthetic inputs, not project data.
"""

import datetime
import math

import numpy as np
import pytest

from digitalmodel.geotechnical.mudmat_vhm import evaluate_case, vh_envelope

SOIL = {"condition": "undrained", "undrained_shear_strength_kpa": 25.0,
        "submerged_unit_weight_kn_m3": 8.0}
V_ULT = 25.0 * (2.0 + math.pi) * 1.15 * 0.8 * 12.0  # 1419.0796 kN


def geometry(fraction=0.20):
    return {"width_b_m": 3.0, "length_l_m": 4.0, "embedment_depth_m": 0.0,
            "unsupported_area_fraction": fraction}


def case(fraction=0.20, soil=SOIL, **load):
    return {"case_id": "c", "method": "m", "geometry": geometry(fraction), "soil": soil,
            "load_case": {"vertical_kn": 1600.0, "horizontal_kn": 0.0, "moment_knm": 0.0,
                          **load}}


def test_evaluate_case_applies_share_and_fails():
    result = evaluate_case(case())
    assert V_ULT == pytest.approx(1419.079572, rel=1e-9)
    assert result["bearing_utilisation"] == pytest.approx(1600.0 / V_ULT, rel=1e-12)
    assert result["bearing_utilisation"] == pytest.approx(1.127491, rel=1e-6)
    assert result["status"] == "fail"


def test_factored_case_applies_share():
    factored = evaluate_case({**case(), "resistance_factors": {
        "bearing": 1.0, "sliding": 1.0, "source": "unit factors, test"}})
    assert factored["bearing_utilisation_factored"] == pytest.approx(1600.0 / V_ULT)
    assert factored["status_factored"] == "fail"


def test_envelope_applies_share():
    points = vh_envelope(geometry(), SOIL, n_points=2)
    assert points[0]["vertical_kn"] == pytest.approx(V_ULT, rel=1e-9)
    # Sliding resistance on the supported area: 25 * 9.6 = 240 kN.
    assert points[-1]["horizontal_kn"] == pytest.approx(240.0, rel=1e-9)


def test_zero_share_and_int32_share_match_full_area():
    full = evaluate_case(case(fraction=0))
    assert full["bearing_utilisation"] == pytest.approx(1600.0 / (V_ULT / 0.8), rel=1e-12)
    assert evaluate_case(case(fraction=np.int32(0)))["status"] == full["status"]
    assert evaluate_case(case(fraction=np.float32(0.2)))["status"] == "fail"


def test_linear_su_soil_refuses_share():
    soil = {"condition": "undrained", "su_mudline_kpa": 5.0, "su_gradient_kpa_per_m": 1.5}
    with pytest.raises(ValueError, match="linear-su"):
        evaluate_case(case(soil=soil))
    with pytest.raises(ValueError, match="linear-su"):
        vh_envelope(geometry(), soil)
    # A zero share is the default and stays accepted.
    assert evaluate_case(case(fraction=0.0, soil=soil))["status"] in ("pass", "fail")


def test_torsion_refuses_share():
    with pytest.raises(ValueError, match="torsion"):
        evaluate_case(case(torsion_knm=0.0))
    with pytest.raises(ValueError, match="torsion"):
        vh_envelope(geometry(), SOIL, torsion_knm=10.0)


@pytest.mark.parametrize("bad", [
    math.nan, math.inf, -0.1, 1.0, True, np.bool_(False), None, "0.2", 0.2 + 0j,
    np.timedelta64(1, "s"), datetime.timedelta(0), datetime.datetime(2026, 1, 1),
    np.ma.masked,
])
def test_share_domain(bad):
    with pytest.raises((TypeError, ValueError)):
        evaluate_case(case(fraction=bad))
    with pytest.raises((TypeError, ValueError)):
        vh_envelope(geometry(bad), SOIL)


def test_skirt_passive_surcharge_uses_supported_area():
    from digitalmodel.geotechnical.mudmat import mudmat_bearing_capacity
    from digitalmodel.geotechnical.mudmat_vhm import _capacity

    depth, horizontal = 1.0, 300.0
    base = {**geometry(), "embedment_depth_m": depth, "skirt_side_resistance": True}
    # Skirt Delta H = 4 * 25 * (1 * 4) = 400 kN >= H: all 300 kN mobilised, base carries 0.
    result = _capacity(base, SOIL, 1000.0, horizontal, 0.0)
    inner = mudmat_bearing_capacity(
        width_b_m=3.0, length_l_m=4.0, embedment_depth_m=0.0, condition="undrained",
        submerged_unit_weight_kn_m3=8.0, vertical_load_kn=1000.0,
        undrained_shear_strength_kpa=25.0, unsupported_area_fraction=0.2)
    # phi = 0: Nq = sq = iq = 1; surcharge 8 * 1 = 8 kPa on 9.6 m2 = 76.8 kN.
    assert result.vertical_capacity_kn == pytest.approx(inner.vertical_capacity_kn + 76.8)
    assert result.vertical_capacity_kn == pytest.approx(V_ULT + 76.8)
