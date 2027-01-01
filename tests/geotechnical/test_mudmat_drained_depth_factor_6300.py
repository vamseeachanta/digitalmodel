"""Issue #6300 residual: drained dc is 1 + 0.4 k, the same as at phi = 0.

Source assumed: Brinch Hansen (1970) is cited for dc = 1 + 0.4 k for phi > 0 and
d'c = 0.4 k for phi = 0; the bulletin itself has not been checked. In both cases
with k = D/B for D/B <= 1 and k = arctan(D/B) for D/B > 1. The module used
dc = dq - (1 - dq)/(Nc tan phi) for phi > 0, which tends to 1 + 0.389 k as phi -> 0+,
so dc stepped down just above phi = 0. A smaller drop in capacity remains just
above phi = 0 from the shape factor sc (#6300 open); see test_sc_drop_remains.

Issue #6300 row 4: drained, B = 5 m, L = 10 m, D = 0.5 m, gamma' = 8 kN/m3,
c' = 20 kPa, V = 1000 kN, H = 0, M = 0, interface angle = phi'.
Hand-worked values, k = 0.1, B'/L' = 0.5, A' = 50 m2:
    phi = 0, published additive form (as test_mudmat_drained_phi_zero_6300.py):
                   q = 20 x 5.141593 x (1 + 0.1 + 0.04) + 4 = 121.2283 kPa; V_ult = 6061.416 kN
    phi = 0, the module's product variant:
                   q = 20 x 5.141593 x 1.1 x 1.04 + 4 = 121.6396 kPa; V_ult = 6081.98 kN
    phi = 0.1 deg: Nc = 5.164731, Nq = 1.009014, Ngamma = 2.360e-5,
                   sc = 1.097683, sq = 1.000873, dq = 1.000348, dc = 1.04,
                   q = 20 x 5.164731 x 1.097683 x 1.04 + 4 x 1.009014 x 1.000873
                       x 1.000348 + 0.5 x 8 x 5 x 2.360e-5 x 0.8
                     = 117.92014 + 4.04098 + 0.00038 = 121.9615 kPa
                   V_ult = 6098.075 kN (as in the issue comment); +0.265 % on the
                   module's phi = 0 value, +0.605 % on the published 6061.416 kN.
"""

import math
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.geotechnical.mudmat import mudmat_bearing_capacity


def _drained(phi_deg, cohesion=20.0, depth=0.5, width=5.0, horizontal=0.0):
    return mudmat_bearing_capacity(
        width_b_m=width, length_l_m=2.0 * width, embedment_depth_m=depth,
        condition="drained", submerged_unit_weight_kn_m3=8.0,
        vertical_load_kn=1000.0, friction_angle_deg=phi_deg,
        effective_cohesion_kpa=cohesion, interface_friction_angle_deg=phi_deg,
        horizontal_load_kn=horizontal)


@pytest.mark.parametrize("phi_deg", [0.1, 1.0, 20.0, 35.0])
@pytest.mark.parametrize("depth, k", [(0.5, 0.1), (5.0, 1.0), (10.0, math.atan(2.0))])
def test_drained_dc_is_one_plus_0p4_k(phi_deg, depth, k):
    result = _drained(phi_deg, depth=depth)
    assert result.depth_factors["dc"] == pytest.approx(1.0 + 0.4 * k, rel=1e-12)


def test_dc_continuous_at_phi_zero():
    assert _drained(1e-6).depth_factors["dc"] == _drained(0.0).depth_factors["dc"]


def test_vertical_load_capacity_rises_from_phi_zero():
    """Row 4 of the issue: the module rises by 0.26 % (6081.98 to 6098.075 kN).

    6081.98 kN is the module's product variant at phi = 0, not the published
    additive value 6061.416 kN.
    """
    at_zero = _drained(0.0).vertical_capacity_kn
    at_0p1 = _drained(0.1).vertical_capacity_kn
    assert at_zero == pytest.approx(6081.98, abs=0.01)
    assert at_0p1 == pytest.approx(6098.075, abs=0.001)
    assert at_0p1 > at_zero


def test_numpy_scalar_inputs_match_float():
    r_np = _drained(np.float32(20.0), cohesion=np.int32(20), depth=np.int32(5))
    r_py = _drained(20.0, cohesion=20.0, depth=5.0)
    assert r_np.depth_factors["dc"] == pytest.approx(1.4, rel=1e-12)
    assert r_np.vertical_capacity_kn == pytest.approx(r_py.vertical_capacity_kn, rel=1e-6)


@pytest.mark.parametrize("bad", [float("nan"), True])
def test_nan_and_bool_friction_angle_refused(bad):
    with pytest.raises(ValueError):
        _drained(bad)


def test_sc_drop_remains_just_above_phi_zero():
    """dc no longer steps down; the remaining drop just above phi = 0 is sc (#6300 open).

    Row 4: V = 6081.982 kN at 0, 6067.257 kN at 1e-6 deg (-0.242 %),
    6070.327 kN at 0.01 deg (-0.192 %); back above the phi = 0 value by 0.048 deg.
    """
    at_zero = _drained(0.0)
    assert _drained(1e-6).vertical_capacity_kn == pytest.approx(6067.257, abs=0.001)
    assert _drained(0.01).vertical_capacity_kn == pytest.approx(6070.327, abs=0.001)
    assert _drained(0.01).depth_factors["dc"] == at_zero.depth_factors["dc"]
    assert _drained(0.01).shape_factors["sc"] < at_zero.shape_factors["sc"]
    assert _drained(0.048).vertical_capacity_kn > at_zero.vertical_capacity_kn


def test_benchmark_case_embedded_cohesion_matches_module():
    """benchmarks/geotechnical case mudmat-drained-embedded-cohesion is on dc = 1 + 0.4 k.

    The case is assumed, so the benchmark tests only check that it runs; this
    pins its expected values. Hand check: dc = 1 + 0.4 x 0.5 = 1.2,
    q = 326.685729 + 661.591912 + 457.932826 = 1446.210467 kPa, V = q x 36.
    """
    cases_path = Path(__file__).resolve().parents[2] / "benchmarks" / "geotechnical" / "cases.yaml"
    loaded = yaml.safe_load(cases_path.read_text(encoding="utf-8"))
    cases = loaded if isinstance(loaded, list) else loaded["cases"]
    (case,) = [c for c in cases if c["id"] == "mudmat-drained-embedded-cohesion"]
    assert "1 + 0.4 k" in case["source"]["ref"]
    result = mudmat_bearing_capacity(**case["kwargs"])
    expected = case["expected"]
    assert expected["dc"] == pytest.approx(1.2, rel=1e-12)
    assert result.depth_factors["dc"] == pytest.approx(expected["dc"], rel=1e-9)
    assert result.depth_factors["dq"] == pytest.approx(expected["dq"], rel=1e-9)
    assert result.q_ult_kpa == pytest.approx(expected["q"], rel=1e-9)
    assert result.vertical_capacity_kn == pytest.approx(expected["V"], rel=1e-9)
    assert result.sliding_capacity_kn == pytest.approx(expected["H"], rel=1e-9)
