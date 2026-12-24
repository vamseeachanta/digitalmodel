"""Issue #6300 residual: drained dc is Brinch Hansen's 1 + 0.4 k, the same as at phi = 0.

Brinch Hansen (1970) gives dc = 1 + 0.4 k for phi > 0 and d'c = 0.4 k for phi = 0,
with k = D/B for D/B <= 1 and k = arctan(D/B) for D/B > 1. The module used
dc = dq - (1 - dq)/(Nc tan phi) for phi > 0, which tends to 1 + 0.389 k as phi -> 0+,
so a vertically loaded drained mudmat lost capacity between phi = 0 and phi = 0.1 deg.

Issue #6300 row 4: drained, B = 5 m, L = 10 m, D = 0.5 m, gamma' = 8 kN/m3,
c' = 20 kPa, V = 1000 kN, H = 0, M = 0, interface angle = phi'.
Hand-worked published values (Brinch Hansen 1970 factors), k = 0.1, B'/L' = 0.5:
    phi = 0:       q = 20 x 5.141593 x 1.1 x 1.04 + 4 = 121.6396 kPa; V_ult = 6081.98 kN
    phi = 0.1 deg: Nc = 5.164731, Nq = 1.009014, Ngamma = 2.360e-5,
                   sc = 1.097683, sq = 1.000873, dq = 1.000348, dc = 1.04,
                   q = 20 x 5.164731 x 1.097683 x 1.04 + 4 x 1.009014 x 1.000873
                       x 1.000348 + 0.5 x 8 x 5 x 2.360e-5 x 0.8
                     = 117.92014 + 4.04098 + 0.00038 = 121.9615 kPa
                   V_ult = 6098.075 kN (as in the issue comment)
"""

import math

import numpy as np
import pytest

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
    """Row 4 of the issue: the module rises by 0.26 % (6081.98 to 6098.075 kN)."""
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
