"""Brinch Hansen depth parameter k above D/B = 1 (issues #6027, #5989).

Brinch Hansen (1970), DGI Bulletin 28: k = D/B for D/B <= 1 and
k = arctan(D/B) (radians) for D/B > 1. Values only; hand calculations below.
"""

import math

import numpy as np
import pytest

from digitalmodel.geotechnical.mudmat import mudmat_bearing_capacity


def _undrained(depth, su=15.0, gamma=6.0, vertical=300.0):
    return mudmat_bearing_capacity(
        width_b_m=2.0, length_l_m=4.0, embedment_depth_m=depth,
        condition="undrained", submerged_unit_weight_kn_m3=gamma,
        vertical_load_kn=vertical, undrained_shear_strength_kpa=su,
    )


def test_undrained_d_over_b_2_uses_arctan():
    """#6027: dc = 1 + 0.4 atan(2) = 1.442859; q_ult = 146.407 kPa."""
    r = _undrained(4.0)
    assert r.depth_factors["dc"] == pytest.approx(1.0 + 0.4 * math.atan(2.0), rel=1e-12)
    assert r.q_ult_kpa == pytest.approx(146.407, abs=1e-3)


def test_undrained_d_over_b_2_issue_5989_case():
    """#5989: su = 20 kPa, gamma' = 7 kN/m3: V_ult = 1529.673 kN."""
    r = _undrained(4.0, su=20.0, gamma=7.0, vertical=50.0)
    assert r.vertical_capacity_kn == pytest.approx(1529.673, abs=1e-3)


def test_drained_d_over_b_1p2_non_conservative_band():
    """#6027: k = atan(1.2) = 0.876058 < 1; q_ult = 1403.11 kPa (was 1437.91)."""
    r = mudmat_bearing_capacity(
        width_b_m=2.5, length_l_m=2.5, embedment_depth_m=3.0,
        condition="drained", submerged_unit_weight_kn_m3=9.0,
        vertical_load_kn=800.0, friction_angle_deg=32.0,
        effective_cohesion_kpa=0.0,
    )
    phi = math.radians(32.0)
    dq = 1.0 + 2.0 * math.tan(phi) * (1.0 - math.sin(phi)) ** 2 * math.atan(1.2)
    assert r.depth_factors["dq"] == pytest.approx(dq, rel=1e-12)
    assert r.q_ult_kpa == pytest.approx(1403.11, abs=0.01)


@pytest.mark.parametrize("depth, dc", [(0.5, 1.1), (2.0, 1.4)])
def test_d_over_b_at_or_below_one_unchanged(depth, dc):
    """Control: k = D/B up to D/B = 1, continuous at 1 (atan(1) < 1 is not used)."""
    assert _undrained(depth).depth_factors["dc"] == pytest.approx(dc, rel=1e-12)


def test_k_switches_to_arctan_just_above_one():
    below = _undrained(2.0).depth_factors["dc"]
    above = _undrained(2.0 * (1 + 1e-9)).depth_factors["dc"]
    # k jumps from 1 to atan(1) = pi/4 at D/B = 1 in Brinch Hansen's rule.
    assert above == pytest.approx(1.0 + 0.4 * math.atan(1.0 + 1e-9), rel=1e-9)
    assert below == pytest.approx(1.4)


def test_numpy_int32_depth_matches_float():
    r_np = _undrained(np.int32(4))
    assert r_np.depth_factors["dc"] == pytest.approx(_undrained(4.0).depth_factors["dc"])


def test_nan_depth_refused():
    with pytest.raises(ValueError):
        _undrained(float("nan"))
