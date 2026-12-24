"""Issue #6300: drained capacity at phi' = 0 against phi' = 0.1 deg.

The published Brinch Hansen (1970) method gives one set of factors for phi = 0
(s'c = 0.2 B'/L', d'c = 0.4 k, i'c = 0.5 - 0.5 sqrt(1 - H/(A' c)), used additively)
and another for phi > 0 (sc = 1 + (Nq/Nc) B'/L', dc = 1 + 0.4 k,
ic = iq - (1 - iq)/(Nq - 1), iq = (1 - 0.5 H/(V + A' c cot phi))**5). The phi > 0
forms do not tend to the phi = 0 forms: ic tends to 1 - 2.5 m/(2 + pi), with
m = H/(A' c). So the published method itself gives a lower capacity at
phi = 0.1 deg than at phi = 0 under an inclined load. These tests pin that the
module follows the published method on both sides of phi = 0.

Case (issue #6300 row 2): drained, B = 5 m, L = 10 m, D = 0.5 m, gamma' = 8 kN/m3,
c' = 1 kPa, V = 100 kN, H = 5 kN, M = 0, interface angle = phi'.
Hand-worked published values (Brinch Hansen 1970 factors):
    phi = 0:       B'/L' = 0.5, k = 0.1, m = 0.1
                   q = 5.141593 (1 + 0.1 + 0.04 - 0.025658) + 4 = 9.729491 kPa
                   V_ult = 486.475 kN (additive form)
    phi = 0.1 deg: Nq = 1.009014, Nc = 5.164731, iq = 0.999565, ic = 0.951337,
                   sc = 1.097683, dc = 1.04, q = 9.648693 kPa, V_ult = 482.435 kN
"""

import math

import pytest

from digitalmodel.geotechnical.mudmat import mudmat_bearing_capacity

PUBLISHED_PHI_0_KN = 486.475
PUBLISHED_PHI_0P1_KN = 482.435


def _drained(phi_deg):
    return mudmat_bearing_capacity(
        width_b_m=5.0, length_l_m=10.0, embedment_depth_m=0.5,
        condition="drained", submerged_unit_weight_kn_m3=8.0,
        vertical_load_kn=100.0, friction_angle_deg=phi_deg,
        effective_cohesion_kpa=1.0, interface_friction_angle_deg=phi_deg,
        horizontal_load_kn=5.0)


def test_phi_zero_uses_published_phi_zero_forms():
    result = _drained(0.0)
    assert result.shape_factors["sc"] == pytest.approx(1.1, rel=1e-12)
    assert result.depth_factors["dc"] == pytest.approx(1.04, rel=1e-12)
    assert result.inclination_factors["ic"] == pytest.approx(
        0.5 + 0.5 * math.sqrt(0.9), rel=1e-12)
    # The module applies 1 - i'c as a product (docstring), 0.02 % off the additive form.
    assert result.vertical_capacity_kn == pytest.approx(486.553, abs=0.001)
    assert result.vertical_capacity_kn == pytest.approx(PUBLISHED_PHI_0_KN, rel=2e-4)


def test_phi_0p1_uses_published_drained_inclination():
    result = _drained(0.1)
    assert result.Nc == pytest.approx(5.164731, rel=1e-6)
    assert result.Nq == pytest.approx(1.009014, rel=1e-6)
    assert result.inclination_factors["iq"] == pytest.approx(0.999565, rel=1e-6)
    assert result.inclination_factors["ic"] == pytest.approx(0.951337, rel=1e-6)
    assert result.shape_factors["sc"] == pytest.approx(1.097683, rel=1e-6)
    assert result.depth_factors["dc"] == pytest.approx(1.04, rel=1e-12)
    assert result.vertical_capacity_kn == pytest.approx(PUBLISHED_PHI_0P1_KN, abs=0.001)


def test_drop_from_phi_zero_matches_published_method():
    """The published method falls by 0.830 %; the module falls by 0.846 %.

    The module applies 1 - i'c as a product at phi = 0 (0.02 % above the additive form).
    """
    published_step = PUBLISHED_PHI_0P1_KN / PUBLISHED_PHI_0_KN - 1.0
    module_step = _drained(0.1).vertical_capacity_kn / _drained(0.0).vertical_capacity_kn - 1.0
    assert published_step == pytest.approx(-0.00830, abs=1e-5)
    assert module_step == pytest.approx(-0.00846, abs=1e-5)
    assert module_step < 0.0 and published_step < 0.0
