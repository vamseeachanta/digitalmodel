"""#5990: mudmat_bearing_capacity refuses inputs outside their physical domain.

A negative undrained shear strength, a negative effective cohesion or an
interface friction angle outside [0, 90) deg produced a negative capacity; a
friction angle near 90 deg ended in OverflowError. Each now raises ValueError.
The valid cases below pin the unchanged results at the domain edges.
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.geotechnical.mudmat import (
    bearing_capacity_factors,
    mudmat_bearing_capacity,
)

UNDRAINED = dict(
    width_b_m=5.0,
    length_l_m=10.0,
    embedment_depth_m=0.0,
    condition="undrained",
    submerged_unit_weight_kn_m3=7.0,
    vertical_load_kn=500.0,
)
DRAINED = dict(
    width_b_m=4.0,
    length_l_m=4.0,
    embedment_depth_m=0.0,
    condition="drained",
    friction_angle_deg=30.0,
    submerged_unit_weight_kn_m3=9.0,
    vertical_load_kn=500.0,
)


def test_negative_undrained_shear_strength_is_refused():
    with pytest.raises(ValueError, match="undrained_shear_strength_kpa"):
        mudmat_bearing_capacity(**UNDRAINED, undrained_shear_strength_kpa=-10.0)


def test_negative_effective_cohesion_is_refused():
    with pytest.raises(ValueError, match="effective_cohesion_kpa"):
        mudmat_bearing_capacity(**DRAINED, effective_cohesion_kpa=-50.0)


@pytest.mark.parametrize("delta", [-20.0, -1e-9, 90.0, 120.0])
def test_interface_friction_angle_outside_domain_is_refused(delta):
    with pytest.raises(ValueError, match="interface_friction_angle_deg"):
        mudmat_bearing_capacity(**DRAINED, interface_friction_angle_deg=delta)


@pytest.mark.parametrize("phi", [89.9, 90.0, 95.0])
def test_friction_angle_near_or_above_90_raises_value_error(phi):
    with pytest.raises(ValueError, match="friction angle"):
        mudmat_bearing_capacity(**{**DRAINED, "friction_angle_deg": phi})
    with pytest.raises(ValueError, match="friction angle"):
        bearing_capacity_factors(phi)


def test_zero_su_gives_zero_vertical_capacity():
    # Domain edge su = 0: q = su Nc sc dc ic = 0 (hand calculation).
    result = mudmat_bearing_capacity(**UNDRAINED, undrained_shear_strength_kpa=0.0)
    assert result.vertical_capacity_kn == 0.0
    assert result.sliding_capacity_kn == 0.0


def test_zero_interface_angle_gives_cohesion_only_sliding():
    # H_ult = V tan(0) + c' A' = 10 kPa x 16 m2 = 160 kN (hand calculation).
    result = mudmat_bearing_capacity(
        **DRAINED, effective_cohesion_kpa=10.0, interface_friction_angle_deg=0.0
    )
    assert result.sliding_capacity_kn == pytest.approx(160.0, rel=1e-12)


def test_interface_angle_sliding_matches_hand_calculation():
    # H_ult = V tan(delta) = 500 tan(20 deg) = 181.985 kN: the magnitude of the
    # -181.99 kN that the issue's probe reported for delta = -20 deg.
    result = mudmat_bearing_capacity(**DRAINED, interface_friction_angle_deg=20.0)
    assert result.sliding_capacity_kn == pytest.approx(
        500.0 * math.tan(math.radians(20.0)), rel=1e-12
    )
    assert result.sliding_capacity_kn == pytest.approx(181.985, abs=1e-3)


def test_factors_at_30_deg_unchanged():
    # Nq(30) = 18.401, Nc(30) = 30.140 (Brinch Hansen; Vesic 1973 Table 1).
    nc, nq, _ = bearing_capacity_factors(30.0)
    assert nq == pytest.approx(18.401, abs=1e-3)
    assert nc == pytest.approx(30.140, abs=1e-3)
