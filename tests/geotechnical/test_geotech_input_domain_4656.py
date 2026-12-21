"""Input-domain refusals from the #4655 verification follow-ups (issue #4656).

Each test feeds an input that previously produced a ZeroDivisionError or a
negative capacity and asserts a ValueError naming the input. The numbers are
synthetic test inputs, not calibrated soil or caisson properties.
"""

import math

import pytest

from digitalmodel.geotechnical.anchors import suction_anchor_capacity
from digitalmodel.geotechnical.mudmat import mudmat_bearing_capacity


def _drained(**overrides):
    inputs = dict(
        width_b_m=3.0,
        length_l_m=4.0,
        embedment_depth_m=0.0,
        condition="drained",
        submerged_unit_weight_kn_m3=8.0,
        vertical_load_kn=800.0,
        friction_angle_deg=0.0,
        effective_cohesion_kpa=0.0,
        interface_friction_angle_deg=20.0,
        horizontal_load_kn=50.0,
    )
    return mudmat_bearing_capacity(**(inputs | overrides))


def test_drained_zero_strength_with_horizontal_load_is_refused():
    # Before #4656: H = 50 kN < V*tan(20 deg) = 291 kN passed the sliding check
    # and the inclination factor divided by A' * c' = 0.
    with pytest.raises(ValueError, match="no soil shear strength"):
        _drained()


def test_drained_zero_strength_without_horizontal_load_is_unchanged():
    # With no horizontal load only the overburden term remains; no division by zero.
    result = _drained(horizontal_load_kn=0.0, embedment_depth_m=1.0)
    assert result.inclination_factors == {"ic": 1.0, "iq": 1.0, "igamma": 1.0}
    assert result.q_ult_kpa == pytest.approx(8.0 * 1.0 * 1.0 * 1.0, rel=1e-12)


def test_drained_phi_zero_with_cohesion_still_evaluates():
    result = _drained(effective_cohesion_kpa=10.0)
    assert math.isfinite(result.vertical_capacity_kn)
    assert 0.0 < result.inclination_factors["ic"] < 1.0


_SUCTION = dict(diameter_m=5.0, length_m=15.0, su_kpa=20.0)


@pytest.mark.parametrize("name", [
    "diameter_m", "length_m", "su_kpa", "alpha", "nc", "wall_thickness_m",
])
@pytest.mark.parametrize("value", [0.0, -1.0, math.nan, math.inf, -math.inf])
def test_suction_anchor_rejects_nonpositive_or_nonfinite(name, value):
    with pytest.raises(ValueError, match=f"{name} must be finite and positive"):
        suction_anchor_capacity(**(_SUCTION | {name: value}))


def test_negative_alpha_no_longer_returns_negative_capacity():
    # Before #4656, alpha = -1 returned a negative total capacity.
    with pytest.raises(ValueError, match="alpha"):
        suction_anchor_capacity(**_SUCTION, alpha=-1.0)


def test_valid_suction_inputs_are_unchanged():
    # Hand calculation in kN with the defaults alpha=0.65, Nc=9, t=0.04 m.
    d, di, length, su = 5.0, 5.0 - 2 * 0.04, 15.0, 20.0
    plug = 0.65 * su * math.pi * d * length + 9 * su * math.pi / 4 * d**2
    wall = (0.65 * su * math.pi * (d + di) * length
            + 9 * su * math.pi / 4 * (d**2 - di**2))
    result = suction_anchor_capacity(**_SUCTION)
    assert wall < plug
    assert result.governing_mechanism == "wall_pullout"
    assert result.total_capacity_kn == pytest.approx(wall, rel=1e-12)
