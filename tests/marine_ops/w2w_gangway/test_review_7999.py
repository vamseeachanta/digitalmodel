"""Code-review fixes for the W2W gangway module report (#7999)."""

import pytest

from digitalmodel.marine_ops.w2w_gangway import (
    GangwayEnvelope,
    LandingPoint,
    gangway_operability_table,
)

ENVELOPE = dict(
    nominal_length_m=20, telescope_min_m=17, telescope_max_m=22, slew_deg=5,
    inclination_deg=10, heave_comp_m=0.55, max_velocity_mps=0.46,
    max_acceleration_mps2=3,
)


@pytest.mark.parametrize("field", sorted(ENVELOPE))
def test_envelope_refuses_boolean_limits(field):
    # True was taken as 1 (1 deg slew, 1 m heave allowance) without notice.
    with pytest.raises(ValueError):
        GangwayEnvelope(**{**ENVELOPE, field: True})


@pytest.mark.parametrize("side", ["sov_xyz_m", "floater_xyz_m"])
def test_landing_point_refuses_boolean_lever_arms(side):
    arms = {"sov_xyz_m": (20, 0, 0), "floater_xyz_m": (0, 0, 0)}
    arms[side] = (True, 0, 0)
    with pytest.raises(ValueError):
        LandingPoint(**arms)


@pytest.mark.parametrize(
    "keywords",
    [
        {"gamma": True},  # was a Pierson-Moskowitz shape (gamma 1)
        {"time_step_hours": True, "hs_timeseries": [1.0], "tp_timeseries": [12.0]},
    ],
)
def test_operability_refuses_boolean_keywords(sov_spar, keywords):
    with pytest.raises(ValueError, match="boolean"):
        gangway_operability_table(*sov_spar, **keywords)
