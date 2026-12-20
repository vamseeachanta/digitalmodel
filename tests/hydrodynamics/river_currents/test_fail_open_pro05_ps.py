"""Fail-closed regression for river-current finding PS-16 (PRO-05, #4979)."""

from functools import partial

import pytest

from digitalmodel.hydrodynamics.models import VesselProperties
from digitalmodel.hydrodynamics.river_currents import power_law_profile
from digitalmodel.hydrodynamics.river_currents.vessel_forces import current_load


def _barge():
    return VesselProperties(
        name="b", length_overall=60, beam=15, draft=3, displacement=2000
    )


@pytest.mark.parametrize("height", [12.0, -2.0, float("nan")])
def test_ps16_power_law_height_outside_depth_raises(height):
    with pytest.raises(ValueError, match="height_above_bed"):
        power_law_profile(height, 5.0, 2.0)


def test_ps16_current_load_profile_depth_mismatch_raises():
    p5 = partial(power_law_profile, total_depth=5.0, surface_velocity=2.0)
    consistent = current_load(_barge(), p5, 5.0, direction_deg=90)
    assert consistent["Fy_sway_N"] == pytest.approx(2380312, rel=1e-3)
    with pytest.raises(ValueError):
        current_load(_barge(), p5, 10.0, direction_deg=90)


def test_ps16_current_load_explicit_profile_depth_mismatch_raises():
    p10 = partial(power_law_profile, total_depth=10.0, surface_velocity=2.0)
    with pytest.raises(ValueError, match="profile depth"):
        current_load(
            _barge(), lambda z: p10(z), 5.0, direction_deg=90, profile_depth=10.0
        )
