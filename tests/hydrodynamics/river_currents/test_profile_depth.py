"""The profile depth is checked through wrappers, or said to be unchecked (#4979 PS-16)."""

import warnings
from functools import partial

import pytest

from digitalmodel.hydrodynamics.models import VesselProperties
from digitalmodel.hydrodynamics.river_currents.bank_effects import corrected_profile
from digitalmodel.hydrodynamics.river_currents.profiles import power_law_profile
from digitalmodel.hydrodynamics.river_currents.vessel_forces import current_load

BARGE = VesselProperties("generic", 60.0, 15.0, 3.0, 2000.0)
DEEP = partial(power_law_profile, total_depth=10.0, surface_velocity=2.0)


def test_corrected_profile_keeps_the_declared_depth():
    with pytest.raises(ValueError, match="differs from water_depth"):
        current_load(BARGE, corrected_profile(DEEP, 1.1), 5.0, direction_deg=90)


def test_unknown_profile_depth_warns():
    with pytest.warns(UserWarning, match="does not declare its flow depth"):
        unchecked = current_load(BARGE, lambda z: DEEP(z), 5.0, direction_deg=90)
    matched = current_load(
        BARGE, partial(power_law_profile, total_depth=5.0, surface_velocity=2.0), 5.0,
        direction_deg=90,
    )
    # The profile of the deeper section understates the load.
    assert unchecked["Fy_sway_N"] < 0.85 * matched["Fy_sway_N"]


def test_stated_profile_depth_is_silent_and_checked():
    """Uniform 2 m/s: the load is the 1 m/s load times 2^2 and the slot factor.

    Slot factor (H / (H - T))^2 = (5 / 2)^2 = 6.25, so doubling the speed gives
    four times the 1 m/s load.
    """
    with warnings.catch_warnings():
        warnings.simplefilter("error")
        double = current_load(BARGE, lambda z: 2.0, 5.0, direction_deg=90, profile_depth=5.0)
        single = current_load(BARGE, lambda z: 1.0, 5.0, direction_deg=90, profile_depth=5.0)
    assert double["Fy_sway_N"] == pytest.approx(4 * single["Fy_sway_N"])
    with pytest.raises(ValueError, match="differs from water_depth"):
        current_load(BARGE, lambda z: 2.0, 5.0, profile_depth=6.0)
