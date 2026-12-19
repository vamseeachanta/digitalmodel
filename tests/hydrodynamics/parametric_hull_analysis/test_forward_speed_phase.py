"""Forward-speed remap: phase wrap, missing phase and invalid input (#4979 HL-02)."""

import numpy as np
import pytest

from digitalmodel.hydrodynamics.capytaine.models import RAOResult
from digitalmodel.hydrodynamics.parametric_hull_analysis.forward_speed import (
    correct_rao_for_speed,
    wave_number,
)

OMEGA = np.linspace(0.3, 1.5, 21)


def _rao(phase, amplitude=None):
    shape = (OMEGA.size, 1, 6)
    if amplitude is None:
        amplitude = np.ones(shape)
    if phase is not None:
        phase = np.broadcast_to(np.reshape(phase, (-1, 1, 1)), shape)
    return RAOResult(
        rao=None, rao_amplitude=amplitude, rao_phase=phase, omegas=OMEGA,
        periods=2 * np.pi / OMEGA, headings=np.array([np.pi]),
    )


def test_phase_across_180_degrees_is_not_averaged_to_zero():
    """Phases alternate between 170 and -170 deg, 20 deg apart through 180.

    The unit phasors add to 2 cos(10 deg) at 180 deg, so every interpolated
    phase lies within 10 deg of 180. Interpolating the angle gave 0 at midspan.
    """
    phase = np.where(np.arange(OMEGA.size) % 2 == 0, 170.0, -170.0)
    result = correct_rao_for_speed(_rao(phase), 5.0)
    heave = result.rao_phase[result.encounter_valid_mask[:, 0], 0, 2]
    assert heave.size > 10
    assert np.all(np.abs(heave) >= 170.0 - 1e-9)


def test_phase_at_zero_speed_is_returned_unchanged():
    phase = np.linspace(-175.0, 175.0, OMEGA.size)
    result = correct_rao_for_speed(_rao(phase), 0.0)
    np.testing.assert_allclose(result.rao_phase[:, 0, 2], phase, atol=1e-9)


def test_head_sea_frequency_follows_the_hand_value():
    """Deep water head seas: w_e = w + w^2 U / g; at w = 1.5, U = 5 that is 2.6468."""
    result = correct_rao_for_speed(_rao(np.zeros(OMEGA.size)), 5.0)
    assert result.omegas[-1] == pytest.approx(1.5 + 1.5**2 * 5.0 / 9.81)


def test_missing_phase_stays_missing():
    assert correct_rao_for_speed(_rao(None), 5.0).rao_phase is None


@pytest.mark.parametrize("speed", [np.nan, np.inf])
def test_nonfinite_speed_is_refused(speed):
    with pytest.raises(ValueError, match="forward_speed"):
        correct_rao_for_speed(_rao(np.zeros(OMEGA.size)), speed)


@pytest.mark.parametrize("depth", [0.0, -5.0, np.nan])
def test_invalid_depth_is_refused(depth):
    with pytest.raises(ValueError, match="water_depth"):
        wave_number(np.array([1.0]), depth)
    with pytest.raises(ValueError, match="water_depth"):
        correct_rao_for_speed(_rao(np.zeros(OMEGA.size)), 5.0, water_depth=depth)


def test_deep_and_shallow_wave_numbers():
    assert wave_number(np.array([1.0]))[0] == pytest.approx(1 / 9.81)
    # Finite depth satisfies w^2 = g k tanh(k h).
    k = wave_number(np.array([1.0]), 5.0)[0]
    assert 9.81 * k * np.tanh(5.0 * k) == pytest.approx(1.0)
