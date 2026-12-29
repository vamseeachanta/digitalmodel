"""Input faults of IslandDetector found in the #7106 report review (F15, F16)."""

from __future__ import annotations

import math

import pytest

from digitalmodel.power.microgrid.island_detector import IslandDetector


def test_rocof_hand_case_least_squares_slope():
    # t = 0, 0.1, 0.2, 0.3 s; f = 60.00, 59.90, 59.85, 59.70 Hz.
    # mean t = 0.15, mean f = 59.8625; Sxy = -0.0475, Sxx = 0.05 -> -0.95 Hz/s.
    rocof = IslandDetector.compute_rocof([0.0, 0.1, 0.2, 0.3], [60.0, 59.9, 59.85, 59.7])
    assert rocof == pytest.approx(-0.95, rel=1e-9)


@pytest.mark.parametrize("times, frequencies", [
    ([[0, 1], [0, 1]], [60, 58, 58, 60]),
    ([0, 1, 0, 1], [[60, 58], [58, 60]]),
])
def test_detector_refuses_nested_windows(times, frequencies):
    # The two windows trip at -2 and +2 Hz/s. Flattening cancels them.
    with pytest.raises(ValueError, match="one-dimensional"):
        IslandDetector().detect(times, frequencies, 0, 0)


def test_rocof_refuses_unequal_lengths():
    # F15: zip dropped the extra time while n counted it, so the slope was wrong.
    with pytest.raises(ValueError, match="same length"):
        IslandDetector.compute_rocof([0.0, 0.5, 1.0], [60.0, 59.0])


@pytest.mark.parametrize("bad", [math.nan, math.inf, -math.inf])
def test_rocof_refuses_non_finite_samples(bad):
    # F16: a NaN frequency gave a NaN ROCOF, abs(NaN) >= limit is False: no trip.
    with pytest.raises(ValueError, match="frequencies"):
        IslandDetector.compute_rocof([0.0, 0.5, 1.0], [60.0, bad, 58.0])
    with pytest.raises(ValueError, match="timestamps"):
        IslandDetector.compute_rocof([0.0, bad, 1.0], [60.0, 59.0, 58.0])


def test_rocof_refuses_a_single_instant():
    # F16: equal timestamps returned 0.0 Hz/s, read as a steady grid.
    with pytest.raises(ValueError, match="distinct"):
        IslandDetector.compute_rocof([1.0, 1.0, 1.0], [60.0, 59.0, 58.0])


@pytest.mark.parametrize("bad", [math.nan, math.inf])
def test_vector_shift_refuses_non_finite_angle(bad):
    # F16: a NaN angle gave a NaN shift, NaN >= limit is False: no trip.
    with pytest.raises(ValueError, match="angle"):
        IslandDetector.compute_vector_shift(0.0, bad)
    with pytest.raises(ValueError, match="angle"):
        IslandDetector().detect([0.0, 1.0], [60.0, 60.0], bad, 0.0)


def test_rocof_with_a_large_time_offset_is_the_slope():
    # Codex review of #9044: with times near 1e9 s, n*sum(t^2) - (sum t)^2 cancels
    # to 0 in floating point. Centred times give the slope: (59 - 60) / 1 = -1 Hz/s.
    t0 = 1_000_000_000.0
    assert IslandDetector.compute_rocof([t0, t0 + 1.0], [60.0, 59.0]) == pytest.approx(-1.0, rel=1e-9)
    trip = IslandDetector().detect([t0, t0 + 1.0], [60.0, 60.0], 0.0, 20.0)
    assert trip.rocof_value == 0.0 and trip.vector_shift_tripped
