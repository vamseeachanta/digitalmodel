"""find_zero_crossings counts each passage through zero once (issue #6006).

A sample lying exactly on zero must not split one crossing into two.
Zero up-crossing convention: IAHR List of Sea State Parameters (1989);
DNV-RP-C205 (2021) Sec. 3.3.
"""
import numpy as np
import pytest

from digitalmodel.signal_processing.signal_analysis.core.timeseries import (
    TimeSeriesProcessor,
)

ZERO_SAMPLES = [-1, 0, 1, 0, -1, 0, 1]


def _zc(signal, direction="both"):
    return TimeSeriesProcessor().find_zero_crossings(signal, direction=direction)


def test_zero_samples_up_crossings_counted_once():
    assert len(_zc(ZERO_SAMPLES, "positive")) == 2


def test_zero_samples_all_crossings_counted_once():
    assert len(_zc(ZERO_SAMPLES, "both")) == 3


def test_zero_samples_down_crossings_counted_once():
    assert len(_zc(ZERO_SAMPLES, "negative")) == 1


def test_zero_sample_index_is_interpolation_ready():
    # index i means the crossing lies between samples i and i+1
    np.testing.assert_array_equal(_zc(ZERO_SAMPLES, "positive"), [1, 5])
    np.testing.assert_array_equal(_zc(ZERO_SAMPLES, "negative"), [3])


def test_run_of_zero_samples_is_one_crossing():
    np.testing.assert_array_equal(_zc([-2.0, 0.0, 0.0, 3.0], "positive"), [2])


def test_touching_zero_is_not_a_crossing():
    assert len(_zc([1.0, 0.0, 1.0])) == 0
    assert len(_zc([0.0, 1.0, 2.0])) == 0
    assert len(_zc([-1.0, -2.0, 0.0])) == 0


def test_sine_without_zero_samples_unchanged():
    # control case: five full periods, phase-shifted so no sample is zero
    t = np.linspace(0, 5, 1001)
    signal = np.sin(2 * np.pi * t - 0.1)
    assert len(_zc(signal, "positive")) == 5
    assert len(_zc([1.0, -1.0, 1.0], "both")) == 2
    np.testing.assert_array_equal(_zc([1.0, -1.0, 1.0], "positive"), [1])


def test_int32_input():
    signal = np.array(ZERO_SAMPLES, dtype=np.int32)
    np.testing.assert_array_equal(_zc(signal, "positive"), [1, 5])


def test_nan_samples_skipped():
    np.testing.assert_array_equal(_zc([-1.0, np.nan, 1.0], "positive"), [1])


@pytest.mark.parametrize("signal", [[], [np.nan, np.nan, np.nan], [0, 0, 0]])
def test_no_crossings_in_empty_missing_or_flat_signal(signal):
    assert len(_zc(signal)) == 0


def test_unknown_direction_still_raises():
    with pytest.raises(ValueError):
        _zc([1.0, -1.0], "sideways")
