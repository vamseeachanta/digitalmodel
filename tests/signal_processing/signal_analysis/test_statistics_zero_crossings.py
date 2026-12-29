"""calculate_statistics zero_crossings counts zero up-crossings (issue #6007).

Up-crossing count follows the zero up-crossing convention used for sea-state
statistics (IAHR List of Sea State Parameters, 1989; DNV-RP-C205 (2021) Sec. 3.3).
"""
import numpy as np
import pytest

from digitalmodel.signal_processing.signal_analysis.core.timeseries import (
    TimeSeriesProcessor,
)


def _zc(signal):
    return TimeSeriesProcessor().calculate_statistics(signal)["zero_crossings"]


@pytest.mark.parametrize(
    "signal, expected",
    [
        ([-1, 1], 1),  # issue case: one crossing, one up-crossing
        ([1, -1], 0),  # one down-crossing only
        ([-1, 1, -1], 1),
        ([-1, 1, -1, 1], 2),  # three crossings, two up-crossings
        ([1, -1, 1, -1], 1),
        ([1, 2, 3], 0),
    ],
)
def test_up_crossing_count(signal, expected):
    assert _zc(signal) == expected


def test_zero_sample_not_double_counted():
    # -1 -> 0 -> 1 is one up-crossing, not two
    assert _zc([-1.0, 0.0, 1.0]) == 1
    # touching zero without crossing is not a crossing
    assert _zc([1.0, 0.0, 1.0]) == 0


def test_int32_input():
    assert _zc(np.array([-1, 1, -1, 1], dtype=np.int32)) == 2


def test_statistics_refuse_a_gap_between_opposite_signs():
    with pytest.raises(ValueError, match="signal"):
        _zc(np.array([-1.0, np.nan, 1.0]))


def test_sine_up_crossings_match_cycles():
    t = np.linspace(0, 10, 10001)
    signal = np.sin(2 * np.pi * 1.0 * t - 0.1)  # starts negative, 10 cycles
    assert _zc(signal) == 10


def test_returns_python_int():
    assert type(_zc([-1, 1])) is int
