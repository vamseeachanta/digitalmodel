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


def test_sign_change_across_nan_gap_is_not_located():
    # [-1, nan, 3]: the true root (0.5 by interpolating the valid samples)
    # is outside any interval [i, i+1] with two usable samples, so no
    # crossing is reported (second reader, after-merge read of #6094).
    assert len(_zc([-1.0, np.nan, 3.0], "both")) == 0
    assert len(_zc([1.0, np.nan, -3.0], "both")) == 0


@pytest.mark.parametrize(
    "signal, direction",
    [
        ([-1.0, 0.0, np.nan, 1.0], "positive"),
        ([1.0, 0.0, np.nan, -1.0], "negative"),
        ([-1.0, np.nan, 0.0, 1.0], "positive"),
        ([1.0, np.nan, 0.0, -1.0], "negative"),
    ],
)
def test_zero_then_gap_is_not_located(signal, direction):
    # A zero sample next to a gap: the sign on the far side of the gap is
    # unknown, so neither the up nor the down crossing can be located.
    assert len(_zc(signal, direction)) == 0
    assert len(_zc(signal, "both")) == 0


@pytest.mark.parametrize(
    "signal, up, down",
    [
        # zeros and NaNs mixed, crossings on both sides of the gap
        ([-1.0, 0.0, 1.0, np.nan, 1.0, 0.0, -1.0], [1], [5]),
        ([1.0, 0.0, -1.0, np.nan, -1.0, 0.0, 1.0], [5], [1]),
        ([-2.0, 0.0, 0.0, 3.0, np.nan, np.nan, 3.0, -1.0], [2], [6]),
        ([-1.0, np.inf, 1.0, -1.0], [], [2]),
    ],
)
def test_crossings_either_side_of_gap_are_kept(signal, up, down):
    np.testing.assert_array_equal(_zc(signal, "positive"), up)
    np.testing.assert_array_equal(_zc(signal, "negative"), down)
    np.testing.assert_array_equal(_zc(signal, "both"), sorted(up + down))


@pytest.mark.parametrize(
    "signal",
    [
        [-1.0, 0.0, np.nan, 1.0],
        [-1.0, np.nan, 3.0],
        [-1.0, 0.0, 1.0, np.nan, 1.0, 0.0, -1.0],
        [-2.0, 0.0, 0.0, 3.0, np.nan, np.nan, 3.0, -1.0],
        [0.5, np.nan, -0.5, 0.0, np.nan, 2.0, -1.0, 0.0, 0.0, 4.0],
    ],
)
def test_reported_interval_holds_two_samples_and_the_root(signal):
    # Index i promises a crossing between samples i and i+1: both must be
    # observed and the linearly interpolated root must lie in [i, i+1].
    x = np.asarray(signal)
    for i in _zc(signal, "both"):
        a, b = x[i], x[i + 1]
        assert np.isfinite(a) and np.isfinite(b)
        assert a * b <= 0 and a != b
        root = i + a / (a - b)
        assert i <= root <= i + 1


def test_numpy_integer_types():
    for dtype in (np.int8, np.int16, np.int64, np.uint8):
        signal = np.array([0, 1, 0, 2], dtype=dtype)
        assert len(_zc(signal)) == 0
    signal = np.array(ZERO_SAMPLES, dtype=np.int64)
    np.testing.assert_array_equal(_zc(signal, "negative"), [3])
    assert _zc(signal).dtype.kind == "i"


def test_fully_missing_pandas_column():
    pd = pytest.importorskip("pandas")
    assert len(_zc(pd.Series([np.nan] * 4))) == 0
    assert len(_zc(pd.Series([pd.NA] * 4, dtype="Int64"))) == 0
    assert len(_zc(pd.Series([-1, pd.NA, 1], dtype="Int64"))) == 0


@pytest.mark.parametrize("signal", [[], [np.nan, np.nan, np.nan], [0, 0, 0]])
def test_no_crossings_in_empty_missing_or_flat_signal(signal):
    assert len(_zc(signal)) == 0


def test_unknown_direction_still_raises():
    with pytest.raises(ValueError):
        _zc([1.0, -1.0], "sideways")
