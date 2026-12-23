"""TimeSeriesComponents.count_cycles refuses non-finite samples (#5966).

A NaN or infinite sample used to give incorrect ranges without a warning.
With rainflow 3.2.0, [0, 5, NaN, -3, 2] gave one half cycle of range
|2 - 0| = 2.0 from index 0 to index 4 (it spans the NaN at index 2), against
a finite-sample span of 5 - (-3) = 8.0; [0, 5, inf, -3, 2] gave half cycles
of ranges inf, inf and 5. ``fatigue.rainflow_count`` already refuses NaN and
infinity with a ValueError.
"""
import numpy as np
import pandas as pd
import pytest

from digitalmodel.signal_processing.time_series.time_series_components import (
    TimeSeriesComponents,
)


@pytest.fixture
def tsc():
    # count_cycles reads no configuration, so skip the cfg-driven __init__.
    return TimeSeriesComponents.__new__(TimeSeriesComponents)


@pytest.mark.parametrize(
    "history",
    [
        [0.0, 5.0, np.nan, -3.0, 2.0],
        [0.0, 50.0, np.nan, -30.0, 20.0, -40.0, np.nan, 10.0],
        [0.0, 5.0, np.inf, -3.0, 2.0],
        [0.0, 5.0, -np.inf, -3.0, 2.0],
        [np.nan, np.nan, np.nan],
    ],
)
def test_non_finite_history_raises(tsc, history):
    with pytest.raises(ValueError, match="NaN or infinite"):
        tsc.count_cycles(np.array(history))


def test_nan_in_list_and_series_input_raises(tsc):
    with pytest.raises(ValueError, match="NaN or infinite"):
        tsc.count_cycles([0.0, 5.0, float("nan"), -3.0, 2.0])
    with pytest.raises(ValueError, match="NaN or infinite"):
        tsc.count_cycles(pd.Series([0.0, 5.0, np.nan, -3.0, 2.0]))


def test_finite_history_hand_count_unchanged(tsc):
    # Hand count of [0, 5, -3, 2] by the rainflow method: |5 - 0| = 5 and
    # |-3 - 5| = 8 >= 5, so 5 is a half cycle; |2 - (-3)| = 5 < 8 leaves 8 and
    # 5 as half cycles. Ranges 5, 8, 5, each counted 0.5 (1.5 cycles).
    df, _ = tsc.count_cycles(np.array([0.0, 5.0, -3.0, 2.0]))
    assert sorted(df["range"].tolist()) == [5.0, 5.0, 8.0]
    assert df["count"].tolist() == [0.5, 0.5, 0.5]


@pytest.mark.parametrize("dtype", [np.int32, np.int64])
def test_numpy_integer_history(tsc, dtype):
    df, _ = tsc.count_cycles(np.array([0, 5, -3, 2], dtype=dtype))
    assert sorted(df["range"].tolist()) == [5.0, 5.0, 8.0]


def test_generator_input_is_counted(tsc):
    df, _ = tsc.count_cycles(x for x in [0.0, 5.0, -3.0, 2.0])
    assert sorted(df["range"].tolist()) == [5.0, 5.0, 8.0]


# --- Follow-up to #6086 (after-merge read) ---------------------------------

PEAK = 2**53  # the first integer above which float64 cannot hold every int


@pytest.mark.parametrize(
    "history",
    [
        np.array([PEAK, PEAK + 1, PEAK], dtype=np.int64),
        [PEAK, PEAK + 1, PEAK],
        pd.Series([PEAK, PEAK + 1, PEAK], dtype="int64"),
    ],
    ids=["int64-array", "list", "series"],
)
def test_integer_peak_beyond_float_precision_is_counted_exactly(tsc, history):
    # |(2**53 + 1) - 2**53| = 1 twice: two half cycles of range 1. A float
    # cast rounds 2**53 + 1 down to 2**53 and leaves one half cycle of 0.
    df, _ = tsc.count_cycles(history)
    assert df["range"].tolist() == [1, 1]
    assert df["count"].tolist() == [0.5, 0.5]
    assert df["i_start"].tolist() == [0, 1]
    assert df["i_end"].tolist() == [1, 2]


def test_integer_peak_from_iterator_is_counted_exactly(tsc):
    df, _ = tsc.count_cycles(iter(np.array([PEAK, PEAK + 1, PEAK], dtype=np.int64)))
    assert df["range"].tolist() == [1, 1]


def test_python_int_beyond_int64_is_counted_exactly(tsc):
    big = 2**70
    df, _ = tsc.count_cycles([big, big + 1, big])
    assert df["range"].tolist() == [1, 1]


@pytest.mark.parametrize(
    "dtype", [np.int8, np.int16, np.int32, np.int64, np.uint8, np.uint16, np.uint64]
)
def test_numpy_integer_types_hand_count(tsc, dtype):
    # [3, 8, 0, 5] is [0, 5, -3, 2] shifted by 3: ranges 5, 8, 5 again.
    df, _ = tsc.count_cycles(np.array([3, 8, 0, 5], dtype=dtype))
    assert df["range"].tolist() == [5, 8, 5]
    assert df["count"].tolist() == [0.5, 0.5, 0.5]
    assert df["mean"].tolist() == [5.5, 4.0, 2.5]


def test_unsigned_differences_do_not_wrap(tsc):
    # uint8 arithmetic gives 0 - 5 = 251. Counted exactly, [5, 0, 5, 0] is
    # three half cycles of range 5.
    df, _ = tsc.count_cycles(np.array([5, 0, 5, 0], dtype=np.uint8))
    assert df["range"].tolist() == [5, 5, 5]


def test_int64_differences_do_not_overflow(tsc):
    # 2**62 - (-2**62) = 2**63, one past the int64 maximum.
    df, _ = tsc.count_cycles(np.array([-(2**62), 2**62, -(2**62)], dtype=np.int64))
    assert df["range"].tolist() == [2**63, 2**63]


@pytest.mark.parametrize("bad", [complex(5, np.nan), complex(5, np.inf)])
def test_complex_sample_with_non_finite_imaginary_part_raises(tsc, bad):
    with pytest.raises(ValueError, match="complex"):
        tsc.count_cycles(np.array([0, bad, -3, 2]))


def test_complex_sample_in_object_array_raises(tsc):
    with pytest.raises(ValueError, match="complex"):
        tsc.count_cycles(np.array([0, complex(5, 0), -3, 2], dtype=object))


@pytest.mark.parametrize(
    "column",
    [
        pd.Series([np.nan, np.nan, np.nan]),
        pd.Series([None, None, None]),
        pd.Series([pd.NA, pd.NA, pd.NA], dtype="Int64"),
        pd.Series([pd.NA, pd.NA, pd.NA], dtype="Float64"),
    ],
    ids=["float-nan", "object-none", "Int64-na", "Float64-na"],
)
def test_fully_missing_column_raises_at_index_0(tsc, column):
    frame = pd.DataFrame({"t": [0.0, 1.0, 2.0], "load": column})
    with pytest.raises(ValueError, match=r"NaN or infinite values \(first at index 0\)"):
        tsc.count_cycles(frame["load"])


def test_missing_sample_in_nullable_integer_column_raises(tsc):
    column = pd.Series([0, 5, pd.NA, -3, 2], dtype="Int64")
    with pytest.raises(ValueError, match=r"first at index 2"):
        tsc.count_cycles(column)


def test_nan_index_is_positional_for_a_relabelled_series(tsc):
    series = pd.Series([0.0, 5.0, np.nan, -3.0], index=[10, 20, 30, 40])
    with pytest.raises(ValueError, match=r"first at index 2"):
        tsc.count_cycles(series)


def test_string_samples_raise(tsc):
    with pytest.raises(ValueError, match="real numbers"):
        tsc.count_cycles(["0", "5", "-3", "2"])


def test_two_dimensional_input_raises(tsc):
    with pytest.raises(ValueError, match="1-D"):
        tsc.count_cycles(np.zeros((2, 3)))
