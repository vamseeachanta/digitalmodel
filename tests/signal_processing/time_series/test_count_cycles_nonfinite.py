"""TimeSeriesComponents.count_cycles refuses non-finite samples (#5966).

A NaN or infinite sample used to give incorrect ranges without a warning.
With rainflow 3.2.0, [0, 5, NaN, -3, 2] gave one half cycle of range
|2 - 0| = 2.0 from index 0 to index 4 (it spans the NaN at index 2), against
a finite-sample span of 5 - (-3) = 8.0; [0, 5, inf, -3, 2] gave half cycles
of ranges inf, inf and 5. ``fatigue.rainflow_count`` already refuses NaN and
infinity with a ValueError.
"""
from collections import deque
from decimal import Decimal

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


# --- Round 2 of the second reader's review ---------------------------------

INT64_MAX = 2**63 - 1  # 9223372036854775807; INT64_MAX + 1 needs uint64 or float


@pytest.mark.parametrize(
    "make",
    [list, tuple, iter, lambda xs: (x for x in xs), deque],
    ids=["list", "tuple", "iterator", "generator", "deque"],
)
def test_integer_list_across_int64_boundary_is_counted_exactly(tsc, make):
    # np.asarray([INT64_MAX, INT64_MAX + 1, INT64_MAX]) infers float64 and
    # rounds all three to 2**63, leaving one half cycle of range 0 from 0 to 2.
    # Exact: |(2**63) - (2**63 - 1)| = 1 twice, two half cycles of range 1.
    # Means are (2**64 - 1) / 2 = 2**63 - 0.5, which rainflow returns as float.
    df, _ = tsc.count_cycles(make([INT64_MAX, INT64_MAX + 1, INT64_MAX]))
    assert df["range"].tolist() == [1, 1]
    assert df["count"].tolist() == [0.5, 0.5]
    assert df["i_start"].tolist() == [0, 1]
    assert df["i_end"].tolist() == [1, 2]


def test_numpy_integer_scalars_in_a_list_are_counted_exactly(tsc):
    # A list of np.int64 / np.uint64 scalars that together span the int64
    # boundary also infers float64 in np.asarray.
    history = [np.int64(INT64_MAX), np.uint64(INT64_MAX + 1), np.int64(INT64_MAX)]
    df, _ = tsc.count_cycles(history)
    assert df["range"].tolist() == [1, 1]


def test_float16_small_peak_keeps_both_reversals(tsc):
    # Differences are +2**-13 and -2**-13. Their product -2**-26 is below the
    # smallest float16 subnormal (2**-24) and rounds to -0.0 in float16, so the
    # peak was lost. In float64 it is exact: two half cycles of 2**-13
    # (0.0001220703125), mean 2**-14 (0.00006103515625).
    df, _ = tsc.count_cycles(np.array([0, 2**-13, 0], dtype=np.float16))
    assert df["range"].tolist() == [2**-13, 2**-13]
    assert df["mean"].tolist() == [2**-14, 2**-14]
    assert df["count"].tolist() == [0.5, 0.5]
    assert df["i_start"].tolist() == [0, 1]
    assert df["i_end"].tolist() == [1, 2]


def test_float16_mean_does_not_overflow(tsc):
    # 32768 + 32800 = 65568 > 65504 (float16 maximum), so the float16 sum is
    # inf. Mean (32768 + 32800) / 2 = 32784; range 32800 - 32768 = 32.
    df, _ = tsc.count_cycles(np.array([32768, 32800, 32768], dtype=np.float16))
    assert df["range"].tolist() == [32.0, 32.0]
    assert df["mean"].tolist() == [32784.0, 32784.0]
    assert df["count"].tolist() == [0.5, 0.5]


def test_float32_range_is_computed_in_float64(tsc):
    # 2**24 - (-1) = 16777217 is not a float32 (spacing 2 above 2**24), so
    # float32 arithmetic gave 16777216. Mean (2**24 - 1) / 2 = 8388607.5.
    df, _ = tsc.count_cycles(np.array([2**24, -1, 2**24], dtype=np.float32))
    assert df["range"].tolist() == [16777217.0, 16777217.0]
    assert df["mean"].tolist() == [8388607.5, 8388607.5]
    assert df["count"].tolist() == [0.5, 0.5]


def test_narrow_float_scalars_in_object_array_are_widened(tsc):
    history = np.array(
        [np.float16(32768), np.float16(32800), np.float16(32768)], dtype=object
    )
    df, _ = tsc.count_cycles(history)
    assert df["mean"].tolist() == [32784.0, 32784.0]


@pytest.mark.parametrize(
    "history",
    [[True, False, True], np.array([True, False, True]), pd.Series([True, False, True])],
    ids=["list", "array", "series"],
)
def test_boolean_samples_are_refused(tsc, history):
    # Booleans are not stresses: main's #5957 refuses them, and that contract
    # replaced this PR's earlier count of True as 1 and False as 0.
    with pytest.raises(TypeError, match="sample 0 is not a number"):
        tsc.count_cycles(history)


def test_nested_list_raises(tsc):
    with pytest.raises(ValueError, match="1-D"):
        tsc.count_cycles([[0, 5, -3], [2, 1, 0]])


def test_float_list_nan_still_raises_at_its_position(tsc):
    with pytest.raises(ValueError, match=r"first at index 1"):
        tsc.count_cycles([0, float("nan"), 2**70])


# --- Round 3 of the second reader's review ---------------------------------


def test_integer_range_across_int64_boundary_is_counted_exactly(tsc):
    # range(INT64_MAX, INT64_MAX + 3) is monotone: one half cycle from index 0
    # to index 2 with range (INT64_MAX + 2) - INT64_MAX = 2. np.asarray infers
    # float64, where all three values round to 2**63 and the range becomes 0.
    df, _ = tsc.count_cycles(range(INT64_MAX, INT64_MAX + 3))
    assert df["range"].tolist() == [2]
    assert df["count"].tolist() == [0.5]
    assert df["i_start"].tolist() == [0]
    assert df["i_end"].tolist() == [2]


def test_array_array_of_int64_is_counted_exactly(tsc):
    import array

    history = array.array("q", [0, 5, -3, 2])
    df, _ = tsc.count_cycles(history)
    assert df["range"].tolist() == [5, 8, 5]


def test_dataframe_input_still_raises_as_two_dimensional(tsc):
    with pytest.raises(ValueError, match="1-D"):
        tsc.count_cycles(pd.DataFrame({"a": [0, 1], "b": [1, 0]}))


@pytest.mark.parametrize(
    "history",
    [
        b"nan",  # iterated as byte ints [110, 97, 110]: two ranges of 13
        b"0532",  # [48, 53, 51, 50]: ranges 5 and 3
        bytearray(b"0532"),
        "",  # an empty list would pass the integer check vacuously
        "0532",
    ],
    ids=["bytes-nan", "bytes-digits", "bytearray", "empty-str", "str"],
)
def test_text_and_bytes_input_raises(tsc, history):
    with pytest.raises(ValueError, match="text or bytes"):
        tsc.count_cycles(history)


@pytest.mark.parametrize(
    "history",
    [
        {0: 100, 1: 200, 2: 100},  # keys [0, 1, 2] would give one range of 2
        {0.0: 100, 1.0: 200, 2.0: 100},
        {0, 5, -3, 2},  # hash order: cycles would depend on it
        frozenset({0, 5, -3, 2}),
    ],
    ids=["dict-int-keys", "dict-float-keys", "set", "frozenset"],
)
def test_mapping_and_set_input_raises(tsc, history):
    with pytest.raises(ValueError, match="ordered sequence"):
        tsc.count_cycles(history)


@pytest.mark.parametrize("value", [None, np.nan, False, 0, -1, 10**400, 1j])
def test_scalar_is_not_a_history(tsc, value):
    with pytest.raises(ValueError, match="time_series"):
        tsc.count_cycles(value)


def test_masked_sample_is_missing_even_with_finite_backing_data(tsc):
    history = np.ma.array([0, 6, 0], mask=[False, True, False])
    with pytest.raises(ValueError, match="first at index 1"):
        tsc.count_cycles(history)


@pytest.mark.parametrize(
    "history",
    [
        np.array([1, 2, 1], dtype="timedelta64[ns]"),
        [np.timedelta64(1, "s")],
        np.array([np.timedelta64("NaT")]),
        pd.Series([bytearray(b"5")], dtype=object),
    ],
)
def test_non_numeric_samples_are_not_counts(tsc, history):
    with pytest.raises(ValueError, match="time_series"):
        tsc.count_cycles(history)


def test_decimal_history_still_counts(tsc):
    # Hand count: the two steps from 0 to 1/4 and back have midpoint 1/8.
    df, _ = tsc.count_cycles([Decimal(0), Decimal("0.25"), Decimal(0)])
    assert df["range"].tolist() == [0.25, 0.25]
    assert df["mean"].tolist() == [0.125, 0.125]


@pytest.mark.parametrize("make", [list, lambda xs: np.array(xs, dtype=object)])
def test_float_neighbours_do_not_round_an_integer_peak(tsc, make):
    # Both endpoints are exactly 2**53. The integer peak 2**53 + 1 has no
    # exact float, so main's #5957 refuses the mixed trace instead of rounding.
    with pytest.raises(ValueError, match="sample 1 .* has no exact float"):
        tsc.count_cycles(make([float(PEAK), PEAK + 1, float(PEAK)]))


def test_float64_slope_product_underflow_is_refused(tsc):
    # The slope product -2**-1200 rounds to zero and would erase the reversal;
    # main's #5957 refuses it.
    with pytest.raises(ValueError, match="rainflow reversal underflows"):
        tsc.count_cycles([0.0, 2.0**-600, 0.0])


@pytest.mark.parametrize("peak", [1.5 * 2.0**1023, 3 * 2**1022])
def test_large_finite_mean_survives_sum_overflow(tsc, peak):
    # Base and peak are 2 and 3 times 2**1022. Their sum overflows float64,
    # but the difference is 2**1022 and the midpoint is 5 * 2**1021.
    base = peak - 2**1022
    df, _ = tsc.count_cycles([base, peak, base])
    assert df["range"].tolist() == [2**1022] * 2
    assert df["mean"].tolist() == [5 * 2**1021] * 2


@pytest.mark.parametrize(
    "history",
    [[-2.0**1023, 2.0**1023, -2.0**1023], [10**400, 10**400 + 1, 10**400]],
)
def test_unrepresentable_float_result_raises(tsc, history):
    with pytest.raises(ValueError, match="time_series"):
        tsc.count_cycles(history)

def test_fractional_range_does_not_round_integer_range_in_output(tsc):
    # The two outer steps span the integer peak. The inner full cycle spans 0.5.
    # 2**53 + 2 has an exact float, so main's #5957 lets it mix with floats.
    peak = PEAK + 2
    df, data = tsc.count_cycles([0.0, peak, 0.0, 0.5, 0.0])
    assert df["range"].tolist() == [peak, 0.5, peak]
    assert list(data["range"].values()) == [peak, 0.5, peak]
    # 2**53 + 1 has none, and is refused rather than rounded.
    with pytest.raises(ValueError, match="has no exact float"):
        tsc.count_cycles([0.0, PEAK + 1, 0.0, 0.5, 0.0])


def test_integer_range_can_exceed_float_maximum(tsc):
    # The endpoints differ by 2**1024, with an exactly representable mean of 0.
    peak = 2**1023
    df, _ = tsc.count_cycles([-peak, peak, -peak])
    assert df["range"].tolist() == [2**1024] * 2
    assert df["mean"].tolist() == [0.0, 0.0]


@pytest.mark.skipif(
    np.finfo(np.longdouble).maxexp <= 1024, reason="no wider exponent range"
)
@pytest.mark.parametrize("exponent", [-1200, 1200])
def test_wide_float_survives_table_construction(tsc, exponent):
    # Both the peak and its midpoint lie outside the float64 exponent range.
    peak = np.ldexp(np.longdouble(1), exponent)
    df, data = tsc.count_cycles(np.array([0, peak, 0]))
    assert df["range"].tolist() == [peak, peak]
    assert list(data["mean"].values()) == [peak / 2, peak / 2]


def test_nonzero_decimal_range_cannot_silently_become_zero(tsc):
    with pytest.raises(ValueError, match="time_series"):
        tsc.count_cycles([0, Decimal("1e-500"), 0])

@pytest.mark.skipif(
    np.finfo(np.longdouble).maxexp <= 1024, reason="no wider exponent range"
)
def test_wide_float_reversal_at_exponent_limits(tsc):
    # For a triangular history both ranges equal the peak, even if squaring
    # the peak overflows when looking for a reversal.
    peak = np.finfo(np.longdouble).max
    df, _ = tsc.count_cycles(np.array([0, peak, 0]))
    assert df["range"].tolist() == [peak, peak]
    assert df["count"].tolist() == [0.5, 0.5]


@pytest.mark.skipif(
    np.finfo(np.longdouble).maxexp <= 1024, reason="no wider exponent range"
)
@pytest.mark.parametrize("limit", ["tiny", "smallest_subnormal"])
def test_wide_float_reversal_lost_to_underflow_is_refused(tsc, limit):
    # Squaring the peak underflows to zero, which would erase the reversal;
    # main's #5957 refuses it.
    peak = getattr(np.finfo(np.longdouble), limit)
    with pytest.raises(ValueError, match="rainflow reversal underflows"):
        tsc.count_cycles(np.array([0, peak, 0]))
