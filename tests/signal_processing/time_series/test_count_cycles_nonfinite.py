"""TimeSeriesComponents.count_cycles refuses non-finite samples (#5966).

A NaN sample used to drop every range that crossed it without a warning:
[0, 5, NaN, -3, 2] gave one half cycle of 2.0 against a finite-sample span
of 8.0. ``fatigue.rainflow_count`` already refuses NaN with a ValueError.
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
    # ASTM E1049-85 Sec. 5.4.4 hand count of [0, 5, -3, 2]: half cycles 5, 8, 5.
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
