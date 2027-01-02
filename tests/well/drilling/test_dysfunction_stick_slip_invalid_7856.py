# ABOUTME: Review of dysfunction_detector stick-slip for the drilling module report (#7856).
# ABOUTME: Invalid torque windows are named in the warning; stick-slip settings are validated.
import math

import pandas as pd
import pytest

from digitalmodel.well.drilling.dysfunction_detector import DysfunctionDetector, DysfunctionType


def _stick_slip_df(n: int = 120) -> pd.DataFrame:
    # Torque 5000 +/- 2500 N.m over a 10 s period: CV about 0.35 in every 30 s window (> 0.20).
    return pd.DataFrame({
        "time_s": [float(i) for i in range(n)],
        "wob": [20.0] * n, "rpm": [100.0] * n, "rop": [50.0] * n,
        "torque": [5000.0 + 2500.0 * math.sin(2 * math.pi * i / 10.0) for i in range(n)],
        "flow_in": [600.0] * n, "flow_out": [600.0] * n,
        "pit_volume": [1000.0] * n, "string_weight": [50.0] * n,
    })


def test_invalid_torque_window_is_named_in_the_warning():
    df = _stick_slip_df()
    df.loc[35, "torque"] = math.nan  # window 2 of 4 (rows 30-59)
    with pytest.warns(RuntimeWarning, match="stick slip skips 1 of 4 torque windows"):
        events = DysfunctionDetector().detect(df)
    # windows 1, 3 and 4 exceed, but not 3 in a row: no event, and the warning says why
    assert DysfunctionType.STICK_SLIP not in [e.dysfunction_type for e in events]


def test_valid_torque_still_flags_stick_slip_without_a_warning():
    import warnings

    with warnings.catch_warnings():
        warnings.simplefilter("error")
        events = DysfunctionDetector().detect(_stick_slip_df())
    assert DysfunctionType.STICK_SLIP in [e.dysfunction_type for e in events]


@pytest.mark.parametrize("kwargs", [
    {"stick_slip_threshold": 0.0},
    {"stick_slip_threshold": float("nan")},
    {"stick_slip_window_s": 0},
    {"stick_slip_window_s": 2.5},
    {"stick_slip_window_s": True},
    {"stick_slip_consecutive_windows": 0},
])
def test_stick_slip_settings_are_refused_when_not_positive(kwargs):
    with pytest.raises((TypeError, ValueError)):
        DysfunctionDetector(**kwargs)
