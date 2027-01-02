# ABOUTME: Review of dysfunction_detector washout, bit-balling and kick settings (#7856).
# ABOUTME: A setting that would silence a detector or divide by zero is refused by name.
import math

import pandas as pd
import pytest

from digitalmodel.well.drilling.dysfunction_detector import DysfunctionDetector, DysfunctionType

NAN = float("nan")


def _kick_df(n: int = 20) -> pd.DataFrame:
    # Return flow 10 % above the pump rate from row 10 (threshold 5 %).
    return pd.DataFrame({
        "time_s": [float(i) for i in range(n)],
        "wob": [20.0] * n, "rpm": [100.0] * n, "rop": [50.0] * n,
        "torque": [5000.0] * n,
        "flow_in": [600.0] * n,
        "flow_out": [600.0] * 10 + [660.0] * (n - 10),
        "pit_volume": [1000.0] * n, "string_weight": [50.0] * n,
    })


def test_default_settings_flag_the_kick():
    events = DysfunctionDetector().detect(_kick_df())
    kick = [e for e in events if e.dysfunction_type is DysfunctionType.KICK]
    assert [e.start_time for e in kick] == [10.0]


@pytest.mark.parametrize("name, value", [
    # NaN compares False, so the kick flag could never be raised.
    ("kick_flow_diff_pct", NAN),
    ("kick_pit_gain_pct", NAN),
    # Zero or negative flags every row as a kick.
    ("kick_flow_diff_pct", 0.0),
    ("kick_pit_gain_pct", -0.05),
    # A ratio of 1 divides the confidence by zero; below 1 flags no increase.
    ("washout_rop_ratio", 1.0),
    ("washout_rop_ratio", NAN),
    ("bit_balling_mse_ratio", 1.0),
    ("bit_balling_mse_ratio", NAN),
    # A negative or NaN tolerance never matches, so washout and bit balling go silent.
    ("washout_param_tol", -0.05),
    ("washout_param_tol", NAN),
    # A zero or NaN bit diameter leaves no MSE, so bit balling goes silent.
    ("bit_dia_in", 0.0),
    ("bit_dia_in", NAN),
    # The baseline is a row count.
    ("bit_balling_baseline_s", 0),
    ("bit_balling_baseline_s", 2.5),
    ("bit_balling_baseline_s", True),
])
def test_setting_is_refused_by_name(name, value):
    with pytest.raises((TypeError, ValueError), match=name):
        DysfunctionDetector(**{name: value})


def test_ratio_just_above_one_still_detects_without_division_error():
    # Washout: ROP doubles at constant WOB and RPM after a 10-row baseline.
    n = 20
    df = _kick_df(n)
    df["flow_out"] = 600.0
    df["rop"] = [50.0] * 10 + [100.0] * 10
    events = DysfunctionDetector(washout_rop_ratio=1.01).detect(df)
    washout = [e for e in events if e.dysfunction_type is DysfunctionType.WASHOUT]
    assert [e.start_time for e in washout] == [10.0]
    assert math.isclose(washout[0].confidence, 1.0)
