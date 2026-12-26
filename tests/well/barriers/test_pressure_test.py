"""Hand-checked pressure-test acceptance on a synthetic record (#3831)."""

import datetime

import numpy as np
import pytest

from digitalmodel.well.barriers.pressure_test import (
    PressureTestCriteria, assess_pressure_test,
)

TIMES = [0.0, 5.0, 10.0, 15.0]
PRESSURES = [5000.0, 4990.0, 4982.0, 4975.0]


def criteria(test=4900.0, hold=15.0, decline=30.0):
    return PressureTestCriteria(test, hold, decline, "synthetic screening criteria")


def test_full_hold_passes_by_hand():
    # Decline over 15 min: 5000 - 4975 = 25 <= 30; minimum 4975 >= 4900.
    r = assess_pressure_test(TIMES, PRESSURES, criteria())
    assert r.passes and r.defects == ()
    assert r.start_pressure == 5000.0 and r.end_pressure == 4975.0
    assert r.decline == 25.0 and r.minimum_pressure == 4975.0
    assert r.recorded_minutes == 15.0


def test_decline_above_allowance_fails():
    r = assess_pressure_test(TIMES, PRESSURES, criteria(decline=20.0))
    assert not r.passes and r.defects == ("decline",)


def test_hold_end_is_interpolated_and_later_readings_ignored():
    # End at 12 min: 4982 + (4975 - 4982) * 2/5 = 4979.2; decline 20.8.
    r = assess_pressure_test(TIMES, PRESSURES, criteria(hold=12.0, decline=21.0))
    assert r.end_pressure == pytest.approx(4979.2)
    assert r.decline == pytest.approx(20.8)
    assert r.minimum_pressure == pytest.approx(4979.2)
    assert r.passes


def test_dip_below_test_pressure_fails_even_when_end_recovers():
    r = assess_pressure_test(TIMES, [5000.0, 4890.0, 4995.0, 4990.0], criteria())
    assert r.defects == ("below_test_pressure",) and r.minimum_pressure == 4890.0


def test_start_below_test_pressure_fails():
    r = assess_pressure_test(TIMES, PRESSURES, criteria(test=5100.0))
    assert "below_test_pressure" in r.defects and not r.passes


def test_short_record_fails():
    r = assess_pressure_test(TIMES, PRESSURES, criteria(hold=20.0))
    assert r.defects == ("short_record",) and r.recorded_minutes == 15.0
    assert r.end_pressure == 4975.0


def test_numpy_integer_inputs_accepted():
    r = assess_pressure_test(np.array([0, 5, 10, 15], dtype=np.int32),
                             np.array(PRESSURES, dtype=np.float32),
                             criteria(test=np.int32(4900), hold=np.int64(15)))
    assert r.passes and r.decline == 25.0


BAD_VALUES = [True, np.bool_(True), float("nan"), float("inf"), None, "4900",
              1 + 2j, datetime.timedelta(minutes=1), datetime.datetime(2026, 1, 1)]


@pytest.mark.parametrize("bad", BAD_VALUES)
@pytest.mark.parametrize("field", range(3))
def test_criteria_refuse_bad_scalars(field, bad):
    args = [4900.0, 15.0, 30.0]
    args[field] = bad
    with pytest.raises((TypeError, ValueError)):
        PressureTestCriteria(*args, "basis")


@pytest.mark.parametrize("args", [(0.0, 15.0, 30.0), (4900.0, 0.0, 30.0),
                                  (-1.0, 15.0, 30.0), (4900.0, 15.0, -1.0)])
def test_criteria_refuse_out_of_domain(args):
    with pytest.raises(ValueError):
        PressureTestCriteria(*args, "basis")


@pytest.mark.parametrize("basis", ["", "  ", None, 3])
def test_criteria_require_basis(basis):
    with pytest.raises(ValueError):
        PressureTestCriteria(4900.0, 15.0, 30.0, basis)


BAD_SERIES = [
    [0.0, 5.0, float("nan"), 15.0],
    [0.0, 5.0, None, 15.0],
    [0.0, 5.0, True, 15.0],
    [0.0, 5.0, 10.0 + 1j, 15.0],
    np.ma.masked_array(TIMES, mask=[0, 0, 1, 0]),
    np.array([0, 5, 10, 15], dtype="timedelta64[m]"),
    [datetime.timedelta(minutes=m) for m in (0, 5, 10, 15)],
    ["0", "5", "10", "15"],
    [0.0, 5.0, 5.0, 15.0],      # not strictly increasing
    [0.0, 10.0, 5.0, 15.0],     # out of order
    [0.0, 5.0, 10.0],           # length mismatch
    [[0.0, 5.0], [10.0, 15.0]],  # not 1-D
]


@pytest.mark.parametrize("times", BAD_SERIES)
def test_bad_times_refused(times):
    with pytest.raises(ValueError):
        assess_pressure_test(times, PRESSURES, criteria())


@pytest.mark.parametrize("pressures", BAD_SERIES[:8] + [[5000.0, -1.0, 4982.0, 4975.0]])
def test_bad_pressures_refused(pressures):
    with pytest.raises(ValueError):
        assess_pressure_test(TIMES, pressures, criteria())


def test_single_reading_refused():
    with pytest.raises(ValueError):
        assess_pressure_test([0.0], [5000.0], criteria())


def test_criteria_type_checked():
    with pytest.raises(TypeError):
        assess_pressure_test(TIMES, PRESSURES, (4900.0, 15.0, 30.0, "basis"))


# --- Inclusive limits within float round-off (after-merge read of #6781) ---
# Each record below sits exactly on a limit in decimal arithmetic; the float
# result is a few ULP off. All three repros returned a defect on 9f40310fa.

from decimal import Decimal  # noqa: E402

import pandas as pd  # noqa: E402


def test_decline_equal_to_decimal_allowance_passes():
    # 34.5 - 34.4 = 0.1 exactly in decimal; in floats 0.10000000000000142.
    r = assess_pressure_test([0, 15], [34.5, 34.4], PressureTestCriteria(30, 15, 0.1, "b"))
    assert r.decline == pytest.approx(0.1, abs=1e-12)
    assert r.passes and r.defects == ()


@pytest.mark.parametrize("start", ["34.50", "345.0", "5000.0", "10000.0"])
def test_decline_on_every_decimal_allowance_passes(start):
    # Allowances 0.01 to 50.00 in 0.01 steps (below the start, so the end is
    # positive); end = start - allowance in decimal arithmetic.
    refused = []
    for k in range(1, 5001):
        allowance = Decimal(k) / 100
        if allowance >= Decimal(start):
            break
        end = float(Decimal(start) - allowance)
        r = assess_pressure_test([0.0, 15.0], [float(start), end],
                                 PressureTestCriteria(end, 15.0, float(allowance), "b"))
        if r.defects:
            refused.append((str(allowance), r.defects))
    assert refused == []


@pytest.mark.parametrize("start", [34.5, 5000.0, 10000.0])
def test_decline_one_hundredth_over_allowance_still_fails(start):
    r = assess_pressure_test([0.0, 15.0], [start, start - 0.11],
                             PressureTestCriteria(1.0, 15.0, 0.1, "b"))
    assert r.defects == ("decline",)


def test_decline_real_excess_above_round_off_fails():
    # 64 eps * 10000 is about 1.4e-12; an excess of 1e-9 is far above it.
    r = assess_pressure_test([0.0, 15.0], [10000.0, 10000.0 - 2.5 - 1e-9],
                             PressureTestCriteria(1.0, 15.0, 2.5, "b"))
    assert r.defects == ("decline",)


def test_interpolated_end_on_decimal_test_pressure_passes():
    # End at 15 min: 4001.1 + (3999.7 - 4001.1) * 5/10 = 4001.1 - 0.7 = 4000.4.
    r = assess_pressure_test([0, 10, 20], [4005.4, 4001.1, 3999.7],
                             PressureTestCriteria(4000.4, 15, 30, "b"))
    assert r.end_pressure == pytest.approx(4000.4, abs=1e-9)
    assert r.passes and r.defects == ()


def test_interpolated_end_on_every_decimal_test_pressure_passes():
    # 200 test pressures 3990.0 .. 4009.9 at 0.1 steps; the 15-min end is set
    # to land on each: readings at 10 and 20 min are end + 0.7 and end - 0.7.
    refused = []
    for k in range(200):
        test = Decimal("3990.0") + Decimal(k) / 10
        r = assess_pressure_test(
            [0, 10, 20], [float(test + Decimal("5")), float(test + Decimal("0.7")),
                          float(test - Decimal("0.7"))],
            PressureTestCriteria(float(test), 15, 30, "b"))
        if r.defects:
            refused.append((str(test), r.defects))
    assert refused == []


def test_minimum_just_below_test_pressure_still_fails():
    r = assess_pressure_test([0, 10, 20], [4005.4, 4001.1, 3999.7],
                             PressureTestCriteria(4000.5, 15, 30, "b"))
    assert r.defects == ("below_test_pressure",)


def test_record_ending_at_hold_end_from_seconds_is_not_short():
    # 133 s to 1033 s is exactly 900 s = 15 min; 133/60 + 15 > 1033/60 in floats.
    r = assess_pressure_test([133 / 60, 1033 / 60], [5000, 4990],
                             PressureTestCriteria(4000, 15, 30, "b"))
    assert r.passes and r.defects == ()
    assert r.end_pressure == 4990.0 and r.minimum_pressure == 4990.0
    assert r.decline == 10.0


@pytest.mark.parametrize("hold", [5, 10, 15, 30])
def test_seconds_logger_start_times_never_short(hold):
    refused = [s for s in range(0, 3601)
               if assess_pressure_test([s / 60, (s + 60 * hold) / 60], [5000, 4990],
                                       criteria(hold=hold)).defects]
    assert refused == []


def test_record_one_second_short_still_short():
    r = assess_pressure_test([133 / 60, 1032 / 60], [5000, 4990],
                             PressureTestCriteria(4000, 15, 30, "b"))
    assert r.defects == ("short_record",)


# --- Unusual inputs through the real function ---

def test_numpy_integer_readings_on_limits_pass():
    r = assess_pressure_test(np.array([0, 15], dtype=np.int64),
                             np.array([5000, 4970], dtype=np.int16),
                             PressureTestCriteria(np.int32(4970), np.int64(15),
                                                  np.uint8(30), "b"))
    assert r.passes and r.decline == 30.0 and r.minimum_pressure == 4970.0


def test_criteria_store_plain_floats():
    c = PressureTestCriteria(np.array(4900.0), np.int64(15), Decimal("0.1"), "b")
    assert type(c.test_pressure) is float and c.test_pressure == 4900.0
    assert type(c.hold_minutes) is float and c.hold_minutes == 15.0
    assert type(c.allowed_decline) is float and c.allowed_decline == 0.1


@pytest.mark.parametrize("field", range(3))
def test_nan_criteria_refused(field):
    args = [4900.0, 15.0, 30.0]
    args[field] = np.float64("nan")
    with pytest.raises(ValueError):
        PressureTestCriteria(*args, "b")


def test_fully_missing_column_refused():
    df = pd.DataFrame({"t": TIMES})
    with pytest.raises(ValueError):
        assess_pressure_test(df["t"], df.get("p"), criteria())
    df["p"] = np.nan
    with pytest.raises(ValueError):
        assess_pressure_test(df["t"], df["p"], criteria())


def test_pandas_series_matches_list():
    df = pd.DataFrame({"t": TIMES, "p": PRESSURES})
    assert assess_pressure_test(df["t"], df["p"], criteria()) == \
        assess_pressure_test(TIMES, PRESSURES, criteria())
