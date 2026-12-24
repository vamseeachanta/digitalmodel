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
