"""Tests for the ABS data-centre notation and survey screen (#6494 C)."""

from __future__ import annotations

import datetime as dt
import math

import numpy as np
import pytest

from digitalmodel.power.datacenter.abs_notation_survey import (
    barge_notation_ok,
    igc_stability_applies,
    liferaft_capacity_ok,
    part_7b_surveys_apply,
    uwild_in_lieu_of_drydocking,
)

# Values that no numeric input accepts.
BAD_TYPES = [
    True,
    np.bool_(False),
    None,
    "5",
    complex(1, 0),
    np.complex128(1),
    dt.timedelta(days=1),
    dt.datetime(2026, 1, 1),
    np.timedelta64(1, "D"),
    np.ma.masked,
]
BAD_VALUES = [math.nan, math.inf, -1.0]


def test_barge_notation_limits():  # 2/2.1 to 2/2.3
    assert barge_notation_ok(5.0, 36) is True
    assert barge_notation_ok(5.01, 36) is False
    assert barge_notation_ok(5.0, 37) is False
    assert barge_notation_ok(12.0, 10, protected_waters=True) is True
    assert barge_notation_ok(1.0, 10, sleeping_accommodation=True) is False
    assert barge_notation_ok(1.0, 10, helideck=True) is False


def test_barge_persons_must_be_whole():
    with pytest.raises(ValueError):
        barge_notation_ok(1.0, 10.5)


@pytest.mark.parametrize("flag", ["protected_waters", "sleeping_accommodation", "helideck"])
@pytest.mark.parametrize("bad", [1, None, "yes", np.bool_(True)])
def test_barge_flags_must_be_bool(flag, bad):
    with pytest.raises(TypeError):
        barge_notation_ok(1.0, 10, **{flag: bad})


def test_igc_trigger_above_40_percent():  # 1/7
    assert igc_stability_applies(4000.0, 10000.0) is False
    assert igc_stability_applies(4001.0, 10000.0) is True
    assert igc_stability_applies(0, 10000.0) is False


def test_igc_deadweight_must_be_positive():
    with pytest.raises(ValueError):
        igc_stability_applies(10.0, 0.0)


def test_liferaft_capacity_100_percent():  # 2/19
    assert liferaft_capacity_ok(36, 36) is True
    assert liferaft_capacity_ok(35, 36) is False
    assert liferaft_capacity_ok(0, 0) is True


def test_part_7b_from_5_years_on_station():  # 4/3.3.2
    assert part_7b_surveys_apply(5) is True
    assert part_7b_surveys_apply(4.99) is False


def test_uwild_up_to_survey_4_and_age_20():  # 4/3.3.2
    assert uwild_in_lieu_of_drydocking(4, 20.0, years_on_station=5.0) is True
    assert uwild_in_lieu_of_drydocking(5, 15.0, years_on_station=5.0) is False
    assert uwild_in_lieu_of_drydocking(3, 20.5, years_on_station=5.0) is False


def test_uwild_survey_number_whole_and_at_least_1():
    with pytest.raises(ValueError):
        uwild_in_lieu_of_drydocking(2.5, 10.0, years_on_station=5.0)
    with pytest.raises(ValueError):
        uwild_in_lieu_of_drydocking(0, 10.0, years_on_station=5.0)


def test_numpy_scalars_accepted():
    assert barge_notation_ok(np.float32(4.0), np.int32(36)) is True
    assert igc_stability_applies(np.int64(5000), np.int32(10000)) is True
    assert liferaft_capacity_ok(np.int32(40), np.int64(36)) is True
    assert part_7b_surveys_apply(np.int32(5)) is True
    assert uwild_in_lieu_of_drydocking(np.int32(4), np.float64(20), years_on_station=5) is True


CALLS = {
    "barge_distance": lambda v: barge_notation_ok(v, 10),
    "barge_persons": lambda v: barge_notation_ok(1.0, v),
    "igc_capacity": lambda v: igc_stability_applies(v, 100.0),
    "igc_deadweight": lambda v: igc_stability_applies(10.0, v),
    "raft_capacity": lambda v: liferaft_capacity_ok(v, 10),
    "raft_persons": lambda v: liferaft_capacity_ok(10, v),
    "years": lambda v: part_7b_surveys_apply(v),
    "uwild_survey": lambda v: uwild_in_lieu_of_drydocking(v, 10.0, years_on_station=5.0),
    "uwild_age": lambda v: uwild_in_lieu_of_drydocking(2, v, years_on_station=5.0),
    "uwild_station": lambda v: uwild_in_lieu_of_drydocking(2, 10.0, years_on_station=v),
}


@pytest.mark.parametrize("call", CALLS.values(), ids=CALLS.keys())
@pytest.mark.parametrize("bad", BAD_TYPES, ids=repr)
def test_non_numeric_inputs_refused(call, bad):
    with pytest.raises(TypeError):
        call(bad)


@pytest.mark.parametrize("call", CALLS.values(), ids=CALLS.keys())
@pytest.mark.parametrize("bad", BAD_VALUES, ids=repr)
def test_nan_inf_negative_refused(call, bad):
    with pytest.raises(ValueError):
        call(bad)


# Follow-up to #6835 (after-merge read).


@pytest.mark.parametrize(
    ("capacity", "deadweight"),
    [
        (7998.64, 19996.6),
        (410.04, 1025.1),
        (0.28, 0.7),
        (4000.0, 10000.0),
        (np.int64(4000), np.int32(10000)),
        (np.float64(7998.64), np.float64(19996.6)),
    ],
)
def test_igc_capacity_exactly_40_percent_is_not_above(capacity, deadweight):  # 1/7, "exceeds"
    # 0.4 * 19996.6 rounds to 7998.639999999999 in binary, so this decimal
    # wall read as "above 40 %" before the fix.
    assert igc_stability_applies(capacity, deadweight) is False


def test_igc_decimal_walls_sweep():  # 1/7
    # Every 0.1 t wall from 0.1 t to 2000 t at exactly 40 %: none applies;
    # 0.001 t above each wall: every one applies.
    for tenths in range(1, 20001):
        deadweight = tenths / 10
        wall = 4 * tenths / 100  # 0.4 x deadweight written as a decimal
        assert igc_stability_applies(wall, deadweight) is False, deadweight
        assert igc_stability_applies(wall + 0.001, deadweight) is True, deadweight


def test_uwild_needs_long_term_station():  # 4/3.3.2, first paragraph
    assert part_7b_surveys_apply(1.0) is False
    assert uwild_in_lieu_of_drydocking(1, 3.0, years_on_station=1.0) is False
    assert uwild_in_lieu_of_drydocking(1, 3.0, years_on_station=5.0 * (1 - 1e-6)) is False  # within 1e-9 is on 5 (#7106)
    assert uwild_in_lieu_of_drydocking(1, 3.0, years_on_station=5.0) is True
    assert uwild_in_lieu_of_drydocking(np.int32(4), np.float64(20), years_on_station=np.int64(5)) is True
    assert uwild_in_lieu_of_drydocking(4, 20.0 * (1 + 1e-6), years_on_station=25.0) is False


def test_uwild_station_period_is_required():
    with pytest.raises(TypeError):
        uwild_in_lieu_of_drydocking(1, 3.0)

