"""FFG-7 displacement readings from USNA EN400, Summer 2020, Exercise 3.5."""

from datetime import datetime, timedelta

import numpy as np
import pytest

from digitalmodel.naval_architecture.curves_of_form import displacement_at_draft
from digitalmodel.naval_architecture.ship_data import get_curves_of_form


def test_ffg7_table_identifies_the_source_and_limits():
    table = get_curves_of_form("FFG-7")
    assert table is not None
    assert "Exercise 3.5" in table["source"]
    assert table["interpolate"] is False
    assert table["drafts_ft"] == [16.0, 16.25]
    assert table["displacement_lt"] == [3992, 4092]


@pytest.mark.parametrize(
    ("draft_ft", "expected_lt"),
    [
        (np.int32(16), 3992),
        (16.25, 4092),
        (np.cumsum([0.1] * 160)[-1], 3992),
        (np.cumsum([0.1] * 162)[-1] + 0.05, 4092),
    ],
)
def test_ffg7_en400_readings(draft_ft, expected_lt):
    assert displacement_at_draft("FFG-7", draft_ft) == expected_lt


@pytest.mark.parametrize("draft_ft", [15.9999999, 16.1, 16.125, 16.2500001, 24.5])
def test_ffg7_refuses_unlisted_drafts(draft_ft):
    with pytest.raises(ValueError, match="draft_ft.*FFG-7"):
        displacement_at_draft("FFG-7", draft_ft)


INVALID = (
    True, np.bool_(True), None, np.nan, np.inf, 16 + 0j, np.complex128(16),
    timedelta(days=16), np.timedelta64(16, "D"), datetime(2020, 1, 1),
    np.datetime64("2020-01-01"), np.ma.masked, np.ma.array(16, mask=True),
    np.ma.masked_all((3, 1)), "", "   ",
)


def test_displacement_rejects_invalid_draft_before_fallback():
    for draft in (*INVALID, "16", "16 ft", 0, -1):
        with pytest.raises(ValueError, match="draft_ft"):
            displacement_at_draft("CVN-65", draft)


def test_displacement_rejects_invalid_vessel_before_lookup():
    for vessel in (*INVALID, "FFG-7\n"):
        with pytest.raises(ValueError, match="vessel"):
            displacement_at_draft(vessel, 16.0)
