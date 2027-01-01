"""Hand checks for the damaged-state unity-check summary (#3840 item 4).

A unity check (UC) passes when UC <= limit; the limit is 1.0 unless the
caller gives another. The UCs are taken as the solver computed them.
"""

import datetime
import math
from decimal import Decimal
from fractions import Fraction

import numpy as np
import pytest

from digitalmodel.technical_safety.unity_check_summary import (
    summarise_unity_checks,
)

# Hand-made damaged-state member UCs: B12 governs at 1.08, B07 is next at 1.02.
MEMBERS = {"L1": 0.62, "B07": 1.02, "B12": 1.08, "X3": 0.95, "L4": 1.0}


def test_governing_member_and_members_over_unity():
    s = summarise_unity_checks(MEMBERS, kind="member")
    assert s.governing_id == "B12"
    assert s.governing_uc == 1.08
    assert s.governing_ids == ("B12",)
    assert s.n_checked == 5
    # Over the limit, highest first; L4 at exactly 1.0 is within the limit.
    assert s.over_limit_ids == ("B12", "B07")
    assert s.n_over_limit == 2
    assert s.status == "exceeds_limit"
    assert s.margin == pytest.approx(1.0 - 1.08, abs=1e-15)
    assert "B12" in s.note and "1.08" in s.note


def test_uc_equal_to_limit_is_within_limit():
    s = summarise_unity_checks({"J1": 1.0, "J2": 0.4}, kind="joint")
    assert s.status == "within_limit"
    assert s.governing_id == "J1"
    assert s.n_over_limit == 0
    assert s.over_limit_ids == ()
    assert s.margin == 0.0


def test_ties_are_all_reported_in_input_order():
    s = summarise_unity_checks([("J9", 0.8), ("J2", 0.9), ("J5", 0.9)], kind="joint")
    assert s.governing_ids == ("J2", "J5")
    assert s.governing_id == "J2"


def test_caller_limit_is_used():
    # Limit 0.9 (for example a reduced allowable set by the caller).
    s = summarise_unity_checks(MEMBERS, kind="member", limit=0.9)
    assert s.over_limit_ids == ("B12", "B07", "L4", "X3")
    assert s.limit == 0.9


@pytest.mark.parametrize("bad", [math.nan, math.inf, -0.1, None, True, "1.0"])
def test_bad_uc_is_refused(bad):
    with pytest.raises(ValueError):
        summarise_unity_checks({"B1": 0.5, "B2": bad}, kind="member")


@pytest.mark.parametrize(
    "items",
    [{}, [], [("B1", 0.5), ("B1", 0.7)], [("", 0.5)], [(3, 0.5)], [("B1", 0.5, 1)]],
)
def test_bad_items_are_refused(items):
    with pytest.raises(ValueError):
        summarise_unity_checks(items, kind="member")


@pytest.mark.parametrize("limit", [0.0, -1.0, math.nan, None])
def test_bad_limit_is_refused(limit):
    with pytest.raises(ValueError):
        summarise_unity_checks(MEMBERS, kind="member", limit=limit)


def test_unknown_kind_is_refused():
    with pytest.raises(ValueError):
        summarise_unity_checks(MEMBERS, kind="pile")


# #7511 after-merge read: the note must not state a false inequality.
# 1.00004 rounds to "1" at 4 significant digits, so the old note read "UC 1 > 1".


@pytest.mark.parametrize(
    "uc, limit, expected",
    [
        (1.00004, 1.0, "governs at UC 1.00004 > 1."),
        (1.0 + 1e-12, 1.0, "governs at UC 1.000000000001 > 1."),
        (math.nextafter(1.0, 2.0), 1.0, "governs at UC 1.0000000000000002 > 1."),
        # 1.00004 > 1.00001, but 4 digits would print "UC 1 > 1.00001".
        (1.00004, 1.00001, "governs at UC 1.00004 > 1.00001."),
        # 1.0 > 0.9999999; ":g" would print the limit as "1".
        (1.0, 0.9999999, "exceed UC 0.9999999; member B1 governs at UC 1 > 0.9999999."),
        (0.99996, 1.0, "governs at UC 0.99996 <= 1."),
        (math.nextafter(1.0, 0.0), 1.0, "governs at UC 0.9999999999999999 <= 1."),
        (1.0, 1.0, "governs at UC 1 <= 1."),  # equal: within the limit, literally true
        (1.08, 1.0, "governs at UC 1.08 > 1."),  # unchanged when 4 digits keep the order
    ],
)
def test_note_inequality_is_true(uc, limit, expected):
    s = summarise_unity_checks({"B1": uc}, kind="member", limit=limit)
    assert expected in s.note
    assert "UC 1 > 1." not in s.note
    assert (s.status == "exceeds_limit") == (uc > limit) == (">" in s.note)


def test_negative_zero_uc_reads_as_zero():
    s = summarise_unity_checks({"B1": -0.0}, kind="member")
    assert math.copysign(1.0, s.governing_uc) == 1.0
    assert "UC 0 <= 1" in s.note and "-0" not in s.note


@pytest.mark.parametrize("items", [None, 1.5, "B1"])
def test_items_not_pairs_is_value_error(items):
    with pytest.raises(ValueError):
        summarise_unity_checks(items, kind="member")


@pytest.mark.parametrize(
    "bad",
    [
        np.True_, np.ma.masked, np.ma.array(0.5, mask=True), np.timedelta64(1, "s"),
        np.datetime64("2026-01-01"), datetime.timedelta(seconds=1),
        datetime.datetime(2026, 1, 1), 1 + 0j, np.complex128(0.5), "abc", b"1", np.nan,
    ],
)
def test_other_bad_uc_and_limit_are_value_error(bad):
    with pytest.raises(ValueError):
        summarise_unity_checks({"B1": 0.5, "B2": bad}, kind="member")
    with pytest.raises(ValueError):
        summarise_unity_checks({"B1": 0.5}, kind="member", limit=bad)


def test_numpy_and_exact_number_types_are_read():
    s = summarise_unity_checks(
        {"A": np.int64(2), "B": np.float32(1.05), "C": Decimal("0.5"), "D": Fraction(1, 2)},
        kind="joint", limit=np.int64(1),
    )
    assert s.governing_uc == 2.0 and s.limit == 1.0
    assert s.over_limit_ids == ("A", "B")


def test_kind_must_be_text():
    with pytest.raises(ValueError):
        summarise_unity_checks(MEMBERS, kind=np.array("member"))
