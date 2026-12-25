"""Hand checks for the damaged-state unity-check summary (#3840 item 4).

A unity check (UC) passes when UC <= limit; the limit is 1.0 unless the
caller gives another. The UCs are taken as the solver computed them.
"""

import math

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
