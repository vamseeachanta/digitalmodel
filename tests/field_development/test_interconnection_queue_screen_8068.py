"""Interconnection queue screen from caller-supplied queue records (#8068, item 3)."""

import math

import pytest

from digitalmodel.economics.interconnection_queue_screen import (
    NOT_ESTABLISHED,
    interconnection_queue_screen,
)

# Invented records in the shape the screen reads; no real queue entry is used.
ENTRIES = [
    # Same ISO, same state, solar: two reached an agreement, one withdrew, one is active.
    {"iso": "ISO-A", "state": "TX", "county": "Alpha", "resource_type": "solar", "mw": 100.0,
     "status": "operational", "queue_date": "2020-01-01", "agreement_date": "2021-01-01"},
    {"iso": "ISO-A", "state": "TX", "county": "Beta", "resource_type": "solar", "mw": 200.0,
     "status": "active", "queue_date": "2021-03-01", "agreement_date": "2023-03-01"},
    {"iso": "ISO-A", "state": "TX", "county": "Alpha", "resource_type": "Solar", "mw": 50.0,
     "status": "withdrawn", "queue_date": "2019-06-01"},
    {"iso": "ISO-A", "state": "TX", "county": "Alpha", "resource_type": "solar", "mw": 150.0,
     "status": "active", "queue_date": "2024-01-01"},
    # Same place, other resource type.
    {"iso": "ISO-A", "state": "TX", "county": "Alpha", "resource_type": "storage", "mw": 80.0,
     "status": "withdrawn", "queue_date": "2022-01-01"},
    # Other state, other ISO: never matched.
    {"iso": "ISO-A", "state": "OK", "county": "Gamma", "resource_type": "solar", "mw": 300.0,
     "status": "active", "queue_date": "2022-01-01"},
    {"iso": "ISO-B", "state": "TX", "county": "Alpha", "resource_type": "solar", "mw": 400.0,
     "status": "active", "queue_date": "2022-01-01"},
]


def _screen(**overrides):
    kwargs = dict(iso="ISO-A", state_or_county="TX", mw_requested=120.0,
                  resource_type="solar", queue_entries=ENTRIES)
    kwargs.update(overrides)
    return interconnection_queue_screen(**kwargs)


def test_hand_check_same_type_in_state():
    out = _screen()
    # Solar in ISO-A, TX: four entries (type match ignores case).
    assert out["matched_entries"] == 4
    assert out["nearby_entries_any_type"] == 5
    assert out["active_mw"] == pytest.approx(350.0)
    assert out["withdrawn_entries"] == 1
    # Withdrawn over entries that have left the queue (withdrawn + operational): 1 / 2.
    assert out["withdrawal_share_of_exited"] == pytest.approx(0.5, rel=1e-12)
    assert out["withdrawal_share_of_matched"] == pytest.approx(0.25, rel=1e-12)
    # Queue to agreement: 366 days (2020 is a leap year) and 730 days; median 548.
    assert out["study_durations_days"] == [366, 730]
    assert out["median_study_duration_days"] == pytest.approx(548.0)


def test_county_match_and_type_filter_off():
    out = _screen(state_or_county="alpha", same_resource_type_only=False)
    # ISO-A entries in county Alpha: three solar and one storage.
    assert out["matched_entries"] == 4
    assert out["withdrawn_entries"] == 2
    assert out["withdrawal_share_of_exited"] == pytest.approx(2.0 / 3.0, rel=1e-12)
    assert out["study_durations_days"] == [366]


def test_headroom_flag_from_caller_capacity():
    # 500 MW headroom less 350 MW active ahead leaves 150 MW: 120 MW fits, 160 MW does not.
    fits = _screen(headroom_mw=500.0)
    assert fits["remaining_headroom_mw"] == pytest.approx(150.0)
    assert fits["headroom_flag"] == "within headroom"
    short = _screen(headroom_mw=500.0, mw_requested=160.0)
    assert short["headroom_flag"] == "exceeds headroom"


def test_gaps_read_not_established():
    out = _screen()
    assert out["headroom_flag"].startswith(NOT_ESTABLISHED)
    assert out["remaining_headroom_mw"] is None
    assert out["queue_basis"] == NOT_ESTABLISHED
    assert out["retrieval_date"] == NOT_ESTABLISHED
    none = _screen(state_or_county="NM")
    assert none["matched_entries"] == 0
    assert none["median_study_duration_days"] is None
    assert none["withdrawal_share_of_exited"] is None
    assert any("no queue entry" in w for w in none["warnings"])


def test_source_and_retrieval_date_are_returned():
    out = _screen(queue_basis="caller queue export, file q.csv", retrieval_date="2026-12-26")
    assert out["queue_basis"] == "caller queue export, file q.csv"
    assert out["retrieval_date"] == "2026-12-26"
    assert "not a" in out["notice"]


@pytest.mark.parametrize(
    "bad",
    [
        {"mw_requested": 0.0},
        {"mw_requested": math.nan},
        {"iso": ""},
        {"headroom_mw": -1.0},
        {"retrieval_date": "26 Dec 2026"},
        {"queue_entries": [dict(ENTRIES[0], status="suspended")]},
        {"queue_entries": [dict(ENTRIES[0], mw=-5.0)]},
        {"queue_entries": [dict(ENTRIES[0], agreement_date="2019-01-01")]},
        {"queue_entries": [{"iso": "ISO-A"}]},
    ],
)
def test_bad_input_is_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        _screen(**bad)
