"""Interconnection queue screen from caller-supplied queue records (#8068, item 3)."""

import hashlib
import math
from datetime import date

import openpyxl
import pytest

from digitalmodel.economics import interconnection_queue_screen as queue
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


def test_headroom_counts_other_active_types_in_the_same_county():
    # Synthetic storage request in Alpha. The withdrawn storage and active
    # requests in Beta and ISO-B consume none of Alpha's 500 MW in ISO-A.
    entries = [*ENTRIES, dict(ENTRIES[4], status="active", mw=250)]
    for same_type in (True, False):
        out = _screen(state_or_county="Alpha", queue_entries=entries, headroom_mw=500,
                      same_resource_type_only=same_type)
        assert out["active_mw"] == (150 if same_type else 400)
        assert out["remaining_headroom_mw"] == 100  # 500 - 150 solar - 250 storage
        assert out["headroom_flag"] == "exceeds headroom"  # 120 MW requested
        assert out["active_mw_any_type"] == 400


@pytest.mark.parametrize("same_type", [True, False])
def test_missing_county_leaves_county_headroom_unknown(same_type):
    # Synthetic PR #8641 review case. Kings has 500 - 100 = 400 MW left
    # if storage is elsewhere, or 500 - 100 - 400 = 0 MW if it is in Kings.
    solar = dict(ENTRIES[3], iso="NYISO", state="NY", county="Kings", mw=100)
    storage = dict(solar, resource_type="storage", mw=400)
    del storage["county"]

    def screen(place, other):
        return _screen(iso="NYISO", state_or_county=place, queue_entries=[solar, other],
                       headroom_mw=500, mw_requested=50, same_resource_type_only=same_type)

    unknown = screen("kings", storage)
    assert unknown["matched_entries"] == unknown["nearby_entries_any_type"] == 1
    assert unknown["active_mw"] == unknown["active_mw_any_type"] == 100
    assert unknown["remaining_headroom_mw"] is None
    assert unknown["headroom_flag"] == "not established: missing county for an active request"
    assert any("county" in warning for warning in unknown["warnings"])

    elsewhere = screen("Kings", dict(storage, county="Queens"))
    assert elsewhere["remaining_headroom_mw"] == 400
    assert elsewhere["headroom_flag"] == "within headroom"

    statewide = screen("NY", storage)
    local = screen("Kings", dict(storage, county="Kings"))
    for out in (statewide, local):
        assert out["active_mw_any_type"] == 500
        assert out["remaining_headroom_mw"] == 0
        assert out["headroom_flag"] == "exceeds headroom"


@pytest.mark.parametrize("other", [
    {"iso": "ISO-B"}, {"state": "OK"}, {"status": "withdrawn"}, {"status": "operational"},
])
def test_unrelated_missing_county_does_not_block_headroom(other):
    entries = [ENTRIES[3], dict(ENTRIES[1], county=None, **other)]
    out = _screen(state_or_county="Alpha", queue_entries=entries, headroom_mw=500)
    assert out["remaining_headroom_mw"] == 350  # 500 - 150 MW in Alpha
    assert out["headroom_flag"] == "within headroom"
    assert not any("county" in warning for warning in out["warnings"])


def test_other_types_alone_do_not_establish_a_matching_sample():
    out = _screen(resource_type="wind", headroom_mw=500)
    assert out["matched_entries"] == 0
    assert out["remaining_headroom_mw"] is None
    assert out["headroom_flag"].startswith(NOT_ESTABLISHED)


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


@pytest.mark.parametrize("field", ["queue_date", "agreement_date", "retrieval_date"])
@pytest.mark.parametrize("value", ["2024-W01", "2024-W01-1", "20240101"])
def test_queue_requires_calendar_dates(field, value):
    entry = dict(ENTRIES[1], queue_date="2024-01-01", agreement_date="2024-01-08")
    with pytest.raises(ValueError, match=field):
        if field == "retrieval_date":
            _screen(retrieval_date=value)
        else:
            _screen(queue_entries=[dict(entry, **{field: value})])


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


def test_empty_selection_cannot_establish_headroom():
    out = _screen(state_or_county="NM", headroom_mw=500)
    assert out["remaining_headroom_mw"] is None
    assert out["headroom_flag"].startswith(NOT_ESTABLISHED)


@pytest.mark.parametrize("bad", [None, True, "100", math.nan, math.inf, -1, 10**400])
@pytest.mark.parametrize("field", ["mw_requested", "headroom_mw", "mw"])
def test_invalid_capacity(field, bad):
    if field == "headroom_mw" and bad is None:
        # Existing optional input. Missing capacity cannot produce a pass.
        assert _screen(headroom_mw=None)["headroom_flag"].startswith(NOT_ESTABLISHED)
        return
    overrides = {"queue_entries": [dict(ENTRIES[1], mw=bad)]} if field == "mw" else {field: bad}
    with pytest.raises((TypeError, ValueError), match=field):
        _screen(**overrides)


@pytest.mark.parametrize("second_type", ["solar", "storage"])
def test_overflow_in_active_mw_refused(second_type):
    entry = dict(ENTRIES[1], mw=1e308)
    with pytest.raises(ValueError, match="active_mw"):
        _screen(queue_entries=[entry, dict(entry, resource_type=second_type)])


@pytest.mark.parametrize("bad", [None, "False", 1, math.nan])
def test_incomplete_capacity_marker_requires_boolean(bad):
    with pytest.raises(TypeError, match="mw_complete"):
        _screen(queue_entries=[dict(ENTRIES[1], mw_complete=bad)], headroom_mw=500)


@pytest.fixture
def workbook(tmp_path):
    # LBNL, May 2026, sheet 03 rows 14744, 14772, 14976, 15600, 15618.
    # Only anonymous fields used in the offshore wind check are retained.
    book = openpyxl.Workbook()
    sheet = book.active
    sheet.title = "03. Complete Queue Data"
    sheet.append([""])
    sheet.append(["region", "q_status", "q_date", "ia_date", "state", "county",
                  "type_clean", "type_2", "mw_1"])
    for county, mw, queued, signed in [
        ("Kings", 816, "2018-06-12", "2021-02-08"),
        ("Suffolk", 880, "2018-09-28", "2023-01-11"),
        ("Suffolk", 44, "2020-01-29", "2023-01-11"),
        ("Nassau", 1321, "2024-08-01", None),
        ("Kings", 1310, "2024-08-01", None),
    ]:
        sheet.append(["NYISO", "active", date.fromisoformat(queued),
                      date.fromisoformat(signed) if signed else None, "NY", county,
                      "Offshore Wind", None, mw])
    # Assumed records exercise the ISO filter, hybrids and both exit statuses.
    for region, status in [("PJM", "active"), ("NYISO", "operational"), ("NYISO", "withdrawn")]:
        sheet.append([region, status, date(2019, 1, 1), None, "NY", None,
                      "Offshore Wind", None, 100])
    sheet.append(["NYISO", "active", date(2024, 1, 1), None, "NY", "Kings",
                  "Solar+Battery", "Battery", 100])
    path = tmp_path / "queue.xlsx"
    book.save(path)
    return path


def test_lbnl_worked_example(workbook, monkeypatch):
    # Pin the small test workbook in place of the 15 MB edition.
    monkeypatch.setattr(queue, "_LBNL_SHA256", hashlib.sha256(workbook.read_bytes()).hexdigest())
    data = queue.read_lbnl_nyiso_queue(workbook, retrieval_date="2026-12-26")
    out = interconnection_queue_screen("NYISO", "NY", 50, "Offshore Wind", **data)
    assert "queue.xlsx" in out["queue_basis"]
    assert str(workbook.parent) not in out["queue_basis"]
    assert out["retrieval_date"] == "2026-12-26"
    assert out["active_entries"] == 5
    # 816 + 880 + 44 + 1321 + 1310 MW. LBNL sheet 09, D524, GW.
    assert out["active_mw"] / 1000 == pytest.approx(4.371, abs=1e-12)
    assert out["study_durations_days"] == [972, 1078, 1566]
    assert out["median_study_duration_days"] == 1078
    assert out["withdrawal_share_of_exited"] == 0.5
    assert out["headroom_flag"].startswith(NOT_ESTABLISHED)
    hybrid = interconnection_queue_screen("NYISO", "Kings", 50, "Solar+Battery",
                                          headroom_mw=200, **data)
    assert hybrid["active_mw"] == 100
    assert hybrid["remaining_headroom_mw"] is None
    assert hybrid["headroom_flag"].startswith(NOT_ESTABLISHED)
    assert any("incomplete" in w for w in hybrid["warnings"])
    combined = interconnection_queue_screen(
        "NYISO", "NY", 50, "Offshore Wind", headroom_mw=5000, same_resource_type_only=False, **data
    )
    assert combined["active_mw"] == 4471
    assert combined["headroom_flag"].startswith(NOT_ESTABLISHED)


def test_incomplete_hybrid_blocks_solar_headroom(workbook, monkeypatch):
    monkeypatch.setattr(queue, "_LBNL_SHA256", hashlib.sha256(workbook.read_bytes()).hexdigest())
    data = queue.read_lbnl_nyiso_queue(workbook, retrieval_date="2026-12-26")
    # PR #8641 review case. Add synthetic solar alongside the fixture hybrid
    # and the 816 + 1310 MW of wind in Kings (sheet 03 rows 14744 and 15618).
    data["queue_entries"].append(dict(ENTRIES[3], iso="NYISO", state="NY", county="Kings", mw=100))
    out = interconnection_queue_screen("NYISO", "Kings", 50, "Solar", headroom_mw=500, **data)
    assert out["active_entries"] == 1
    assert out["active_mw"] == 100
    assert out["remaining_headroom_mw"] is None
    assert out["headroom_flag"] == "not established: incomplete active MW"
    assert any("incomplete" in warning for warning in out["warnings"])
    assert out["active_mw_any_type"] == 2326  # Reported MW, excluding the unknown component.


def test_wrong_or_truncated_edition_rejected(workbook):
    with pytest.raises(ValueError, match="SHA-256"):
        queue.read_lbnl_nyiso_queue(workbook, retrieval_date="2026-12-26")


@pytest.mark.parametrize("bad", [None, True, math.nan, "today", "2026-02-29", "2025-12-31",
                                 "20261226", "9999-12-31"])
def test_lbnl_requires_retrieval_date(bad):
    with pytest.raises((TypeError, ValueError), match="retrieval_date"):
        queue.read_lbnl_nyiso_queue("queue.xlsx", retrieval_date=bad)


@pytest.mark.parametrize("bad", [None, True, math.nan, "", 0])
def test_lbnl_requires_workbook_path(bad):
    with pytest.raises(ValueError, match="path"):
        queue.read_lbnl_nyiso_queue(bad, retrieval_date="2026-12-26")


def test_county_name_in_two_states_withholds_headroom():
    """F10 (#8241 revision I): a county name shared by two states is not one place."""
    entries = [
        dict(iso="X", state="A", county="Washington", resource_type="solar", mw=10,
             status="active", queue_date="2020-01-01"),
        dict(iso="X", state="B", county="Washington", resource_type="solar", mw=20,
             status="active", queue_date="2020-01-01"),
    ]
    out = interconnection_queue_screen("X", "Washington", 5, "solar", queue_entries=entries,
                                       headroom_mw=100)
    assert out["remaining_headroom_mw"] is None
    assert out["headroom_flag"] == "not established: county name in more than one state"
    assert any("2 states (a, b)" in w for w in out["warnings"])
    one_state = interconnection_queue_screen("X", "Washington", 5, "solar",
                                             queue_entries=entries[:1], headroom_mw=100)
    assert one_state["remaining_headroom_mw"] == 90


def test_county_sharing_its_state_name_still_counts_for_ambiguity():
    iowa = dict(ENTRIES[3], state="Iowa", county="Iowa", mw=10)
    wisconsin = dict(iowa, state="Wisconsin", mw=20)
    out = _screen(state_or_county="Iowa", mw_requested=5, headroom_mw=100,
                  queue_entries=[iowa, wisconsin])
    assert out["remaining_headroom_mw"] is None
    assert out["headroom_flag"] == "not established: county name in more than one state"
    assert any("2 states (iowa, wisconsin)" in w for w in out["warnings"])

    # A statewide match already includes requests without a county.
    state = _screen(state_or_county="Iowa", mw_requested=5, headroom_mw=100,
                    queue_entries=[iowa, dict(iowa, county=None, mw=20)])
    assert state["remaining_headroom_mw"] == 70
    assert state["headroom_flag"] == "within headroom"
