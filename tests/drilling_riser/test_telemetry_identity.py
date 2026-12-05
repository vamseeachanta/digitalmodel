# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Offline offset-channel identity adapter (#1621); synthetic values only.

Every ID, digest and crosswalk below is a labelled synthetic structural example.
A MAPPED record means the identity and metadata matched the supplied crosswalk
and policy; it is never a green, qualified or authenticated state.
"""

import copy
import itertools
import math

import pytest

from digitalmodel.drilling_riser.telemetry_identity import map_offset_window

BASELINE = {"baseline_sha256": "a" * 64, "operating_envelope_sha256": "e" * 64,
            "operating_envelope_version": "synthetic-envelope-1"}
TUPLE = {"rig_id": "rig-syn", "host_id": "host-syn", "host_sha256": "1" * 64,
         "loading_condition_id": "lc-syn", "loading_condition_sha256": "2" * 64,
         "configuration_id": "cfg-syn", "configuration_sha256": "3" * 64,
         "case_id": "case-syn", "case_sha256": "4" * 64}
FRAME = "f" * 64
EVAL = "2026-12-01T12:00:00+00:00"


def obs(seq=1, event="2026-12-01T11:59:00+00:00", ingest="2026-12-01T11:59:30+00:00", **changes):
    record = dict(TUPLE, source_id="synthetic-gps", sequence=seq, event_time=event,
                  ingestion_time=ingest, quality="good", channel="vessel_offset_m", unit="m",
                  frame_contract_sha256=FRAME, vessel_offset_m=20.0)
    record.update(changes)
    return {k: v for k, v in record.items() if v is not _DROP}


_DROP = object()


def run(observations, max_age_s=120, crosswalk=None, evaluation_time=EVAL):
    return map_offset_window(baseline=BASELINE, crosswalk=crosswalk or [dict(TUPLE)],
                             frame_contract_sha256=FRAME, evaluation_time=evaluation_time,
                             max_age_s=max_age_s, observations=observations)


def statuses(window):
    return [(r["sequence"], r["status"], tuple(r["reasons"])) for r in window["records"]]


def test_matching_tuple_is_mapped_and_parsed():
    window = run([obs()])
    (record,) = window["records"]
    assert record["status"] == "MAPPED" and record["reasons"] == []
    assert record["vessel_offset_m"] == 20.0
    assert record["age_s"] == 60.0
    assert record["identity"] == TUPLE
    assert window["window_status"] == "COMPLETE"
    assert window["baseline"] == BASELINE and window["qualification"] == "synthetic_unverified"
    assert "green" not in str(window).lower()


@pytest.mark.parametrize("changes,reason", [
    ({"host_sha256": "9" * 64}, "identity_not_in_crosswalk"),
    ({"loading_condition_sha256": "9" * 64}, "identity_not_in_crosswalk"),
    ({"case_sha256": "9" * 64}, "identity_not_in_crosswalk"),
    ({"rig_id": "rig-alias"}, "identity_not_in_crosswalk"),
    ({"rig_alias": "rig-syn"}, "unknown_field"),
    ({"case_id": _DROP}, "missing_field"),
    ({"vessel_offset_m": math.nan}, "invalid_offset"),
    ({"vessel_offset_m": -1.0}, "invalid_offset"),
    ({"vessel_offset_m": True}, "invalid_offset"),
    ({"vessel_offset_m": "20"}, "invalid_offset"),
    ({"channel": "top_tension_kn"}, "unsupported_channel"),
    ({"unit": "ft"}, "unsupported_unit"),
    ({"frame_contract_sha256": "0" * 64}, "frame_mismatch"),
    ({"quality": "excellent"}, "invalid_quality"),
    ({"quality": "bad"}, "bad_quality"),
    ({"event_time": "2026-12-01T11:59:00"}, "naive_time"),
    ({"event_time": "not a time"}, "invalid_time"),
    ({"event_time": "2026-12-01T11:59:40+00:00"}, "event_after_ingestion"),
    ({"ingestion_time": "2026-12-01T12:00:01+00:00"}, "ingestion_after_evaluation"),
    ({"sequence": True}, "invalid_sequence"),
])
def test_invalid_observations_are_retained_with_reasons(changes, reason):
    (record,) = run([obs(**changes)])["records"]
    assert record["status"] == "INVALID"
    assert reason in record["reasons"]
    assert record["input_sha256"]


def test_missing_offset_is_unknown_not_dropped():
    window = run([obs(1, vessel_offset_m=_DROP), obs(2, vessel_offset_m=None)])
    assert statuses(window) == [(1, "UNKNOWN", ("missing_offset",)),
                                (2, "UNKNOWN", ("missing_offset",))]


def test_stale_boundary_is_inclusive_fresh():
    fresh = run([obs(event="2026-12-01T11:58:00+00:00")])  # age exactly 120 s
    stale = run([obs(event="2026-12-01T11:57:59.5+00:00")])
    assert fresh["records"][0]["status"] == "MAPPED"
    assert stale["records"][0]["status"] == "STALE"
    assert stale["records"][0]["reasons"] == ["stale"]


def test_invalid_takes_precedence_and_keeps_every_reason():
    (record,) = run([obs(event="2026-12-01T11:00:00+00:00", unit="ft", vessel_offset_m=None)])["records"]
    assert record["status"] == "INVALID"
    assert record["reasons"] == ["missing_offset", "stale", "unsupported_unit"]


def test_timezones_normalize_to_utc():
    record = run([obs(event="2026-12-01T05:59:00-06:00")])["records"][0]
    assert record["event_time"] == "2026-12-01T11:59:00+00:00"
    assert record["status"] == "MAPPED"


@pytest.mark.parametrize("second", [obs(1), obs(1, vessel_offset_m=21.0)], ids=["same", "conflict"])
def test_duplicate_source_sequence_invalidates_the_window(second):
    window = run([obs(1), second])
    assert window["window_status"] == "INVALID"
    assert [r["status"] for r in window["records"]] == ["INVALID", "INVALID"]
    assert all("duplicate_sequence" in r["reasons"] for r in window["records"])


def test_every_record_appears_once_and_order_does_not_matter():
    items = [obs(3, event="2026-12-01T11:59:10+00:00"), obs(1), obs(2, unit="ft"),
             obs(4, vessel_offset_m=None)]
    digests = set()
    for perm in itertools.permutations(items):
        window = run(list(perm))
        assert len(window["records"]) == 4
        digests.add(window["window_sha256"])
    assert len(digests) == 1
    assert [r["sequence"] for r in run(items)["records"]] == [1, 2, 4, 3]


@pytest.mark.parametrize("change", [
    lambda o: o.update(vessel_offset_m=20.5), lambda o: o.update(quality="bad"),
    lambda o: o.update(event_time="2026-12-01T11:59:01+00:00"), lambda o: o.update(sequence=9)])
def test_any_input_change_changes_the_digest(change):
    base = run([obs()])["window_sha256"]
    changed = obs()
    change(changed)
    assert run([changed])["window_sha256"] != base
    assert run([obs()], max_age_s=121)["window_sha256"] != base
    assert run([obs()], evaluation_time="2026-12-01T12:00:01+00:00")["window_sha256"] != base


@pytest.mark.parametrize("kwargs", [
    {"max_age_s": -1}, {"max_age_s": math.inf}, {"max_age_s": True},
    {"evaluation_time": "2026-12-01T12:00:00"},
    {"crosswalk": [dict(TUPLE), dict(TUPLE)]},
    {"crosswalk": [dict(TUPLE, host_sha256="XYZ")]},
    {"crosswalk": [{k: v for k, v in TUPLE.items() if k != "case_id"}]},
])
def test_invalid_policy_raises(kwargs):
    with pytest.raises(ValueError):
        run([obs()], **kwargs)


def test_inputs_are_not_mutated():
    items = [obs(1), obs(2, unit="ft")]
    saved = copy.deepcopy(items)
    run(items)
    assert items == saved
