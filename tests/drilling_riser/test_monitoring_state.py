# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""State derivation over caller-supplied synthetic inputs (#1622); not qualified.

Synthetic 2-axis envelope: offset nodes 0, 10, 20 m and current nodes 0, 1 m/s;
response (deg) = offset/10 + 2*current, so node values are 0, 1, 2 at current 0
and 2, 3, 4 at current 1. Limit 3.5 deg, watch 2.5 deg. Between nodes the
lookup takes the maximum over the enclosing nodes; nothing is interpolated.
"""

import copy
import itertools

import pytest

from digitalmodel.drilling_riser.monitoring_replay import _digest, append_records, restore_checkpoint
from digitalmodel.drilling_riser.monitoring_state import derive_record

IDENTITY = {"stream_id": "synthetic-stream", "baseline_sha256": "a" * 64,
            "motion_boundary_version": "synthetic-v1", "motion_boundary_sha256": "c" * 64}
CRITERION = {"id": "synthetic-limit", "citation": "synthetic reference",
             "limit": {"value": 3.5, "unit": "deg"}, "watch": {"value": 2.5, "unit": "deg"}}


def envelope(gaps=(), drop=()):
    cells = []
    for offset, current in itertools.product((0, 10, 20), (0, 1)):
        if (offset, current) in drop:
            continue
        value = None if (offset, current) in gaps else offset / 10 + 2 * current
        cells.append({"node": [offset, current], "response": value})
    env = {"version": "synthetic-env-1", "response_unit": "deg", "cells": cells,
           "axes": [{"name": "offset", "unit": "m", "nodes": [0, 10, 20]},
                    {"name": "current", "unit": "m/s", "nodes": [0, 1]}]}
    return dict(env, sha256=_digest(env))


def query(offset, current):
    return {"offset": {"value": offset, "unit": "m"}, "current": {"value": current, "unit": "m/s"}}


def derive(q=None, quality="ok", env=None, criterion=None, correction=None, ordinal=0):
    return derive_record(identity=IDENTITY, ordinal=ordinal,
                         window={"sha256": "b" * 64, "quality": quality},
                         envelope=env or envelope(), query=q or query(0, 0),
                         criterion=criterion or CRITERION, correction=correction)


def correction(value, lower=0.0, upper=10.0):
    return {"model_version": "synthetic-corr-1", "corrected": {"value": value, "unit": "deg"},
            "reviewed_bounds": {"lower": {"value": lower, "unit": "deg"},
                                "upper": {"value": upper, "unit": "deg"}}}


@pytest.mark.parametrize("q,state,margin", [
    (query(10, 0), "NORMAL", 2.5),        # on node: 1
    (query(15, 0), "NORMAL", 1.5),        # between: max(1, 2) = 2, not 1.5
    (query(5, 0.5), "WATCH", 0.5),        # max over (0,0),(0,1),(10,0),(10,1) = 3
    (query(20, 0.5), "ALARM", -0.5),      # max(2, 4) = 4
    (query(15, 1), "ALARM", -0.5),        # max(3, 4) = 4
])
def test_computed_states_use_the_enclosing_node_maximum(q, state, margin):
    record = derive(q)
    assert record["state"] == state
    assert record["margin"] == {"value": pytest.approx(margin), "unit": "deg"}
    assert record["envelope_query"] == q
    assert record["criterion"] == {"id": "synthetic-limit", "citation": "synthetic reference"}
    assert record["correction_model_version"] == "uncorrected"
    assert record["qualification"] == "synthetic_unverified"


def test_exact_limit_is_alarm_and_exact_watch_is_watch():
    assert derive(query(10, 1))["state"] == "WATCH"  # 3 > watch 2.5
    at_watch = dict(CRITERION, watch={"value": 3, "unit": "deg"}, limit={"value": 4, "unit": "deg"})
    assert derive(query(10, 1), criterion=at_watch)["state"] == "WATCH"
    assert derive(query(20, 1), criterion=at_watch)["state"] == "ALARM"


def test_margin_may_lie_outside_the_sampled_range():
    big = dict(CRITERION, limit={"value": 10, "unit": "deg"}, watch={"value": 9, "unit": "deg"})
    assert derive(query(20, 0), criterion=big)["margin"]["value"] == 8


@pytest.mark.parametrize("q", [query(-1, 0), query(21, 0), query(10, -0.1), query(10, 1.5)])
def test_out_of_domain_is_never_clamped(q):
    record = derive(q)
    assert record["state"] == "OUT_OF_DOMAIN"
    assert record["margin"] is None
    assert record["envelope_query"] == q


def test_enclosing_gap_is_uncomputed_and_other_gaps_are_not():
    assert derive(query(15, 0.5), env=envelope(gaps={(20, 1)}))["state"] == "UNCOMPUTED"
    assert derive(query(15, 0.5), env=envelope(drop={(10, 0)}))["state"] == "UNCOMPUTED"
    record = derive(query(15, 0.5), env=envelope(gaps={(0, 0)}))
    assert record["state"] == "ALARM"


@pytest.mark.parametrize("quality,state", [("stale", "STALE"), ("invalid", "INVALID")])
def test_window_quality_takes_precedence(quality, state):
    record = derive(query(10, 0), quality=quality)
    assert record["state"] == state
    assert record["margin"] is None
    assert record["envelope_query"] == query(10, 0)


@pytest.mark.parametrize("q", [
    query(float("nan"), 0), query(True, 0), query("10", 0),
    {"offset": {"value": 10, "unit": "ft"}, "current": {"value": 0, "unit": "m/s"}},
    {"offset": {"value": 10, "unit": "m"}},
    dict(query(10, 0), heading={"value": 0, "unit": "deg"}),
])
def test_invalid_query_gives_invalid_with_null_query(q):
    record = derive(q)
    assert record["state"] == "INVALID"
    assert record["envelope_query"] is None and record["margin"] is None


@pytest.mark.parametrize("value,state,decision", [
    (0.5, "NORMAL", 1.0),   # below raw: does not lower the response
    (3.0, "WATCH", 3.0),    # above raw: raises it
])
def test_correction_can_raise_but_never_lower(value, state, decision):
    record = derive(query(10, 0), correction=correction(value))
    assert record["state"] == state
    assert record["margin"]["value"] == pytest.approx(3.5 - decision)
    assert record["correction_model_version"] == "synthetic-corr-1"
    assert record["criterion"] == {"id": "synthetic-limit", "citation": "synthetic reference"}


def test_correction_outside_reviewed_bounds_is_invalid_not_clamped():
    record = derive(query(10, 0), correction=correction(3.0, upper=2.0))
    assert record["state"] == "INVALID"
    assert record["margin"] is None


@pytest.mark.parametrize("change", [
    lambda e: e.update(sha256="0" * 64),
    lambda e: e["cells"].append(dict(e["cells"][0])),
    lambda e: e["axes"][0].update(nodes=[0, 20, 10]),
    lambda e: e["cells"][0].update(node=[5, 0]),
    lambda e: e["cells"][0].update(response=float("inf")),
    lambda e: e.update(response_unit="rad"),
], ids=["digest", "duplicate-cell", "non-increasing", "off-grid-cell", "nonfinite", "unit"])
def test_malformed_envelope_raises(change):
    env = envelope()
    change(env)
    if env["sha256"] != "0" * 64:
        try:  # keep each change's own defect, not a digest mismatch
            env["sha256"] = _digest({k: v for k, v in env.items() if k != "sha256"})
        except ValueError:
            pass  # a nonfinite response cannot even be digested
    with pytest.raises(ValueError):
        derive(query(10, 0), env=env)


@pytest.mark.parametrize("criterion", [
    dict(CRITERION, watch={"value": 4, "unit": "deg"}),
    dict(CRITERION, limit={"value": 3.5, "unit": "rad"}),
    dict(CRITERION, limit={"value": True, "unit": "deg"}),
    {k: v for k, v in CRITERION.items() if k != "citation"},
])
def test_malformed_criterion_raises(criterion):
    with pytest.raises(ValueError):
        derive(query(10, 0), criterion=criterion)


def test_unknown_window_quality_raises():
    with pytest.raises(ValueError):
        derive(query(10, 0), quality="unknown")


def test_margin_overflow_raises_without_a_record():
    huge = dict(CRITERION, limit={"value": 1.7e308, "unit": "deg"}, watch={"value": 1e308, "unit": "deg"})
    env = envelope()
    for cell in env["cells"]:
        cell["response"] = -1.7e308
    env["sha256"] = _digest({k: v for k, v in env.items() if k != "sha256"})
    with pytest.raises(ValueError):
        derive(query(10, 0), env=env, criterion=huge)


def test_inputs_are_not_mutated_and_output_is_deterministic():
    env, q, crit, corr = envelope(), query(15, 0.5), copy.deepcopy(CRITERION), correction(1.0)
    saved = copy.deepcopy((env, q, crit, corr))
    first = derive(q, env=env, criterion=crit, correction=corr)
    assert (env, q, crit, corr) == saved
    assert _digest(first) == _digest(derive(q, env=env, criterion=crit, correction=corr))


def test_records_compose_with_the_replay_journal_for_every_split():
    inputs = [dict(q=query(10, 0)), dict(q=query(5, 0.5)), dict(q=query(20, 0.5)),
              dict(q=query(21, 0)), dict(q=query(10, 0), quality="stale"),
              dict(q=query(10, 0), quality="invalid"),
              dict(q=query(15, 0.5), env=envelope(gaps={(20, 1)}))]
    records = [derive(ordinal=i, **kw) for i, kw in enumerate(inputs)]
    assert [r["state"] for r in records] == [
        "NORMAL", "WATCH", "ALARM", "OUT_OF_DOMAIN", "STALE", "INVALID", "UNCOMPUTED"]
    checkpoint, events = append_records(None, records)
    assert [e["record"] for e in events] == records
    for split in range(len(records) + 1):
        first, left = append_records(None, records[:split])
        restored = restore_checkpoint(first)
        restored.pop("sha256")
        final, right = append_records(first, records[split:])
        assert final == checkpoint
        assert left + right == events
