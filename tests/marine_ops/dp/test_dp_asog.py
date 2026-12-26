"""ASOG table and position-reference checks (#3832)."""

import math

import pytest

from digitalmodel.marine_ops.dp_asog import (
    AsogLimit,
    PositionReference,
    evaluate_asog,
    shared_failure_modes,
)
from digitalmodel.marine_ops.dp_capability import (
    Thruster,
    failure_groups,
    worst_case_failure_polar,
)

_ACTIONS = {"advisory": "inform", "yellow": "stop and prepare to disconnect", "red": "disconnect"}


def _limits():
    # Synthetic operator limits, not recommended values.
    return [
        AsogLimit("wind", "m/s", 15.0, 20.0, 25.0, _ACTIONS),
        AsogLimit("position error", "m", 2.0, 3.0, 5.0, _ACTIONS),
        AsogLimit("references on line", "-", 2.0, 1.0, 0.0, _ACTIONS, rising=False),
    ]


def test_all_green():
    result = evaluate_asog(_limits(), {"wind": 10.0, "position error": 1.0, "references on line": 3})
    assert result.status == "green" and result.governing == ()


def test_governing_status_and_action():
    result = evaluate_asog(_limits(), {"wind": 20.0, "position error": 2.5, "references on line": 2})
    statuses = {row[0]: row[3] for row in result.rows}
    # Thresholds are inclusive: wind 20 = yellow limit; 2 references = advisory limit (falling).
    assert statuses == {"wind": "yellow", "position error": "advisory", "references on line": "advisory"}
    assert result.status == "yellow" and result.governing == ("wind",)
    assert result.rows[0][4] == "stop and prepare to disconnect"


def test_falling_parameter_reaches_red():
    result = evaluate_asog(_limits(), {"wind": 0.0, "position error": 0.0, "references on line": 0})
    assert result.status == "red" and result.governing == ("references on line",)


@pytest.mark.parametrize("kwargs", [
    dict(advisory=20.0, yellow=15.0, red=25.0),
    dict(actions={"advisory": "a", "yellow": "b"}),
    dict(actions={**_ACTIONS, "blue": "x"}),
    dict(red=math.inf),
])
def test_invalid_limit(kwargs):
    base = dict(parameter="wind", unit="m/s", advisory=15.0, yellow=20.0, red=25.0, actions=_ACTIONS)
    with pytest.raises(ValueError):
        AsogLimit(**{**base, **kwargs})


def test_missing_reading_and_bad_reading():
    with pytest.raises(ValueError):
        evaluate_asog(_limits(), {"wind": 10.0})
    with pytest.raises(ValueError):
        evaluate_asog(_limits(), {"wind": math.nan, "position error": 1.0, "references on line": 3})


def test_shared_failure_modes():
    refs = [
        PositionReference("DGNSS 1", "DGNSS", frozenset({"GNSS constellation", "UPS 1"})),
        PositionReference("DGNSS 2", "DGNSS", frozenset({"GNSS constellation", "UPS 2"})),
        PositionReference("HPR", "hydroacoustic", frozenset({"UPS 1", "transceiver"})),
        PositionReference("Laser", "laser", frozenset({"UPS 3"})),
    ]
    pairs = shared_failure_modes(refs)
    assert pairs == [
        ("DGNSS 1", "DGNSS 2", ("GNSS constellation",)),
        ("DGNSS 1", "HPR", ("UPS 1",)),
    ]


def test_redundancy_groups_feed_worst_case_failure():
    # Two switchboards, each feeding one bow and one stern azimuth (diagonal split).
    # Loss of either leaves a diagonal pair: 2 x 100 kN = 200 kN in surge.
    thrusters = [
        Thruster("T1", 30, 10, 100.0, redundancy_group="SWBD A"),
        Thruster("T2", 30, -10, 100.0, redundancy_group="SWBD B"),
        Thruster("T3", -30, 10, 100.0, redundancy_group="SWBD B"),
        Thruster("T4", -30, -10, 100.0, redundancy_group="SWBD A"),
    ]
    groups = failure_groups(thrusters)
    assert groups == {"SWBD A": ["T1", "T4"], "SWBD B": ["T2", "T3"]}
    ((point, _),) = worst_case_failure_polar(thrusters, groups, [0.0], lambda h: (1.0, 0.0, 0.0))
    assert point.level == pytest.approx(200.0, rel=1e-9)


def test_failure_groups_need_a_group():
    with pytest.raises(ValueError):
        failure_groups([Thruster("T1", 0.0, 0.0, 1.0)])
