"""Move-off kinematics with explicit synthetic inputs and fail-closed criteria."""

import math

import pytest
from pydantic import ValidationError

from digitalmodel.foam_system.sizing import Citation
from digitalmodel.technical_safety.criteria import (
    CitedValue,
    EditionCriteria,
    get_criteria,
)
from digitalmodel.technical_safety.move_off import MoveOffInputs, screen_move_off

SPEED_BASIS = Citation("Synthetic scenario", "1", "assumed transit speed")


def criteria(distance=150.0, time=600.0, edition="test-A", keys=None):
    citation = Citation("Synthetic screening basis", edition, "arithmetic fixture")
    values = {
        "move_off_distance": CitedValue(value=distance, unit="m", citation=citation),
        "move_off_time": CitedValue(value=time, unit="s", citation=citation),
    }
    if keys is not None:
        values = {k: v for k, v in values.items() if k in keys}
    return EditionCriteria(
        standard=citation.standard, edition=edition, status="project", values=values
    )


def inputs(**changes):
    return MoveOffInputs(
        **(
            dict(release_time_s=300.0, transit_speed_m_s=0.5, speed_citation=SPEED_BASIS)
            | changes
        )
    )


def test_hand_case_exactly_at_limit():
    # t_reach = 300 + 150 / 0.5 = 600 s = required time; d(600) = 300 * 0.5 = 150 m.
    result = screen_move_off(inputs(), criteria())
    assert result.time_to_reach_s == pytest.approx(600.0)
    assert result.distance_at_required_time_m == pytest.approx(150.0)
    assert result.within_required_time
    assert result.time_margin_s == pytest.approx(0.0)
    assert result.required_average_speed_m_s == pytest.approx(0.5)
    assert result.inputs.speed_citation == SPEED_BASIS
    assert result.required_time.citation.edition == "test-A"


def test_slower_unit_fails_and_reports_shortfall():
    # v = 0.4 m/s: t_reach = 300 + 375 = 675 s > 600 s; d(600) = 120 m.
    result = screen_move_off(inputs(transit_speed_m_s=0.4), criteria())
    assert not result.within_required_time
    assert result.time_margin_s == pytest.approx(-75.0)
    assert result.distance_at_required_time_m == pytest.approx(120.0)


def test_release_longer_than_required_time():
    result = screen_move_off(inputs(release_time_s=700.0), criteria())
    assert not result.within_required_time
    assert result.distance_at_required_time_m == 0.0
    assert math.isinf(result.required_average_speed_m_s)


def test_field_units():
    # NIST SP 811 B.8: 1 knot = 1852/3600 m/s, 1 min = 60 s.
    # 5 min release, 1 knot: t_reach = 300 + 150 / 0.51444... = 591.6 s.
    converted = MoveOffInputs.from_units(
        release_time=5.0,
        time_unit="minute",
        transit_speed=1.0,
        speed_unit="knot",
        speed_citation=SPEED_BASIS,
    )
    assert converted.release_time_s == pytest.approx(300.0)
    assert converted.transit_speed_m_s == pytest.approx(1852.0 / 3600.0)
    result = screen_move_off(converted, criteria())
    assert result.time_to_reach_s == pytest.approx(300.0 + 150.0 * 3600.0 / 1852.0)
    assert result.within_required_time
    feet = MoveOffInputs.from_units(
        release_time=0.0,
        time_unit="s",
        transit_speed=1.0,
        speed_unit="ft/s",
        speed_citation=SPEED_BASIS,
    )
    assert feet.transit_speed_m_s == pytest.approx(0.3048)


@pytest.mark.parametrize(
    "kwargs",
    [
        dict(time_unit="hour"),
        dict(speed_unit="mph"),
        dict(release_time="5"),
        dict(transit_speed=True),
    ],
)
def test_ambiguous_or_coercible_units_refused(kwargs):
    args = dict(
        release_time=5.0,
        time_unit="minute",
        transit_speed=1.0,
        speed_unit="knot",
        speed_citation=SPEED_BASIS,
    ) | kwargs
    with pytest.raises((ValueError, ValidationError)):
        MoveOffInputs.from_units(**args)


@pytest.mark.parametrize(
    "changes",
    [
        dict(transit_speed_m_s=0.0),
        dict(transit_speed_m_s=-1.0),
        dict(release_time_s=-1.0),
        dict(release_time_s=math.nan),
        dict(transit_speed_m_s=math.inf),
    ],
)
def test_invalid_inputs_refused(changes):
    with pytest.raises((ValueError, ValidationError)):
        inputs(**changes)


def test_switching_edition_changes_requirement():
    strict = screen_move_off(inputs(), criteria(time=500.0, edition="test-B"))
    assert not strict.within_required_time
    assert strict.required_time.citation.edition == "test-B"


def test_missing_criterion_refused():
    with pytest.raises(ValueError, match="move_off_time"):
        screen_move_off(inputs(), criteria(keys={"move_off_distance"}))


def test_wrong_unit_refused():
    citation = Citation("Synthetic screening basis", "test-A", "fixture")
    with pytest.raises(ValueError, match="unit"):
        EditionCriteria(
            standard=citation.standard,
            edition="test-A",
            status="project",
            values={
                "move_off_time": CitedValue(value=10.0, unit="m", citation=citation)
            },
        )


def test_historical_criteria_require_opt_in():
    historical = get_criteria("s_dp_001_1996_rev2")
    with pytest.raises(ValueError, match="superseded"):
        screen_move_off(inputs(), historical)
    result = screen_move_off(inputs(), historical, allow_test_criteria=True)
    assert result.required_distance.value == 150.0
    assert result.required_time.value == 600.0
    assert result.required_time.citation.clause == "12.7; 12.5 item 6"


def test_reject_duration_as_time():
    import numpy as np

    with pytest.raises(ValueError, match="value"):
        criteria(time=np.timedelta64(600, "s").astype("timedelta64[ns]"))


def test_reject_boolean_speed():
    import numpy as np

    with pytest.raises(ValueError, match="transit_speed_m_s"):
        inputs(transit_speed_m_s=np.bool_(True))


@pytest.mark.parametrize("speed", [-0.5, 0])
def test_revalidate_updated_speed(speed):
    with pytest.raises(ValueError, match="transit_speed_m_s"):
        screen_move_off(inputs().model_copy(update={"transit_speed_m_s": speed}), criteria())


def test_revalidate_updated_criterion():
    original = criteria()
    values = dict(original.values)
    values["move_off_time"] = values["move_off_time"].model_copy(update={"value": -1})
    with pytest.raises(ValueError, match="value"):
        screen_move_off(inputs(), original.model_copy(update={"values": values}))
