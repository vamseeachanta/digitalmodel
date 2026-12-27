"""Limit search and lay table with a fake model; no solver or licence is needed."""

import pytest

from digitalmodel.installation.pipelay.ils.criteria import Check
from digitalmodel.installation.pipelay.lay_table import (
    LayLimitError,
    find_limits,
    lay_table,
)


def fake(position):
    """Passes for 10 <= position <= 30: a lower and an upper criterion."""
    return [Check("lower", 10.0, position, "m"), Check("upper", position, 30.0, "m")], {
        "double": 2 * position}


def test_limits_bracket_the_passing_band():
    limits = find_limits(fake, 20.0, 4.0)
    assert limits.near.position_m == 12.0
    assert limits.beyond_near.position_m == 8.0
    assert limits.beyond_near.failed == ("lower",)
    assert limits.far.position_m == 28.0
    assert limits.beyond_far.failed == ("upper",)


def test_table_is_evenly_spaced_between_limits_and_carries_values():
    rows = lay_table(fake, find_limits(fake, 20.0, 4.0), 5)
    assert [r.position_m for r in rows] == [12.0, 16.0, 20.0, 24.0, 28.0]
    assert all(r.passes for r in rows)
    assert rows[0].values["double"] == 24.0
    assert rows[-1].governing.name == "upper"


def test_failing_base_case_stops_the_run():
    with pytest.raises(LayLimitError, match="base case at 40.000 m fails its own criteria: upper"):
        find_limits(fake, 40.0, 1.0)


def test_solver_that_does_not_converge_stops_the_run():
    def flaky(position):
        if position > 25:
            raise RuntimeError("static solve diverged")
        return fake(position)

    with pytest.raises(LayLimitError, match="at 26.000 m did not converge: static solve diverged"):
        find_limits(flaky, 20.0, 2.0)


def test_no_limit_within_the_step_budget_stops_the_run():
    def always(position):
        return [Check("never", 0.0, 1.0, "-")], {}

    with pytest.raises(LayLimitError, match="no near limit within 3 steps"):
        find_limits(always, 20.0, 1.0, max_steps=3)


@pytest.mark.parametrize("step", [0.0, -1.0, float("nan")])
def test_step_must_be_positive(step):
    with pytest.raises(ValueError):
        find_limits(fake, 20.0, step)


@pytest.mark.parametrize("limit", [-300, 0, float("inf"), float("nan")])
def test_review_invalid_solver_limit(limit):
    from digitalmodel.installation.pipelay.lay_table import evaluate_row

    with pytest.raises((ValueError, LayLimitError)):
        evaluate_row(lambda x: ([Check("T", 350, limit, "kN")], {}), 170)


def test_review_empty_row():
    from digitalmodel.installation.pipelay.lay_table import LayRow

    with pytest.raises((ValueError, LayLimitError)):
        LayRow(170, ())
