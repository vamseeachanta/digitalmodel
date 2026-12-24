"""Jumper installation status refuses undefined phase utilisations (c124 audit).

Before the fix, ``max()`` dropped a NaN that was not the first value, so a
failed phase left the overall status at GO; an empty set and a negative
utilisation (negative crane SWL) also read GO.
"""

import math

import pytest

from digitalmodel.installation.jumper_installation import calculations as jc


@pytest.mark.parametrize("utils", [
    {},
    {"lift_off": 0.5, "lowering": math.nan},
    {"lowering": math.nan, "lift_off": 0.5},
    {"lift_off": -0.0027, "lowering": 0.1},
    {"lift_off": 0.5, "lowering": math.inf},
    {"lift_off": True},
])
def test_undefined_phase_utilisation_is_refused(utils):
    with pytest.raises((ValueError, TypeError)):
        jc.status_from_utils(utils)


def test_valid_statuses_are_unchanged():
    assert jc.status_from_utils({"a": 0.0, "b": 0.5}) == "GO"
    assert jc.status_from_utils({"a": 0.85, "b": 0.5}) == "MARGINAL"
    assert jc.status_from_utils({"a": 1.0}) == "MARGINAL"
    assert jc.status_from_utils({"a": 1.01}) == "NO_GO"
