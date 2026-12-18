"""Deck clearance with a supplied heave; neutral illustrative inputs."""

from math import inf, isclose, nan

import pytest

from digitalmodel.drilling_riser.motion_clearance import (
    DeckClearanceInput,
    deck_clearance_with_heave,
)

REL = 1e-12


def test_upward_heave_raises_clearance():
    # (32 + 2.25) - 16 - 11 = 7.25; margin 7.25 - 0.8.
    result = deck_clearance_with_heave(DeckClearanceInput(32.0, 16.0, 11.0, 2.25, 0.8, "keel"))
    assert isclose(result.clearance_m, 7.25, rel_tol=REL)
    assert isclose(result.margin_m, 6.45, rel_tol=REL)
    assert result.meets_required_clearance
    assert result.datum == "keel"


def test_downward_heave_and_negative_clearance_retained():
    result = deck_clearance_with_heave(DeckClearanceInput(32.0, 16.0, 18.0, -2.25, 1.0, "keel"))
    assert isclose(result.clearance_m, 32.0 - 2.25 - 16.0 - 18.0, rel_tol=REL)
    assert not result.meets_required_clearance


def test_zero_crest_and_heave_gives_deck_height_above_water():
    result = deck_clearance_with_heave(DeckClearanceInput(25.0, 14.0, 0.0, 0.0, 0.0, "keel"))
    assert isclose(result.clearance_m, 11.0, rel_tol=REL)


@pytest.mark.parametrize("heave", [nan, inf, True, None])
def test_rejects_invalid_heave(heave):
    with pytest.raises(ValueError):
        deck_clearance_with_heave(DeckClearanceInput(32.0, 16.0, 11.0, heave, 0.8, "keel"))


@pytest.mark.parametrize("data", [
    DeckClearanceInput(32.0, 16.0, -1.0, 0.0, 0.8, "keel"),
    DeckClearanceInput(32.0, 16.0, 11.0, 0.0, -0.8, "keel"),
    DeckClearanceInput(32.0, 16.0, 11.0, 0.0, 0.8, " "),
    DeckClearanceInput(nan, 16.0, 11.0, 0.0, 0.8, "keel"),
])
def test_rejects_invalid_basis(data):
    with pytest.raises(ValueError):
        deck_clearance_with_heave(data)
