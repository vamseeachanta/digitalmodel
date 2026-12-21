"""Issue #4274 item 8: the general VIV screen names the direction it checks.

The default band [4, 8] is the cross-flow band of ``LOCK_IN_RANGES``. At
V_r = 2 the member sits inside the in-line band [1, 3.5], so a "safe" verdict
from the default screen clears cross-flow lock-in only.
"""

import pytest

from digitalmodel.viv_analysis import (
    LOCK_IN_RANGES,
    STEEL_CARBON,
    BoundaryCondition,
    TubularMember,
    VIVScreening,
)


@pytest.fixture
def member():
    return TubularMember(
        name="Riser",
        length=50.0,
        outer_diameter=0.5,
        wall_thickness=0.025,
        material=STEEL_CARBON,
        boundary_condition=BoundaryCondition.PINNED_PINNED,
    )


def _current_at_vr(screen, member, vr):
    return screen.critical_current_velocity(member, mode=1, vr_target=vr)


def test_default_screen_is_labelled_cross_flow(member):
    screen = VIVScreening()
    result = screen.screen_member(member, _current_at_vr(screen, member, 2.0))

    assert result.reduced_velocity == pytest.approx(2.0)
    assert result.lock_in_status == "safe"
    assert result.details["vr_range"] == LOCK_IN_RANGES["cross_flow"]
    assert result.details["direction"] == "cross-flow"


def test_in_line_band_is_labelled_in_line(member):
    screen = VIVScreening()
    vr_min, vr_max = LOCK_IN_RANGES["in_line"]
    result = screen.screen_member(
        member, _current_at_vr(screen, member, 2.0), vr_min=vr_min, vr_max=vr_max
    )

    assert result.lock_in_status == "lock-in"
    assert result.details["direction"] == "in-line"


def test_caller_band_is_not_given_a_direction(member):
    screen = VIVScreening()
    result = screen.screen_member(
        member, _current_at_vr(screen, member, 6.0), vr_min=5.0, vr_max=7.0
    )

    assert result.details["direction"] == "unspecified (caller band)"


def test_design_code_docstring_does_not_claim_band_selection():
    doc = VIVScreening.__doc__
    assert "cross-flow" in doc.lower()
    assert "does not select the band" in doc


def test_clear_verdict_names_unscreened_in_line_band(member):
    # Remaining gap of item 8: at V_r = 2 (inside the in-line band [1, 3.5])
    # the default cross-flow screen must not read as an unqualified clearance.
    screen = VIVScreening()
    result = screen.screen_member(member, _current_at_vr(screen, member, 2.0))

    assert result.lock_in_status == "safe"
    assert "cross-flow" in result.recommendation
    assert "in-line" in result.recommendation
    assert "not screened" in result.recommendation


def test_in_line_verdict_names_unscreened_cross_flow_band(member):
    screen = VIVScreening()
    vr_min, vr_max = LOCK_IN_RANGES["in_line"]
    result = screen.screen_member(
        member, _current_at_vr(screen, member, 6.0), vr_min=vr_min, vr_max=vr_max
    )

    assert result.lock_in_status == "safe"
    assert "in-line" in result.recommendation
    assert "cross-flow lock-in not screened" in result.recommendation
