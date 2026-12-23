"""Joining-alignment screen for two floating hull parts (#5868, step 3).

Comparator class: closed-form. Expected values are worked by hand from linear
draught interpolation between the marks and (b / 2) * tan(heel), not read back
from the module.
"""

import math

import numpy as np
import pytest

from digitalmodel.naval_architecture.joining_alignment import (
    FloatingPart,
    screen_joint_alignment,
)


def _aft():
    # Joint at its forward mark: keel 6.4 m below the water at the joint.
    return FloatingPart(draft_aft_m=6.0, draft_fwd_m=6.4, mark_span_m=80.0,
                        joint_from_aft_mark_m=80.0, heel_deg=0.0)


def _block():
    # Joint at its aft mark: keel 6.3 m below the water at the joint.
    return FloatingPart(draft_aft_m=6.3, draft_fwd_m=6.3, mark_span_m=40.0,
                        joint_from_aft_mark_m=0.0, heel_deg=0.0)


def test_centreline_step_is_draught_difference_at_joint():
    r = screen_joint_alignment(_aft(), _block(), half_breadth_m=14.0,
                               depth_m=20.0, tolerance_m=0.05)
    # Keel of the aft part sits 6.4 m down, the block's 6.3 m down: step 0.1 m.
    assert r.step_centreline_m == pytest.approx(0.1)
    assert r.max_step_m == pytest.approx(0.1)
    assert r.within_tolerance is False


def test_trim_mismatch_opens_the_joint_over_the_depth():
    r = screen_joint_alignment(_aft(), _block(), half_breadth_m=14.0,
                               depth_m=20.0, tolerance_m=0.2)
    # Aft part trims by the head 0.4 m over 80 m; block on even keel.
    expected = math.atan(0.4 / 80.0)
    assert r.trim_mismatch_rad == pytest.approx(expected)
    assert r.face_opening_m == pytest.approx(20.0 * math.tan(expected))
    assert r.within_tolerance is True


def test_heel_difference_adds_at_the_bilges():
    aft = FloatingPart(6.3, 6.3, 80.0, 80.0, heel_deg=0.5)
    blk = FloatingPart(6.3, 6.3, 40.0, 0.0, heel_deg=-0.5)
    r = screen_joint_alignment(aft, blk, half_breadth_m=14.0, depth_m=20.0,
                               tolerance_m=0.05)
    t = math.tan(math.radians(0.5))
    # Starboard-down heel lowers the aft part's starboard bilge by 14 tan(0.5 deg)
    # and raises the block's by the same: step 2 * 14 * tan(0.5 deg) = 0.2444 m.
    assert r.step_centreline_m == pytest.approx(0.0)
    assert r.step_starboard_m == pytest.approx(2 * 14.0 * t)
    assert r.step_port_m == pytest.approx(-2 * 14.0 * t)
    assert r.max_step_m == pytest.approx(2 * 14.0 * t)
    assert r.within_tolerance is False


def test_draught_extrapolates_beyond_the_marks():
    p = FloatingPart(5.0, 6.0, 100.0, 120.0)
    assert p.draft_at_joint_m == pytest.approx(6.2)


def test_numpy_integer_inputs_are_accepted():
    p = FloatingPart(np.int32(6), np.int32(6), np.int32(80), np.int64(80))
    r = screen_joint_alignment(p, p, half_breadth_m=np.int32(14),
                               depth_m=np.int32(20), tolerance_m=0.01)
    assert r.max_step_m == pytest.approx(0.0)
    assert r.within_tolerance is True


@pytest.mark.parametrize("bad", [float("nan"), float("inf"), True, None])
def test_non_finite_or_non_numeric_part_input_is_rejected(bad):
    with pytest.raises(ValueError):
        FloatingPart(bad, 6.0, 80.0, 80.0)


@pytest.mark.parametrize("field", ["half_breadth_m", "depth_m", "tolerance_m"])
@pytest.mark.parametrize("bad", [float("nan"), 0.0, -1.0])
def test_bad_screen_inputs_are_rejected(field, bad):
    kw = dict(half_breadth_m=14.0, depth_m=20.0, tolerance_m=0.05)
    kw[field] = bad
    with pytest.raises(ValueError):
        screen_joint_alignment(_aft(), _block(), **kw)


def test_heel_beyond_screen_range_is_rejected():
    with pytest.raises(ValueError):
        FloatingPart(6.0, 6.0, 80.0, 80.0, heel_deg=15.0)


def test_zero_mark_span_is_rejected():
    with pytest.raises(ValueError):
        FloatingPart(6.0, 6.0, 0.0, 0.0)


# After-merge read of #6036, point 1: the face opening is undefined at a trim
# mismatch of 90 degrees; beyond 90 degrees tan() went negative, giving a
# negative opening that could pass the screen. Both now raise.

@pytest.mark.parametrize("fwd_b", [4.0, np.int64(4)])
def test_opposing_trims_beyond_90_deg_are_rejected(fwd_b):
    # Slopes +2 and -2, both joint draughts 6 m: atan 2 + atan 2 = 126.87 deg.
    # tan(126.87 deg) = 4 / (1 - 4) = -4/3; opening 20 * (-4/3) = -26.67 m
    # would pass at 0.05 m.
    with pytest.raises(ValueError, match="90"):
        screen_joint_alignment(FloatingPart(4.0, 6.0, 1.0, 1.0),
                               FloatingPart(6.0, fwd_b, 1.0, 0.0),
                               half_breadth_m=14.0, depth_m=20.0, tolerance_m=0.05)


def test_trim_mismatch_of_exactly_90_deg_is_rejected():
    # Slopes +1 and -1: atan 1 - atan(-1) = 45 + 45 = 90 deg, tan is singular.
    with pytest.raises(ValueError, match="90"):
        screen_joint_alignment(FloatingPart(5.0, 6.0, 1.0, 1.0),
                               FloatingPart(6.0, 5.0, 1.0, 0.0),
                               half_breadth_m=14.0, depth_m=20.0, tolerance_m=0.05)


def test_trim_mismatch_of_90_deg_from_decimal_draughts_is_rejected():
    # Round 2, point 1: draughts 5.9/6.0 and 6.0/5.9 over 0.1 m give slopes +1
    # and -1 in decimal, but +-0.9999999999999964 in binary, a mismatch 3.55e-15
    # rad under pi/2 and an opening of 5.5e15 m. Rounding must not hide the 90 deg.
    a = FloatingPart(5.9, 6.0, 0.1, 0.1)
    b = FloatingPart(6.0, 5.9, 0.1, 0.0)
    with pytest.raises(ValueError, match="90"):
        screen_joint_alignment(a, b, half_breadth_m=14, depth_m=20, tolerance_m=0.05)


def test_trim_mismatch_1e_6_rad_under_90_deg_still_gives_an_opening():
    # Slopes +1 and -0.999998: tan(mismatch) = 1.999998 / 0.000002 = 999,999,
    # about 1e-6 rad under 90 deg, well outside the 1e-9 rad rounding band.
    # Opening 20 * 999,999 = 19,999,980 m.
    r = screen_joint_alignment(FloatingPart(5.0, 6.0, 1.0, 1.0),
                               FloatingPart(6.0, 5.000002, 1.0, 0.0),
                               half_breadth_m=14.0, depth_m=20.0, tolerance_m=0.05)
    assert r.face_opening_m == pytest.approx(19_999_980.0, rel=1e-6)
    assert r.within_tolerance is False


def test_trim_mismatch_just_under_90_deg_gives_a_large_positive_opening():
    # Slopes +1 and -0.99: tan(mismatch) = (1 + 0.99) / (1 - 0.99) = 199,
    # opening 20 * 199 = 3980 m, far outside 0.05 m.
    r = screen_joint_alignment(FloatingPart(5.0, 6.0, 1.0, 1.0),
                               FloatingPart(6.0, 5.01, 1.0, 0.0),
                               half_breadth_m=14.0, depth_m=20.0, tolerance_m=0.05)
    assert r.face_opening_m == pytest.approx(3980.0, rel=1e-9)
    assert r.within_tolerance is False


# Point 2: a result equal to the tolerance passes; floating-point rounding of
# the arithmetic must not turn an exact fit into a fail. 1e-8 beyond still fails.

def _exact_fit_parts():
    # Slope 0.4375 / 100, joint draughts both 6.4375 m: step 0,
    # opening 25 * 0.004375 = 7/64 = 0.109375 m (all inputs exact in binary).
    return (FloatingPart(6.0, 6.4375, 100.0, 100.0),
            FloatingPart(6.4375, 6.4375, 40.0, 0.0))


def test_opening_equal_to_tolerance_passes():
    a, b = _exact_fit_parts()
    r = screen_joint_alignment(a, b, half_breadth_m=14.0, depth_m=25.0,
                               tolerance_m=0.109375)
    assert r.max_step_m == 0.0
    assert r.face_opening_m == pytest.approx(0.109375, rel=1e-12)
    assert r.within_tolerance is True


def test_opening_just_beyond_tolerance_fails():
    a, b = _exact_fit_parts()
    r = screen_joint_alignment(a, b, half_breadth_m=14.0, depth_m=25.0,
                               tolerance_m=0.109375 * (1 - 1e-8))
    assert r.within_tolerance is False


def test_step_and_opening_both_equal_to_tolerance_pass():
    # Step 6.4 - 6.3 = 0.1 m; block level, so opening 20 tan(atan(0.4 / 80))
    # = 20 * 0.005 = 0.1 m. Both equal a 0.10 m tolerance.
    r = screen_joint_alignment(_aft(), _block(), half_breadth_m=14.0,
                               depth_m=20.0, tolerance_m=0.10)
    assert r.max_step_m == pytest.approx(0.1, rel=1e-12)
    assert r.face_opening_m == pytest.approx(0.1, rel=1e-12)
    assert r.within_tolerance is True


@pytest.mark.parametrize("tol, passes", [(0.1, True), (0.1 * (1 - 1e-8), False)])
def test_step_alone_at_and_just_beyond_tolerance(tol, passes):
    # Both parts level, joint draughts 6.4 and 6.3 m: step 0.1 m, opening 0.
    a = FloatingPart(6.4, 6.4, 80.0, 80.0)
    b = FloatingPart(6.3, 6.3, 40.0, 0.0)
    r = screen_joint_alignment(a, b, half_breadth_m=14.0, depth_m=20.0, tolerance_m=tol)
    assert r.face_opening_m == 0.0
    assert r.within_tolerance is passes


def test_numpy_integer_exact_fit_passes():
    # Integer draughts 6 and 7 m over a 100 m span: slope 0.01, joint draughts
    # 7 m each, opening 25 * 0.01 = 0.25 m at a 0.25 m tolerance.
    a = FloatingPart(np.int64(6), np.int64(7), np.int32(100), np.int32(100))
    b = FloatingPart(np.int64(7), np.int64(7), np.int32(40), np.int32(0))
    r = screen_joint_alignment(a, b, half_breadth_m=np.int32(14), depth_m=np.int32(25),
                               tolerance_m=0.25)
    assert r.max_step_m == 0.0
    assert r.face_opening_m == pytest.approx(0.25, rel=1e-12)
    assert r.within_tolerance is True
