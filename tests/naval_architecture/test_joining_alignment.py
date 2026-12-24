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
    # and raises the block's by the same: step 2 * 14 * tan(0.5 deg) = 0.2443 m.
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
