"""Joining-alignment screen for two floating hull parts (#5868, step 3).

Comparator class: closed-form. Expected values are worked by hand from linear
draught interpolation between the marks and (b / 2) * tan(heel), not read back
from the module.
"""

import math
from fractions import Fraction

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


# Round 3, point 1: tan() of a float angle near 90 deg lost enough precision to
# reverse the verdict. Slopes +1 and -1 + 2**-k, joint draughts both 6 m, step 0.
# tan(mismatch) = (2 - 2**-k) / 2**-k = 2**(k+1) - 1, all exact in binary.

def _near_right_angle(k, tol):
    return screen_joint_alignment(FloatingPart(5, 6, 1, 1), FloatingPart(6, 5 + 2**-k, 1, 0),
                                  half_breadth_m=14, depth_m=20, tolerance_m=tol)


def test_opening_near_90_deg_is_exact_and_fails_a_limit_220_m_below_it():
    # k = 28: opening 20 * (2**29 - 1) = 10,737,418,220 m. A limit of
    # 10,737,418,000 m is 220 m below it, outside the 1e-9 relative band (10.74 m).
    r = _near_right_angle(28, 10_737_418_000)
    assert r.max_step_m == 0.0
    assert r.face_opening_m == 10_737_418_220.0
    assert r.within_tolerance is False
    assert _near_right_angle(28, 10_737_418_220).within_tolerance is True


def test_tangent_of_1e9_or_more_is_excluded_whatever_the_tolerance():
    # k = 29: tan = 2**30 - 1 = 1,073,741,823 >= 1e9, opening would be
    # 21,474,836,460 m. Conservative exclusion: raises even at a 2.5e10 m limit.
    with pytest.raises(ValueError, match="90"):
        _near_right_angle(29, 25_000_000_000)


# Round 3, point 2: inputs are used at their exact value, so precision is not
# lost converting them to float before the subtraction.

def test_fraction_draughts_forming_a_right_angle_are_rejected():
    # 6 - 5.9999998 = 0.0000002 exactly: slopes +1 and -1, mismatch 90 deg.
    # Converted to float first, the slopes were +-0.9999999983634211 and an
    # opening of 1.2e10 m came back.
    x, h = Fraction("5.9999998"), Fraction("0.0000002")
    with pytest.raises(ValueError, match="90"):
        screen_joint_alignment(FloatingPart(x, 6, h, h), FloatingPart(6, x, h, 0),
                               half_breadth_m=14, depth_m=20, tolerance_m=0.05)


def test_fraction_draughts_give_an_exact_opening():
    # Slope (1/3) / 30 = 1/90 against level: tan = 1/90, opening 9 / 90 = 0.1 m.
    a = FloatingPart(Fraction(6), Fraction(19, 3), Fraction(30), Fraction(30))
    b = FloatingPart(Fraction(19, 3), Fraction(19, 3), Fraction(40), Fraction(0))
    r = screen_joint_alignment(a, b, half_breadth_m=14, depth_m=9, tolerance_m=0.1)
    assert r.max_step_m == 0.0
    assert r.face_opening_m == 0.1
    assert r.within_tolerance is True


def test_float32_draughts_are_screened_as_given():
    # float32(5.9) = 5.900000095367431640625 and float32(0.1) =
    # 0.100000001490116119384765625, so the slopes are +-s with
    # s = 0.099999904632568359375 / 0.100000001490116119384765625, about
    # 0.99999903; tan = 2s / (1 - s**2), about 1.03e6, below the 1e9 exclusion.
    # The screen judges the float32 geometry it was given: an opening near
    # 2.06e7 m, which fails 0.05 m.
    x, h = np.float32(5.9), np.float32(0.1)
    r = screen_joint_alignment(FloatingPart(x, 6, h, h), FloatingPart(6, x, h, 0),
                               half_breadth_m=14, depth_m=20, tolerance_m=0.05)
    s = (6 - Fraction(float(x))) / Fraction(float(h))
    assert r.face_opening_m == float(20 * 2 * s / (1 - s * s))
    assert r.within_tolerance is False


@pytest.mark.parametrize("bad", [math.nan, Fraction(10**400), None])
def test_unusual_draughts_are_rejected(bad):
    with pytest.raises(ValueError):
        FloatingPart(bad, 6.0, 1.0, 0.0)


def test_numpy_int32_right_angle_is_rejected():
    with pytest.raises(ValueError, match="90"):
        screen_joint_alignment(FloatingPart(np.int32(5), np.int32(6), np.int32(1), np.int32(1)),
                               FloatingPart(np.int32(6), np.int32(5), np.int32(1), np.int32(0)),
                               half_breadth_m=np.int32(14), depth_m=np.int32(20),
                               tolerance_m=np.int32(1))


# Round 4, point 1: the tolerance check compares the rounded opening (one float
# comparison, common.limits.within_limit). At the edge of the 1e-9 band the
# rounding decides: t = 500,000,000 + 1e-8 gives an exact opening 20 t =
# 10,000,000,000.0000002 m, 10.0000002 m above a 9,999,999,990 m limit, while the
# band is 20 t / 1e9 = 10.0000000000000002 m. Both round to 10 m in float, so the
# screen passes. This pins the documented policy; the rounding error is about
# 1.1e-16 of the value, not a fixed length (here 10 m of band, 0.2 um of error).

def test_tolerance_check_compares_rounded_values_at_the_band_edge():
    t = 500_000_000 + Fraction(1, 100_000_000)
    assert not 20 * t - 9_999_999_990 <= 20 * t / 10**9  # exact verdict: outside
    r = screen_joint_alignment(FloatingPart(5, 6, 1, 1), FloatingPart(6, 5 + 2 / (t + 1), 1, 0),
                               half_breadth_m=14, depth_m=20, tolerance_m=9_999_999_990)
    assert r.max_step_m == 0.0
    assert r.face_opening_m == 10_000_000_000.0
    assert r.within_tolerance is True


# Round 4, point 2: the 1e9 exclusion catches some decimal right angles, not all.
# float64(5.9999998) and float64(0.0000002) give slope magnitude
# 944473295028224 / 944473296573929, 1.64e-9 from 1, so tan is about 6.1e8, below
# the exclusion. The screen returns the opening of the stored values; the exact
# decimal (Fraction) inputs raise (test_fraction_draughts_forming_a_right_angle).

def test_short_span_float64_right_angle_is_not_caught_by_the_exclusion():
    x, h = 5.9999998, 0.0000002
    r = screen_joint_alignment(FloatingPart(x, 6, h, h), FloatingPart(6, x, h, 0),
                               half_breadth_m=14, depth_m=20, tolerance_m=0.05)
    s = (6 - Fraction(x)) / Fraction(h)
    assert s == Fraction(944473295028224, 944473296573929)
    assert 6e8 < 2 * s / (1 - s * s) < 1e9
    assert r.face_opening_m == float(20 * 2 * s / (1 - s * s))
    assert r.within_tolerance is False


# Round 4, note: steep slopes overflowed float in atan2(num, den). Span 1e-160
# gives slope 1e160 and den near 1e320; both arguments are now scaled together.

def test_steep_identical_parts_do_not_overflow():
    p = FloatingPart(5, 6, 1e-160, 1e-160)
    r = screen_joint_alignment(p, p, half_breadth_m=14, depth_m=20, tolerance_m=0.05)
    assert r.max_step_m == 0.0
    assert r.trim_mismatch_rad == 0.0
    assert r.face_opening_m == 0.0
    assert r.within_tolerance is True


# Round 5, point 2b: float(Fraction) raised OverflowError where main's float
# arithmetic gave inf. Results beyond float range (max 1.8e308) are now +-inf, and
# a step or opening of inf fails, as on main. A steep part against a flat one has
# a tangent of 1e9 or more, so it meets the documented ValueError exclusion.

def test_steep_slope_overflow_gives_inf_properties_and_the_exclusion():
    assert FloatingPart(0, 1, 1e-310, 0).keel_slope == math.inf  # 1 / 1e-310
    a = FloatingPart(6, 6.4, 1e-300, 1e10)  # slope 4e299; draught 4e309 at 1e10 m
    assert 3.9e299 < a.keel_slope < 4.1e299
    assert a.draft_at_joint_m == math.inf
    with pytest.raises(ValueError, match="90 deg"):
        screen_joint_alignment(a, FloatingPart(6.3, 6.3, 40, 0),
                               half_breadth_m=14, depth_m=20, tolerance_m=0.1)


@pytest.mark.parametrize("joint_a, joint_b, sign", [(1e10, 0, 1), (np.int32(0), 1e10, -1)])
def test_step_beyond_float_range_is_signed_inf_and_fails(joint_a, joint_b, sign):
    # Equal slopes 1e300 (mismatch 0); draught 1e310 at 1e10 m, 0 at the aft mark.
    r = screen_joint_alignment(FloatingPart(0, 1e300, 1, joint_a),
                               FloatingPart(0, 1e300, 1, joint_b),
                               half_breadth_m=14, depth_m=20, tolerance_m=0.1)
    assert r.step_centreline_m == sign * math.inf
    assert r.max_step_m == math.inf
    assert r.face_opening_m == 0.0
    assert r.within_tolerance is False


def test_opening_beyond_float_range_gives_inf_and_fails():
    # tangent 10**9 - 1 over a depth of 2e299 m: about 2e308 m, above float max.
    r = screen_joint_alignment(FloatingPart(0, 10**9 - 1, 1, 0), FloatingPart(6, 6, 1, 0),
                               half_breadth_m=14, depth_m=2e299, tolerance_m=0.1)
    assert r.face_opening_m == math.inf
    assert r.within_tolerance is False


@pytest.mark.parametrize("aft, fwd, sign", [(1.7e308, -1.7e308, -1), (-1.7e308, 1.7e308, 1)])
def test_extreme_draughts_give_signed_inf_properties(aft, fwd, sign):
    p = FloatingPart(aft, fwd, 5e-324, 80)  # slope about 6.9e631
    assert p.keel_slope == sign * math.inf
    assert p.draft_at_joint_m == sign * math.inf
