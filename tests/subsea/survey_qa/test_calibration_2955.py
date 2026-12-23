# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Coupled synthetic patch test (#2955): recovery, order, pre-checks and S-44.

Injected offsets are the issue's worked values: roll 0.5 deg, pitch 1.0 deg,
yaw 1.5 deg, latency 0.08 s, all present on every line. Geometry is synthetic.
"""
import math
from dataclasses import replace

import numpy as np
import pytest

from digitalmodel.subsea.survey_qa import (
    PatchBiases,
    PatchTestLines,
    PatchTestPrecheckError,
    STANDARD_ORDER,
    SurveyMetadata,
    SwathLine,
    SyntheticSeabed,
    check_metadata,
    correct_line,
    estimate_pitch_from_lines,
    estimate_yaw_from_lines,
    match_shift,
    maximum_tvu,
    overlap_check,
    require_flat,
    require_relief,
    run_patch_test,
    synthetic_line,
)

INJECTED = PatchBiases(roll_deg=0.5, pitch_deg=1.0, yaw_deg=1.5, latency_s=0.08)
BEAMS = np.arange(-20.0, 20.01, 1.0)
SLOPE = SyntheticSeabed(depth_m=20.0, along_slope=0.05)
FLAT = SyntheticSeabed(depth_m=20.0)
FEATURE = SyntheticSeabed(depth_m=20.0, feature_x_m=50.0, feature_y_m=0.0,
                          feature_height_m=2.0, feature_radius_m=3.0)
SEARCH = dict(max_shift_m=3.0, yaw_feature_y_m=0.0, yaw_y_tolerance_m=1e-9)


def line(seabed, heading, speed, offset, biases=INJECTED, beams=BEAMS):
    start, end = (0.0, 100.0) if heading > 0 else (100.0, 0.0)
    return synthetic_line(seabed, biases, heading_sign=heading, speed_m_s=speed,
                          line_offset_m=offset, x_start_m=start, x_end_m=end,
                          ping_spacing_m=0.25, beams_m=beams)


@pytest.fixture(scope="module")
def lines():
    return PatchTestLines(
        latency=(line(SLOPE, 1, 6.0, 0.0), line(SLOPE, 1, 2.0, 0.0)),
        pitch=(line(SLOPE, 1, 4.0, 0.0), line(SLOPE, -1, 4.0, 0.0)),
        roll=(line(FLAT, 1, 4.0, 0.0), line(FLAT, -1, 4.0, 0.0)),
        yaw=(line(FEATURE, 1, 4.0, -10.0), line(FEATURE, 1, 4.0, 10.0)),
    )


def test_generator_matches_hand_sounding():
    # One ping at x = 10 m, beam w = 5 m, heading +1, v = 4 m/s on the slope:
    # z = 20 + 0.05*10 = 20.5; x = 10 + 20.5 tan1 + 4*0.08 - 5 tan1.5;
    # depth = 20.5 + 5 tan0.5; y = 0 + 5; t = 0 (the run starts at x = 10 m).
    # Values: x = 10.546899223 m, depth = 20.543634339 m.
    one = synthetic_line(SLOPE, INJECTED, heading_sign=1, speed_m_s=4.0, line_offset_m=0.0,
                         x_start_m=10.0, x_end_m=10.0 + 1e-9, ping_spacing_m=1.0,
                         beams_m=[5.0])
    t = math.tan
    r = math.radians
    assert one.x_m[0] == pytest.approx(10 + 20.5 * t(r(1.0)) + 0.32 - 5 * t(r(1.5)), rel=1e-14)
    assert one.depth_m[0] == pytest.approx(20.5 + 5 * t(r(0.5)), rel=1e-14)
    assert one.y_m[0] == 5.0 and one.time_s[0] == 0.0


def test_correction_inverts_the_error_model():
    a = line(FEATURE, -1, 3.0, 4.0)
    truth = line(FEATURE, -1, 3.0, 4.0, biases=PatchBiases())
    fixed = correct_line(a, INJECTED)
    np.testing.assert_allclose(fixed.depth_m, truth.depth_m, rtol=0, atol=1e-12)
    np.testing.assert_allclose(fixed.x_m, truth.x_m, rtol=0, atol=1e-12)


def test_standard_order_recovers_each_injected_offset(lines):
    found = run_patch_test(lines, **SEARCH).biases
    # Latency, roll and yaw: exact in the model, matched to optimiser precision.
    assert found.latency_s == pytest.approx(0.08, abs=1e-6)
    assert found.roll_deg == pytest.approx(0.5, abs=1e-9)
    assert found.yaw_deg == pytest.approx(1.5, abs=1e-4)
    # Pitch: the displacement z*tan(p) varies along the 5 % slope (20 to 25 m) and
    # the estimate uses the mean nadir depth; that model error is under 0.005 deg.
    assert found.pitch_deg == pytest.approx(1.0, abs=0.005)


def test_wrong_order_gives_a_larger_pitch_error(lines):
    right = run_patch_test(lines, **SEARCH).biases
    wrong = run_patch_test(lines, **SEARCH, order=("pitch", "latency", "roll", "yaw")).biases
    # Hand value: reciprocal lines at 4 m/s add 2*v*latency = 0.64 m to the
    # 2*d*tan(p) shift, so tan(p') = tan(1 deg) + 4*0.08/d with d = 22.5 m mean depth.
    expected = math.degrees(math.atan(math.tan(math.radians(1.0)) + 0.32 / 22.5))
    assert wrong.pitch_deg == pytest.approx(expected, abs=0.01)
    assert abs(wrong.pitch_deg - 1.0) > 100 * abs(right.pitch_deg - 1.0)


def test_order_must_be_a_permutation(lines):
    with pytest.raises(ValueError, match="permutation"):
        run_patch_test(lines, **SEARCH, order=("latency", "pitch", "roll"))
    assert STANDARD_ORDER == ("latency", "pitch", "roll", "yaw")


def test_s44_tvu_values():
    # IHO S-44 Ed. 6.1.0 Table 1: special a = 0.25 m, b = 0.0075; order 2 a = 1.0, b = 0.023.
    assert maximum_tvu(20.0, "special") == pytest.approx(math.sqrt(0.25**2 + 0.15**2), rel=1e-15)
    assert maximum_tvu(100.0, "order_2") == pytest.approx(math.sqrt(1.0 + 2.3**2), rel=1e-15)
    assert maximum_tvu(0.0, "exclusive") == pytest.approx(0.15, rel=1e-15)
    with pytest.raises(ValueError, match="order"):
        maximum_tvu(20.0, "order_3")
    with pytest.raises(ValueError, match="depth_m"):
        maximum_tvu(-1.0, "special")


def test_overlap_check_fails_before_and_passes_after_correction(lines):
    found = run_patch_test(lines, **SEARCH).biases
    for a, b in (lines.pitch, lines.yaw):
        assert overlap_check(a, b, cell_size_m=1.0, order="special").all_within is False
        after = overlap_check(correct_line(a, found), correct_line(b, found),
                              cell_size_m=1.0, order="special")
        assert after.all_within is True and after.max_abs_difference_m < 0.02


GOOD_META = dict(
    sensor_offsets_m={"transducer": (1.0, 0.0, 2.0), "motion_sensor": (0.0, 0.0, 0.0),
                      "position_antenna": (-3.0, 0.5, -12.0)},
    sound_velocity_profile=((0.0, 1520.0), (30.0, 1515.0)),
    navigation_time_s=(-1.0, 100.0),
)


def test_metadata_precheck_accepts_complete_inputs(lines):
    check_metadata(SurveyMetadata(**GOOD_META), lines.pitch)


@pytest.mark.parametrize("change,message", [
    (dict(sensor_offsets_m=None), "sensor offsets missing"),
    (dict(sensor_offsets_m={"transducer": (1.0, 0.0, 2.0)}), "motion_sensor"),
    (dict(sensor_offsets_m={**GOOD_META["sensor_offsets_m"], "transducer": (1.0, math.nan, 2.0)}),
     "three finite"),
    (dict(sound_velocity_profile=None), "sound-velocity profile missing"),
    (dict(sound_velocity_profile=((10.0, 1520.0), (5.0, 1515.0))), "increase strictly"),
    (dict(sound_velocity_profile=((0.0, 1520.0), (5.0, -1.0))), "positive speeds"),
    (dict(navigation_time_s=None), "navigation time stamps missing"),
    (dict(navigation_time_s=(0.0, 10.0)), "not synchronised"),
])
def test_metadata_precheck_refuses(lines, change, message):
    with pytest.raises(PatchTestPrecheckError, match=message):
        check_metadata(SurveyMetadata(**{**GOOD_META, **change}), lines.pitch)


def test_non_monotonic_ping_times_are_refused(lines):
    a = lines.pitch[0]
    shuffled = type(a)(a.heading_sign, a.speed_m_s, a.line_offset_m, a.time_s[::-1],
                       a.beam_m, a.x_m, a.y_m, a.depth_m)
    with pytest.raises(PatchTestPrecheckError, match="not monotonic"):
        check_metadata(SurveyMetadata(**GOOD_META), [shuffled])


def test_seabed_suitability(lines):
    require_relief(lines.pitch[0], minimum_relief_m=1.0)  # 5 m of relief on the slope
    with pytest.raises(PatchTestPrecheckError, match="relief"):
        require_relief(lines.roll[0], minimum_relief_m=1.0)  # flat
    require_flat(*lines.roll, maximum_relief_m=0.01)
    sloped = (line(SLOPE, 1, 4.0, 0.0), line(SLOPE, -1, 4.0, 0.0))
    with pytest.raises(PatchTestPrecheckError, match="flat"):
        require_flat(*sloped, maximum_relief_m=0.01)


def test_yaw_refuses_beams_that_miss_each_other(lines):
    # Second line offset 10.5 m: its beams sit at half-metre y, 0.5 m from the first's.
    shifted = line(FEATURE, 1, 4.0, 10.5)
    with pytest.raises(ValueError, match="apart across track"):
        estimate_yaw_from_lines(lines.yaw[0], shifted, feature_y_m=0.0, max_shift_m=3.0,
                                y_tolerance_m=0.1)


def test_wrong_line_geometry_is_refused(lines):
    from digitalmodel.subsea.survey_qa import estimate_pitch_from_lines, estimate_latency_from_lines
    with pytest.raises(ValueError, match="reciprocal"):
        estimate_pitch_from_lines(*lines.latency, max_shift_m=3.0)
    with pytest.raises(ValueError, match="share a heading"):
        estimate_latency_from_lines(*lines.pitch, max_shift_m=3.0)


# Review round 2 (22 Dec 2026): findings 1 to 4 and the boundary note.

def test_unidentifiable_pitch_shift_is_refused():
    # Flat bed, no biases: the cost is zero at every shift.
    a, b = (line(FLAT, s, 4.0, 0.0, PatchBiases()) for s in (1, -1))
    with pytest.raises(ValueError, match="not identifiable"):
        estimate_pitch_from_lines(a, b, max_shift_m=3.0)


def test_unidentifiable_yaw_shift_is_refused():
    a, b = (line(FLAT, 1, 4.0, y, PatchBiases()) for y in (-10.0, 10.0))
    with pytest.raises(ValueError, match="not identifiable"):
        estimate_yaw_from_lines(a, b, feature_y_m=0.0, max_shift_m=3.0, y_tolerance_m=0.0)
    # A plane slope changes depth by a constant under an along-track shift; with
    # the free vertical offset of the yaw fit no shift is identifiable either.
    a, b = (line(SLOPE, 1, 4.0, y) for y in (-10.0, 10.0))
    with pytest.raises(ValueError, match="not identifiable"):
        estimate_yaw_from_lines(a, b, feature_y_m=0.0, max_shift_m=3.0, y_tolerance_m=0.0)


def test_run_patch_test_refuses_an_unidentifiable_pair(lines):
    flat_pitch = (line(FLAT, 1, 4.0, 0.0), line(FLAT, -1, 4.0, 0.0))
    bad = PatchTestLines(latency=lines.latency, pitch=flat_pitch, roll=lines.roll, yaw=lines.yaw)
    with pytest.raises(ValueError, match="not identifiable"):
        run_patch_test(bad, **SEARCH)


def test_optimum_on_the_search_boundary_is_refused():
    # 1 deg pitch alone on the slope needs a 0.784 m shift; a 0.25 m search clips it.
    a, b = (line(SLOPE, s, 4.0, 0.0, PatchBiases(pitch_deg=1.0)) for s in (1, -1))
    assert estimate_pitch_from_lines(a, b, max_shift_m=3.0) == pytest.approx(0.998334, abs=1e-6)
    with pytest.raises(ValueError, match="search boundary"):
        estimate_pitch_from_lines(a, b, max_shift_m=0.25)


@pytest.mark.parametrize("first_beams", [BEAMS, BEAMS[::-1].copy()],
                         ids=["ascending", "descending"])
def test_yaw_does_not_depend_on_beam_order(first_beams):
    # Offsets -10.5 and +10.5 m put feature_y = 0 halfway between two beams of
    # each line. The tie resolves to beams +10 and -11 m (both at y = -0.5 m),
    # 21 m apart, whatever the acquisition order. Before the fix, the descending
    # first line took lever arm +11 m from acquisition order but profiled +10 m,
    # giving atan(21 tan(1.5 deg)/22) = 1.431847 deg.
    yaw = PatchBiases(yaw_deg=1.5)
    a = line(FEATURE, 1, 4.0, -10.5, yaw, beams=first_beams)
    b = line(FEATURE, 1, 4.0, 10.5, yaw)
    found = estimate_yaw_from_lines(a, b, feature_y_m=0.0, max_shift_m=3.0, y_tolerance_m=1.0)
    assert found == pytest.approx(1.5, abs=1e-4)


def test_pitch_refuses_lines_without_a_common_nadir_track():
    # Beams at -1 and +1 m only: the beam nearest nadir is -1 m on both lines,
    # on opposite sides in world y, so yaw would leak into the pitch shift.
    beams = np.array([-1.0, 1.0])
    a, b = (line(SLOPE, s, 4.0, 0.0, PatchBiases(yaw_deg=1.5), beams=beams) for s in (1, -1))
    require_relief(a, minimum_relief_m=1.0)
    require_relief(b, minimum_relief_m=1.0)
    with pytest.raises(ValueError, match="nadir"):
        estimate_pitch_from_lines(a, b, max_shift_m=3.0)
    # Different line offsets are refused even with a nadir beam on each line.
    with pytest.raises(ValueError, match="line offset"):
        estimate_pitch_from_lines(line(SLOPE, 1, 4.0, 0.0), line(SLOPE, -1, 4.0, 2.0),
                                  max_shift_m=3.0)


def test_collapsed_ping_times_are_refused(lines):
    a = lines.pitch[0]
    meta = SurveyMetadata(**GOOD_META)
    with pytest.raises(PatchTestPrecheckError, match="repeat a beam"):
        check_metadata(meta, [replace(a, time_s=np.zeros_like(a.time_s))])
    # Second ping (0.0625 s) stamped with the first ping's time 0.
    times = a.time_s.copy()
    times[times == 0.0625] = 0.0
    with pytest.raises(PatchTestPrecheckError, match="repeat a beam"):
        check_metadata(meta, [replace(a, time_s=times)])
    # Distinct beams of one ping share one time stamp: the fixture is accepted.
    assert len(np.unique(a.time_s)) == 401
    check_metadata(meta, [a])


# Review round 3 (22 Dec 2026): plateaus and ties; exact endpoints.

# Zero-bias reciprocal lines over a 0.5 m mound at x = 99 m. Each full line has
# 2 m relief, but with a 10 m search only first-line points at x = 10-90 m are
# compared, all 20 m deep. Before the fix the search returned -4.6875 m, i.e.
# degrees(atan(-4.687500106 / (2 * 19.975283573))) = -6.692060 deg of pitch.
EDGE_FEATURE = SyntheticSeabed(20.0, feature_x_m=99.0, feature_y_m=0.0,
                               feature_height_m=2.0, feature_radius_m=0.5)


def edge_pitch_pair():
    pair = tuple(line(EDGE_FEATURE, s, 4.0, 0.0, PatchBiases()) for s in (1, -1))
    for v in pair:
        require_relief(v, minimum_relief_m=1.0)
    return pair


def test_pitch_refuses_a_feature_outside_the_compared_stretch():
    with pytest.raises(ValueError, match="not identifiable"):
        estimate_pitch_from_lines(*edge_pitch_pair(), max_shift_m=10.0)


def test_run_patch_test_refuses_a_feature_outside_the_compared_stretch():
    zero = PatchBiases()
    bad = PatchTestLines(
        latency=(line(SLOPE, 1, 6.0, 0.0, zero), line(SLOPE, 1, 2.0, 0.0, zero)),
        pitch=edge_pitch_pair(),
        roll=(line(FLAT, 1, 4.0, 0.0, zero), line(FLAT, -1, 4.0, 0.0, zero)),
        yaw=(line(FEATURE, 1, 4.0, -10.0, zero), line(FEATURE, 1, 4.0, 10.0, zero)),
    )
    with pytest.raises(ValueError, match="not identifiable"):
        run_patch_test(bad, max_shift_m=10.0, yaw_feature_y_m=0.0, yaw_y_tolerance_m=1e-9)


def test_equally_good_distinct_shifts_are_refused():
    # Period 8 samples x 0.25 m = 2 m: zero residual at -2, 0 and +2 m within
    # a 3 m search. Before the fix the first minimum, -2 m, was returned.
    x = np.arange(0.0, 100.25, 0.25)
    z = 20.0 + np.resize([0.0, 0.75, 1.0, 0.75, 0.0, -0.75, -1.0, -0.75], x.size)
    with pytest.raises(ValueError, match="equally good"):
        match_shift((x, z), (x, z), max_shift_m=3.0, fit_offset=False)
    # A +/-1.5 m search (3 m, 1.5 periods) holds only the zero match.
    assert match_shift((x, z), (x, z), max_shift_m=1.5, fit_offset=False) == pytest.approx(
        0.0, abs=1e-6)


def test_optimum_just_inside_the_search_bound_is_accepted():
    # The matched shift is 2 * 22.4625 * tan(1 deg) = 0.784169 m (22.4625 m is
    # the mean retained depth); atan(0.784169 / (2 * 22.5)) = 0.998334 deg with
    # the 22.5 m mean nadir depth. With 0.79 m the last coarse point used to be
    # 0.771136 m and the result was refused; the exact piecewise search now
    # reaches the endpoint before the bound is judged.
    a, b = (line(SLOPE, s, 4.0, 0.0, PatchBiases(pitch_deg=1.0)) for s in (1, -1))
    assert estimate_pitch_from_lines(a, b, max_shift_m=0.79) == pytest.approx(0.998334, abs=1e-6)
    with pytest.raises(ValueError, match="search boundary"):
        estimate_pitch_from_lines(a, b, max_shift_m=0.78)


# Review round 4 (22 Dec 2026): refine every local minimum before comparing.

# With a 3.01 m limit the 98-point grid has step 6.02/97 = 0.062062 m, so the
# exact matches at -2, 0 and +2 m all fall between grid points. Before the fix
# only the lowest sample (about -2.017 m, rms 0.037996 m) was refined and
# compared with unrefined samples, so no tie was seen.

def periodic_profile(bump_m):
    x = np.arange(0.0, 100.25, 0.25)
    z = 20.0 + np.resize([0.0, 0.75, 1.0, 0.75, 0.0, -0.75, -1.0, -0.75], x.size)
    z[200] = 20.0 + bump_m  # centre sample, x = 50 m
    return x, z


def periodic_pitch_pair(bump_m):
    _, z = periodic_profile(bump_m)
    return tuple(replace(line(FLAT, s, 4.0, 0.0, PatchBiases(), beams=np.array([0.0])),
                         depth_m=z[::s]) for s in (1, -1))


def test_ties_between_grid_points_are_refused():
    # Before the fix: -2 m, i.e. degrees(atan(-2/40)) = -2.862405 deg of pitch.
    x, z = periodic_profile(0.0)
    with pytest.raises(ValueError, match="equally good"):
        match_shift((x, z), (x, z), max_shift_m=3.01, fit_offset=False)
    with pytest.raises(ValueError, match="equally good"):
        estimate_pitch_from_lines(*periodic_pitch_pair(0.0), max_shift_m=3.01)
    zero = PatchBiases()
    bad = PatchTestLines(
        latency=(line(SLOPE, 1, 6.0, 0.0, zero), line(SLOPE, 1, 2.0, 0.0, zero)),
        pitch=periodic_pitch_pair(0.0),
        roll=(line(FLAT, 1, 4.0, 0.0, zero), line(FLAT, -1, 4.0, 0.0, zero)),
        yaw=(line(FEATURE, 1, 4.0, -10.0, zero), line(FEATURE, 1, 4.0, 10.0, zero)),
    )
    with pytest.raises(ValueError, match="equally good"):
        run_patch_test(bad, max_shift_m=3.01, yaw_feature_y_m=0.0, yaw_y_tolerance_m=1e-9)


@pytest.mark.parametrize("limit", [3.0, 3.01])
def test_lowest_residual_wins_for_a_unique_fit(limit):
    # A 0.10 m centre bump leaves one perfect match, at zero. At +/-2 m the two
    # unmatched samples give sqrt(2 * 0.10**2 / 375) = 0.007303 m rms. Before
    # the fix a 3.01 m search returned -2.000021 m, i.e. -2.862400 deg.
    x, z = periodic_profile(0.10)
    assert match_shift((x, z), (x, z), max_shift_m=limit, fit_offset=False) == pytest.approx(
        0.0, abs=1e-6)
    assert estimate_pitch_from_lines(*periodic_pitch_pair(0.10), max_shift_m=limit) == (
        pytest.approx(0.0, abs=1e-6))


# Review round 5 (22 Dec 2026): two minima of the interpolated profile with
# only one sampled minimum between them. Second profile 20 + (-1)**x at x = 0..10
# m; the first samples it at x + 1/16 for x = 1 3/32 .. 8 3/32 m, so the true
# shift is -1/16 = -0.0625 m. Without a bump +0.25 m also matches exactly
# (0.3125 m away). A 0.10 m bump at x = 0 changes one depth there by
# 0.10 * 5/32 m, giving rms 0.005524 m, and leaves -0.0625 m unique. Before the
# fix (0.25 m grid, refinement over [0, 0.5] m only) both cases returned about
# +0.25 m: +0.358094 deg of pitch for the tie, +0.356644 deg for the unique case.

def interleaved_profiles(bump_m):
    xb = np.arange(11.0)
    zb = 20.0 + (-1.0) ** xb
    zb[0] += bump_m
    xa = np.arange(1.0, 9.0) + 3 / 32
    return (xa, np.interp(xa + 1 / 16, xb, zb)), (xb, zb)


def interleaved_pitch_pair(bump_m):
    (xa, za), (xb, zb) = interleaved_profiles(bump_m)

    def single_beam(sign, x, z):  # 4 m/s, line offset 0, acquisition order
        x, z = x[::sign], z[::sign]
        t = (x - x[0]) * sign / 4.0
        zeros = np.zeros_like(x)
        return SwathLine(heading_sign=sign, speed_m_s=4.0, line_offset_m=0.0, time_s=t,
                         beam_m=zeros, x_m=x, y_m=zeros, depth_m=z)

    return single_beam(1, xa, za), single_beam(-1, xb, zb)


def interleaved_patch_lines(bump_m):
    zero = PatchBiases()
    return PatchTestLines(
        latency=(line(SLOPE, 1, 6.0, 0.0, zero), line(SLOPE, 1, 2.0, 0.0, zero)),
        pitch=interleaved_pitch_pair(bump_m),
        roll=(line(FLAT, 1, 4.0, 0.0, zero), line(FLAT, -1, 4.0, 0.0, zero)),
        yaw=(line(FEATURE, 1, 4.0, -10.0, zero), line(FEATURE, 1, 4.0, 10.0, zero)),
    )


def test_minima_hidden_between_samples_are_refused():
    first, second = interleaved_profiles(0.0)
    with pytest.raises(ValueError, match="equally good"):
        match_shift(first, second, max_shift_m=1.0, fit_offset=False)
    with pytest.raises(ValueError, match="equally good"):
        estimate_pitch_from_lines(*interleaved_pitch_pair(0.0), max_shift_m=1.0)
    with pytest.raises(ValueError, match="equally good"):
        run_patch_test(interleaved_patch_lines(0.0), max_shift_m=1.0, yaw_feature_y_m=0.0,
                       yaw_y_tolerance_m=1e-9)


def test_unique_minimum_hidden_between_samples_is_found():
    first, second = interleaved_profiles(0.10)
    assert match_shift(first, second, max_shift_m=1.0, fit_offset=False) == pytest.approx(
        -0.0625, abs=1e-9)
    # The first line averages 20 m: degrees(atan(-0.0625 / 40)) = -0.089525 deg.
    pitch = math.degrees(math.atan(-0.0625 / 40.0))
    assert pitch == pytest.approx(-0.089525, abs=1e-6)
    assert estimate_pitch_from_lines(*interleaved_pitch_pair(0.10), max_shift_m=1.0) == (
        pytest.approx(pitch, abs=1e-9))
    found = run_patch_test(interleaved_patch_lines(0.10), max_shift_m=1.0, yaw_feature_y_m=0.0,
                           yaw_y_tolerance_m=1e-9)
    assert found.biases.pitch_deg == pytest.approx(pitch, abs=1e-6)


# Review round 5 (23 Dec 2026): an exact plateau narrower than the width test.
# Second profile 18, 19, 19, 20, 20, 21, 21, 22 m at x = 0..7 m; the first
# samples it unshifted at 1.0625, 3.5 and 5.9375 m, on the flat sections
# [1, 2], [3, 4] and [5, 6] m. Every shift in [-1/16, +1/16] m keeps all three
# points on their sections, so each fits exactly; at +/-0.25 m one of the three
# depths differs by 0.1875 m, rms 0.1875 / sqrt(3) = 0.108253 m. The plateau
# spans 0.125 m, below a quarter of the 1 m spacing. Before the fix -0.0625 m
# was returned: degrees(atan(-0.0625 / 40)) = -0.089525 deg of pitch.

def flat_step_profiles():
    xb = np.arange(8.0)
    zb = np.array([18.0, 19.0, 19.0, 20.0, 20.0, 21.0, 21.0, 22.0])
    xa = np.array([1.0625, 3.5, 5.9375])
    return (xa, np.interp(xa, xb, zb)), (xb, zb)


def flat_step_pitch_pair():
    (xa, za), (xb, zb) = flat_step_profiles()

    def swath(sign, x, z):
        x, z = x[::sign], z[::sign]
        zeros = np.zeros_like(x)
        return SwathLine(heading_sign=sign, speed_m_s=4.0, line_offset_m=0.0,
                         time_s=sign * (x - x[0]) / 4.0, beam_m=zeros, x_m=x,
                         y_m=zeros, depth_m=z)

    return swath(1, xa, za), swath(-1, xb, zb)


def test_flat_step_profiles_fit_exactly_over_a_plateau():
    (xa, za), (xb, zb) = flat_step_profiles()
    rms = [math.sqrt(np.mean((za - np.interp(xa - dx, xb, zb)) ** 2))
           for dx in (-0.25, -0.0625, 0.0, 0.0625, 0.25)]
    assert rms == pytest.approx([0.1875 / math.sqrt(3), 0, 0, 0, 0.1875 / math.sqrt(3)],
                                abs=1e-12)
    assert 0.1875 / math.sqrt(3) == pytest.approx(0.108253175, abs=1e-9)


def test_exact_plateau_narrower_than_the_width_test_is_refused():
    first, second = flat_step_profiles()
    with pytest.raises(ValueError, match="plateau"):
        match_shift(first, second, max_shift_m=1.0, fit_offset=False)
    pair = flat_step_pitch_pair()
    for one in pair:
        require_relief(one, minimum_relief_m=1.0)
    with pytest.raises(ValueError, match="plateau"):
        estimate_pitch_from_lines(*pair, max_shift_m=1.0)
    with pytest.raises(ValueError, match="plateau"):
        run_patch_test(replace(interleaved_patch_lines(0.0), pitch=pair), max_shift_m=1.0,
                       yaw_feature_y_m=0.0, yaw_y_tolerance_m=1e-9)


# Review round 6 (22 Dec 2026): two exact, distinct minima inside one narrow
# rms band. e = 2**-16. The second profile has V notches with slopes +/-e; the
# first samples it unshifted at x = 2, 5, 8 m less 1/16 m, each 1/16 m left of
# a notch. Over the search the rms is e * | |dx + 1/16| - 1/16 | m: exactly zero
# at dx = 0 and dx = -1/8 m. The peak between them, e/16 = 0.95 um, lies below
# the 1 um band, which runs 1e-6/e = 0.065536 m beyond each minimum, from
# -0.190536 to +0.065536 m: connected, and 0.190536 m < 1/4 m from either end.
# Before the fix -0.125 m was returned: the first line averages 20 + 2**-20 m,
# so degrees(atan(-0.125 / (2 * (20 + 2**-20)))) = -0.179049 deg of pitch.

E_TIE = 2.0 ** -16


def tied_v_profiles():
    xb = np.arange(11.0)
    zb = np.array([18.0, 19 + E_TIE, 19.0, 19 + E_TIE, 20 + E_TIE, 20.0, 20 + E_TIE,
                   21 + E_TIE, 21.0, 21 + E_TIE, 22.0])
    xa = np.array([2.0, 5.0, 8.0]) - 1 / 16
    return (xa, np.interp(xa, xb, zb)), (xb, zb)


def tied_v_pitch_pair():
    (xa, za), (xb, zb) = tied_v_profiles()

    def swath(sign, x, z):
        x, z = x[::sign], z[::sign]
        zeros = np.zeros_like(x)
        return SwathLine(heading_sign=sign, speed_m_s=4.0, line_offset_m=0.0,
                         time_s=sign * (x - x[0]) / 4.0, beam_m=zeros, x_m=x,
                         y_m=zeros, depth_m=z)

    return swath(1, xa, za), swath(-1, xb, zb)


def test_tied_v_profiles_fit_exactly_at_two_shifts():
    (xa, za), (xb, zb) = tied_v_profiles()
    rms = [math.sqrt(np.mean((za - np.interp(xa - dx, xb, zb)) ** 2))
           for dx in (-0.25, -0.125, -0.0625, 0.0, 0.125)]
    assert rms == [E_TIE / 8, 0.0, E_TIE / 16, 0.0, E_TIE / 8]  # exact in binary
    assert E_TIE / 16 < 1e-6 < E_TIE / 8
    assert 1e-6 / E_TIE == pytest.approx(0.065536, abs=1e-12)
    assert math.degrees(math.atan(-0.125 / (2 * (20 + 2.0 ** -20)))) == pytest.approx(
        -0.179048720, abs=1e-9)


def test_tied_exact_minima_in_one_narrow_band_are_refused():
    first, second = tied_v_profiles()
    with pytest.raises(ValueError, match="equally good"):
        match_shift(first, second, max_shift_m=0.5, fit_offset=False)
    pair = tied_v_pitch_pair()
    for one in pair:
        require_relief(one, minimum_relief_m=1.0)
    with pytest.raises(ValueError, match="equally good"):
        estimate_pitch_from_lines(*pair, max_shift_m=0.5)
    with pytest.raises(ValueError, match="equally good"):
        run_patch_test(replace(interleaved_patch_lines(0.0), pitch=pair), max_shift_m=0.5,
                       yaw_feature_y_m=0.0, yaw_y_tolerance_m=1e-9)


def test_one_exact_minimum_in_the_v_profiles_is_found():
    # Moving the first point 1/16 m right, onto its notch, leaves dx = 0 the
    # only exact fit (dx = -1/8 m now leaves that point 1/8 m off, rms e/8/sqrt(3)).
    (xa, za), (xb, zb) = tied_v_profiles()
    xa = xa + np.array([1 / 16, 0.0, 0.0])
    za = np.interp(xa, xb, zb)
    assert match_shift((xa, za), (xb, zb), max_shift_m=0.5, fit_offset=False) == (
        pytest.approx(0.0, abs=1e-9))


def test_disjoint_plateaus_are_reported_separately():
    # Review round 6 note: depth 23 m except x = [2, 3, 6, 7] + 9 i at 19 + i m;
    # points 4.5, 13.5, 22.5 m at 19, 20, 21 m. Each point fits exactly for
    # dx in [1.5, 2.5] m (its left pair) or [-2.5, -1.5] m (its right pair);
    # at dx = 0 every point is 4, 3 or 2 m off, rms sqrt(29/3) = 3.109126 m.
    xb = np.arange(28.0)
    zb = np.full(28, 23.0)
    for i in range(3):
        zb[np.array([2, 3, 6, 7]) + 9 * i] = 19.0 + i
    xa = np.array([4.5, 13.5, 22.5])
    za = np.array([19.0, 20.0, 21.0])
    assert math.sqrt(np.mean((za - np.interp(xa, xb, zb)) ** 2)) == pytest.approx(
        math.sqrt(29 / 3), abs=1e-12)
    with pytest.raises(ValueError, match=r"in \[-2\.5, -1\.5\] m and \[1\.5, 2\.5\] m fits"):
        match_shift((xa, za), (xb, zb), max_shift_m=3.0, fit_offset=False)


# Review round 7 (22 Dec 2026): the same kind of tie at map coordinates. The
# second profile sits at x = 500000 + 0..10 m with notches at 2, 5 and 8 m;
# each notch's left rise is a and its right rise a/16384, with a rounded to a
# multiple of 2**-30 so both are exact in binary. Each first-profile point lies
# 2**-17 m left of its notch; at dx = -1/8 - 2**-17 m it lies 1/8 m right of
# it, and a * 2**-17 = (a/16384) * 1/8, so both shifts fit exactly. Before the
# fix the absolute-x intercept lost precision at 500 km and -0.125008 m was
# returned: degrees(atan(dx / (2 * 20.000000762939454))) = -0.179060 deg.

def far_tie_profiles(origin_m):
    xb = origin_m + np.arange(11.0)
    zb = np.linspace(18.0, 22.0, 11)
    v = np.array([2, 5, 8])
    a = np.round(np.array([0.09, 0.10, 0.11]) * 2**30) / 2**30
    zb[v] = [19.0, 20.0, 21.0]
    zb[v - 1] = zb[v] + a
    zb[v + 1] = zb[v] + a / 16384
    xa = xb[v] - 2.0**-17
    return (xa, np.interp(xa, xb, zb)), (xb, zb)


def far_tie_pitch_pair(origin_m):
    (xa, za), (xb, zb) = far_tie_profiles(origin_m)
    u, w = tied_v_pitch_pair()
    return (replace(u, x_m=xa, depth_m=za), replace(w, x_m=xb[::-1], depth_m=zb[::-1]))


@pytest.mark.parametrize("origin", [0.0, 500000.0])
def test_far_tie_profiles_fit_exactly_at_two_shifts(origin):
    (xa, za), (xb, zb) = far_tie_profiles(origin)
    dx = -0.125 - 2.0**-17
    assert np.array_equal(za, np.interp(xa - dx, xb, zb))
    assert math.degrees(math.atan(dx / (2 * za.mean()))) == pytest.approx(
        -0.179059649504, abs=1e-11)


@pytest.mark.parametrize("origin", [0.0, 500000.0])
def test_tied_exact_minima_are_refused_at_any_origin(origin):
    first, second = far_tie_profiles(origin)
    with pytest.raises(ValueError, match="equally good"):
        match_shift(first, second, max_shift_m=0.5, fit_offset=False)
    pair = far_tie_pitch_pair(origin)
    for one in pair:
        require_relief(one, minimum_relief_m=1.0)
    with pytest.raises(ValueError, match="equally good"):
        estimate_pitch_from_lines(*pair, max_shift_m=0.5)
    with pytest.raises(ValueError, match="equally good"):
        run_patch_test(replace(interleaved_patch_lines(0.0), pitch=pair), max_shift_m=0.5,
                       yaw_feature_y_m=0.0, yaw_y_tolerance_m=1e-9)


@pytest.mark.parametrize("origin", [0.0, 500000.0])
def test_unique_fit_does_not_depend_on_the_origin(origin):
    # Unique-fit controls from rounds 5 and 6, translated: same shift.
    (xa, za), (xb, zb) = interleaved_profiles(0.10)
    assert match_shift((xa + origin, za), (xb + origin, zb), max_shift_m=1.0,
                       fit_offset=False) == pytest.approx(-0.0625, abs=1e-9)
    (xa, za), (xb, zb) = tied_v_profiles()
    xa = xa + np.array([1 / 16, 0.0, 0.0])
    za = np.interp(xa, xb, zb)
    assert match_shift((xa + origin, za), (xb + origin, zb), max_shift_m=0.5,
                       fit_offset=False) == pytest.approx(0.0, abs=1e-9)
