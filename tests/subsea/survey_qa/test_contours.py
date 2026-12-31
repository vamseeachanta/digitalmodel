"""Profile matching for the pitch and latency slope lines, issue #2955."""

from dataclasses import replace
from math import radians, tan

import numpy as np
import pytest

from digitalmodel.subsea.survey_qa import Acquisition, calibrate, synthetic_survey
from digitalmodel.subsea.survey_qa.contours import slope_samples

SLOPE, DEPTH, FAST, SLOW = 0.25, 20.0, 6.0, 2.0
PITCH, LATENCY = 1.0, 0.08


def line(true_x, *, speed, sign, origin=0.0):
    """Reported (x, z) of a nadir profile on z = DEPTH + SLOPE * (x - origin)."""
    true_x = np.asarray(true_x, dtype=float) + origin
    z = DEPTH + SLOPE * (true_x - origin)
    return true_x + sign * (speed * LATENCY + z * tan(radians(PITCH))), z


def lines(origin=0.0):
    wide = np.arange(-10, 21) * 0.5  # -5 m to +10 m in 0.5 m steps
    return (
        line([0.0, 6.0, 12.0], speed=FAST, sign=1, origin=origin),
        line(wide * 4, speed=SLOW, sign=1, origin=origin),
        line(wide * 4, speed=FAST, sign=-1, origin=origin),
    )


@pytest.fixture
def survey():
    metadata = Acquisition((0, 0, 1), (1500,), (0, 1, 2), (0, 1, 2), SLOPE, 0)
    return synthetic_survey(
        metadata, depth_m=DEPTH, speeds_m_s=(FAST, SLOW), across_m=(-10, 0, 10),
        roll_deg=0.5, pitch_deg=PITCH, yaw_deg=1.5, latency_s=LATENCY,
    )


def test_matched_profiles_reproduce_the_contours_and_biases(survey):
    rows = slope_samples(*lines())
    # Fast pings at x = 0, 6, 12 m sit at 20, 21.5 and 23 m depth.
    assert [row.depth_m for row in rows] == pytest.approx([20, 21.5, 23])
    for got, want in zip(rows, survey.slope_samples):
        assert (got.fast_x_m, got.slow_x_m, got.reverse_x_m) == pytest.approx(
            (want.fast_x_m, want.slow_x_m, want.reverse_x_m), abs=1e-12
        )
    result = calibrate(replace(survey, slope_samples=rows), order="Special")
    assert result.latency_s == pytest.approx(LATENCY, abs=1e-12)
    assert result.pitch_deg == pytest.approx(PITCH, abs=1e-12)


def test_pitch_does_not_depend_on_the_map_origin(survey):
    near = slope_samples(*lines())
    far = slope_samples(*lines(origin=500_000.0))
    for a, b in zip(near, far):
        # Same slope, 500 km east: shifts agree to the float spacing at 500 km.
        assert a.fast_x_m - a.reverse_x_m == pytest.approx(b.fast_x_m - b.reverse_x_m, abs=1e-9)
        assert a.fast_x_m - a.slow_x_m == pytest.approx(b.fast_x_m - b.slow_x_m, abs=1e-9)
    shifted = replace(survey, slope_samples=far)
    assert calibrate(shifted, order="1a").pitch_deg == pytest.approx(PITCH, abs=1e-9)


def test_depth_on_a_profile_end_counts_as_on_it():
    # The other line's shallow end is 0.1 * 3 = 0.30000000000000004 m, built
    # from decimals; the fast 0.3 m sounding lies on it, not outside it.
    fast = ([0.0, 1.0, 2.0], [0.3, 0.4, 0.5])
    other = ([5.0, 6.0, 7.0], [0.1 * 3, 0.4, 0.5])
    rows = slope_samples(fast, other, other)
    assert [row.depth_m for row in rows] == pytest.approx([0.3, 0.4, 0.5])
    assert [row.slow_x_m for row in rows] == [5.0, 6.0, 7.0]


def test_first_last_and_outside_soundings():
    fast = ([0.0, 1.0, 2.0, 3.0], [9.0, 10.0, 11.0, 12.5])
    other = ([1.0, 3.0], [12.0, 10.0])  # reversed order, depth falling with x
    rows = slope_samples(fast, other, other)
    # 9 m and 12.5 m are outside 10-12 m; 10 m (first end) and 11 m stay.
    assert [(r.depth_m, r.slow_x_m) for r in rows] == [(10.0, 3.0), (11.0, 2.0)]


def test_numpy_integer_profiles_are_accepted():
    x = np.array([0, 4, 8], dtype=np.int32)
    z = np.array([20, 21, 22], dtype=np.int32)
    rows = slope_samples((x, z), (x + 1, z), (x - 1, z))
    assert [r.fast_x_m - r.slow_x_m for r in rows] == [-1.0, -1.0, -1.0]


GOOD = ([0.0, 1.0, 2.0], [20.0, 21.0, 22.0])


@pytest.mark.parametrize(
    "bad,error",
    [
        (([0.0, 1.0, 2.0], [20.0, float("nan"), 22.0]), "finite"),
        (([0.0, True, 2.0], [20.0, 21.0, 22.0]), "x_m"),
        (([0.0, 1.0, 2.0], [20.0, None, 22.0]), "depth"),
        (([0.0, 1.0, 2.0], [20.0, 21.0 + 1j, 22.0]), "depth"),
        (([0.0, 1.0, 2.0], ["20", "21", "22"]), "depth"),
        (([0.0, 1.0, 2.0], np.ma.masked_array([20.0, 21.0, 22.0], [0, 1, 0])), "depth"),
        (([0.0, 1.0, 2.0], np.array([1, 2, 3], dtype="timedelta64[s]")), "depth"),
        (([0.0, 1.0, 2.0], [20.0, 21.0]), "same length"),
        (([0.0], [20.0]), "two soundings"),
        (([0.0, 1.0, 1.0], [20.0, 21.0, 22.0]), "distinct"),
        (([0.0, 1.0, 2.0], [20.0, 20.0, 20.0]), "slope"),
        (([0.0, 1.0, 2.0], [20.0, 22.0, 21.0]), "slope"),
        (([0.0, 1.0, 2.0], [-1.0, 0.0, 1.0]), "non-negative"),
        ([[0.0, 1.0, 2.0]], "pair"),
        (None, "pair"),
    ],
)
def test_bad_profiles_are_refused_on_every_line(bad, error):
    for args in ((bad, GOOD, GOOD), (GOOD, bad, GOOD), (GOOD, GOOD, bad)):
        with pytest.raises(ValueError, match=error):
            slope_samples(*args)


def test_lines_that_share_no_depths_are_refused():
    with pytest.raises(ValueError, match="fewer than two"):
        slope_samples(GOOD, ([0.0, 1.0], [30.0, 31.0]), GOOD)


def test_interior_depth_near_endpoint_preserves_identical_profiles():
    # Each exact depth match has zero shift, even 2 micrometres from the end.
    profile = ([0, 1, 2], [3000, 3000.000002, 3000.1])
    rows = slope_samples(profile, profile, profile)
    assert rows[1].slow_x_m == rows[1].reverse_x_m == rows[1].fast_x_m == 1
