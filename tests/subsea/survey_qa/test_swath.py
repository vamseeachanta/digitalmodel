"""Beam-by-beam reciprocal roll lines and the roll fit from beam means, #2955."""

from math import isclose

import numpy as np
import pytest

from digitalmodel.subsea.survey_qa.swath import (
    SwathLine,
    estimate_roll_from_lines,
    flat_roll_line,
)

BEAMS = tuple(0.5 * k for k in range(-40, 41))  # -20 m to +20 m, 0.5 m steps
DEPTH, ROLL = 20.0, 0.5  # issue #2955 worked example: roll 0.5 deg


def pair(roll=ROLL, **kw):
    return (flat_roll_line(DEPTH, roll, 1, BEAMS, 5, **kw),
            flat_roll_line(DEPTH, roll, -1, BEAMS, 5))


def test_generator_writes_the_planar_roll_model():
    line = flat_roll_line(DEPTH, ROLL, 1, (-10.0, 0.0, 10.0), 2)
    assert line.beam_m.tolist() == [-10.0, 0.0, 10.0, -10.0, 0.0, 10.0]
    # Hand value: 20 + 10 * tan(0.5 deg) = 20 + 10 * 0.00872687 = 20.0872687 m.
    assert isclose(line.depth_m[2], 20.0872687, rel_tol=1e-8)
    assert line.depth_m[1] == DEPTH


@pytest.mark.parametrize("roll", [ROLL, -ROLL, 0.0, 40.0])
def test_roll_is_recovered_from_reciprocal_beam_means(roll):
    first, second = pair(roll)
    assert isclose(estimate_roll_from_lines(first, second), roll, rel_tol=1e-9, abs_tol=1e-12)
    # w is in each vessel's own frame, so the line order does not matter.
    assert isclose(estimate_roll_from_lines(second, first), roll, rel_tol=1e-9, abs_tol=1e-12)


def test_ping_noise_averages_out_per_beam():
    n = len(BEAMS)
    # Zero-mean per beam across five pings: +e, -e, +e, -e, 0.
    noise = np.concatenate([s * np.full(n, 0.03) for s in (1, -1, 1, -1, 0)])
    first, second = pair(noise_m=noise)
    assert isclose(estimate_roll_from_lines(first, second), ROLL, rel_tol=1e-9)


def test_numpy_integer_and_float_inputs():
    first = flat_roll_line(np.float32(DEPTH), np.float64(ROLL), np.int32(1),
                           np.array(BEAMS), np.int64(3))
    second = flat_roll_line(DEPTH, ROLL, np.int8(-1), list(BEAMS), 3.0)
    assert isclose(estimate_roll_from_lines(first, second), ROLL, rel_tol=1e-9)


def test_unpaired_first_and_last_beams_are_refused():
    first = flat_roll_line(DEPTH, ROLL, 1, BEAMS, 2)
    for beams in (BEAMS[1:], BEAMS[:-1], BEAMS[:40] + BEAMS[41:]):
        with pytest.raises(ValueError, match="same beam positions"):
            estimate_roll_from_lines(first, flat_roll_line(DEPTH, ROLL, -1, beams, 2))


def test_beams_built_from_decimal_steps_still_pair():
    # 0.1 * 3 is 0.30000000000000004, 0.3 is not: an edge counts as on it.
    first = flat_roll_line(DEPTH, ROLL, 1, [0.1 * k for k in range(-3, 4)], 2)
    second = flat_roll_line(DEPTH, ROLL, -1, [-0.3, -0.2, -0.1, 0.0, 0.1, 0.2, 0.3], 2)
    assert isclose(estimate_roll_from_lines(first, second), ROLL, rel_tol=1e-6)


def test_same_heading_lines_are_refused():
    first = flat_roll_line(DEPTH, ROLL, 1, BEAMS, 2)
    with pytest.raises(ValueError, match="reciprocal headings"):
        estimate_roll_from_lines(first, first)
    with pytest.raises(ValueError, match="SwathLine"):
        estimate_roll_from_lines(first, (first.beam_m, first.depth_m))


BAD = [True, np.bool_(False), float("nan"), float("inf"), None, "1", 1 + 0j,
       np.timedelta64(1, "s"), np.datetime64("2026-01-01")]


@pytest.mark.parametrize("bad", BAD)
@pytest.mark.parametrize("slot", range(4))
def test_bad_scalars_are_refused(bad, slot):
    args = [DEPTH, ROLL, 1, BEAMS, 2]
    args[[0, 1, 2, 4][slot]] = bad
    with pytest.raises((TypeError, ValueError)):
        flat_roll_line(*args)


@pytest.mark.parametrize("name,value", [
    ("depth", 0.0), ("depth", -1.0), ("roll", 90.0), ("roll", -90.0),
    ("sign", 0), ("sign", 2), ("pings", 0), ("pings", 1.5),
])
def test_scalar_limits_are_refused(name, value):
    kw = dict(depth=DEPTH, roll=ROLL, sign=1, pings=2) | {name: value}
    with pytest.raises(ValueError):
        flat_roll_line(kw["depth"], kw["roll"], kw["sign"], BEAMS, kw["pings"])


@pytest.mark.parametrize("beams", [
    [], [0.0], [0.0, 0.0], [1.0, np.nan], [1.0, True], ["1", "2"], [[1.0, 2.0]],
    np.ma.masked_array([1.0, 2.0], mask=[0, 1]), [1 + 0j, 2.0],
    np.array([1, 2], dtype="timedelta64[s]"),
])
def test_bad_beams_are_refused(beams):
    with pytest.raises((TypeError, ValueError)):
        flat_roll_line(DEPTH, ROLL, 1, beams, 2)


def test_bad_lines_and_noise_are_refused():
    with pytest.raises(ValueError, match="one value per sounding"):
        flat_roll_line(DEPTH, ROLL, 1, BEAMS, 2, noise_m=[0.0])
    with pytest.raises((TypeError, ValueError)):
        flat_roll_line(DEPTH, ROLL, 1, (0.0, 1.0), 1, noise_m=[np.nan, 0.0])
    # A sounding at or above the surface is refused, as is a deep enough roll.
    with pytest.raises(ValueError, match="non-negative"):
        flat_roll_line(1.0, 45.0, 1, (-2.0, 2.0), 1)
    with pytest.raises(ValueError, match="depth_m must be positive"):
        SwathLine(1, (0.0, 1.0), (0.0, 20.0))
    with pytest.raises(ValueError, match="same length"):
        SwathLine(1, (0.0, 1.0), (20.0,))
    with pytest.raises((TypeError, ValueError)):
        SwathLine(True, (0.0, 1.0), (20.0, 20.0))


@pytest.mark.parametrize("raw", [bytearray(b"12"), memoryview(b"12")])
def test_raw_bytes_are_not_soundings(raw):
    # ASCII 49, 50 are neither measured depths nor offsets in metres.
    with pytest.raises(ValueError, match="depth_m"):
        SwathLine(1, [-1, 1], raw)
    with pytest.raises(ValueError, match="noise_m"):
        flat_roll_line(20, 0, 1, [-1, 1], 1, noise_m=raw)
