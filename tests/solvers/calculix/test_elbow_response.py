"""Peak moment and ovalization from an elbow bending run (#6444).

Hand values only: synthetic curves and rings, no paper data.
"""

import math

import numpy as np
import pytest

from digitalmodel.solvers.calculix.elbow_response import (
    peak_moment,
    ring_ovalization,
)

# Synthetic moment (kN m) against end rotation (rad): rises, peaks, falls.
ROT = [0.0, 0.01, 0.02, 0.03, 0.04, 0.05]
MOM = [0.0, 15.0, 22.0, 24.63, 23.9, 20.0]


def test_peak_is_the_limit_point_and_is_passed():
    p = peak_moment(ROT, MOM)
    assert (p.index, p.rotation, p.moment, p.passed) == (3, 0.03, 24.63, True)
    assert p.post_peak_drop == pytest.approx((24.63 - 20.0) / 24.63, abs=1e-12)


def test_run_stopped_before_the_peak_is_not_passed():
    p = peak_moment(ROT[:4], MOM[:4])
    assert (p.index, p.passed, p.post_peak_drop) == (3, False, 0.0)


def test_plateau_takes_the_first_maximum_and_is_not_passed():
    p = peak_moment([0.0, 1.0, 2.0], [0.0, 5.0, 5.0])
    assert (p.index, p.passed) == (1, False)


def test_numpy_integer_and_float32_inputs():
    p = peak_moment(np.arange(4, dtype=np.int32), np.array([0, 3, 7, 6], dtype=np.int32))
    assert (p.index, p.rotation, p.moment, p.passed) == (2, 2.0, 7.0, True)
    assert type(p.moment) is float and type(p.rotation) is float
    p32 = peak_moment(np.array(ROT, dtype=np.float32), np.array(MOM, dtype=np.float32))
    assert p32.index == 3


@pytest.mark.parametrize(
    "rot, mom",
    [
        ([0.0, 0.01, float("nan")], [0.0, 1.0, 2.0]),  # NaN rotation
        ([0.0, 0.01, 0.02], [0.0, float("inf"), 2.0]),  # infinite moment
        ([0.0, 0.01, 0.02], [0.0, None, 2.0]),  # missing value
        ([0.0, 0.01, 0.02], [0.0, True, 2.0]),  # boolean
        ([0.0, 0.01, 0.02], [0.0, "1.0", 2.0]),  # text
        ([0.0, 0.02, 0.01], [0.0, 1.0, 2.0]),  # rotation not increasing
        ([0.0, 0.01, 0.01], [0.0, 1.0, 2.0]),  # repeated rotation
        ([0.0, 0.01], [0.0, 1.0, 2.0]),  # length mismatch
        ([0.0], [0.0]),  # too short
        ([], []),  # missing column
        ([0.0, 0.01, 0.02], [0.0, -1.0, -2.0]),  # no positive moment
    ],
)
def test_bad_curves_rejected(rot, mom):
    with pytest.raises(ValueError):
        peak_moment(rot, mom)


def _ellipse(a, b, n=360, phase=0.3):
    t = np.linspace(0.0, 2.0 * math.pi, n, endpoint=False)
    return np.column_stack([a * np.cos(t + phase), b * np.sin(t + phase)])


def test_circle_has_zero_ovalization():
    o = ring_ovalization(_ellipse(100.0, 100.0), 200.0)
    assert o.d_max == pytest.approx(200.0, rel=1e-4)
    assert o.d_min == pytest.approx(200.0, rel=1e-4)
    assert o.ovalization == pytest.approx(0.0, abs=1e-4)


def test_ellipse_hand_value():
    # Semi-axes 105 and 95 mm, nominal D 200 mm: (210 - 190) / 200 = 0.1.
    o = ring_ovalization(_ellipse(105.0, 95.0), 200.0)
    assert o.d_max == pytest.approx(210.0, rel=1e-4)
    assert o.d_min == pytest.approx(190.0, rel=1e-4)
    assert o.ovalization == pytest.approx(0.1, abs=1e-4)


def test_square_exact_widths_and_rotation_invariance():
    sq = np.array([[0, 0], [2, 0], [2, 2], [0, 2]], dtype=np.int32)
    o = ring_ovalization(sq, np.int32(2))
    assert o.d_max == pytest.approx(math.sqrt(8.0), abs=1e-12)
    assert o.d_min == pytest.approx(2.0, abs=1e-12)
    c, s = math.cos(0.7), math.sin(0.7)
    turned = sq @ np.array([[c, -s], [s, c]]).T + 5.0
    assert ring_ovalization(turned, 2.0).d_min == pytest.approx(2.0, abs=1e-12)


@pytest.mark.parametrize(
    "points, d0",
    [
        ([[0, 0], [1, 0], [float("nan"), 1]], 1.0),  # NaN coordinate
        ([[0, 0], [1, 0], [0, 1]], 0.0),  # zero nominal diameter
        ([[0, 0], [1, 0], [0, 1]], float("nan")),  # NaN nominal diameter
        ([[0, 0], [1, 0], [0, 1]], True),  # boolean diameter
        ([[0, 0], [1, 0]], 1.0),  # too few points
        ([[0, 0], [1, 1], [2, 2]], 1.0),  # collinear, no ring
        ([[0, 0, 0], [1, 0, 0], [0, 1, 0]], 1.0),  # not 2-D section coordinates
        ([[0, 0], [1, None], [0, 1]], 1.0),  # missing coordinate
    ],
)
def test_bad_rings_rejected(points, d0):
    with pytest.raises(ValueError):
        ring_ovalization(points, d0)
