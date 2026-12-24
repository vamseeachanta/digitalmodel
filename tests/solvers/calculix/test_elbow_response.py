"""Peak moment and ovalization from an elbow bending run (#6444).

Hand values only: synthetic curves and rings, no paper data.
"""

import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.solvers.calculix import elbow_response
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
    p = peak_moment(
        np.arange(4, dtype=np.int32), np.array([0, 3, 7, 6], dtype=np.int32)
    )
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


# --- Follow-up to #6653 (after-merge read) ---------------------------------


@pytest.mark.parametrize(
    "mom",
    [
        [0.0, 5.0, 4.0, 5.0],  # dips, then back to the peak at the last point
        [0.0, 1.23456e4, 1.23455e4, 1.23456e4],  # rounded plateau output
    ],
)
def test_last_point_equal_to_peak_is_not_passed(mom):
    p = peak_moment(list(range(len(mom))), mom)
    assert p.passed is False
    assert p.post_peak_drop == 0.0
    assert (p.index, p.moment) == (1, mom[1])  # first maximum, value unchanged


def test_last_point_tie_numpy_integers():
    p = peak_moment(
        np.arange(4, dtype=np.int64), np.array([0, 5, 4, 5], dtype=np.int64)
    )
    assert (p.index, p.moment, p.passed, p.post_peak_drop) == (1, 5.0, False, 0.0)


def test_last_point_below_peak_still_passed():
    # (5 - 4) / 5 = 0.2
    p = peak_moment([0, 1, 2, 3], [0, 5, 3, 4])
    assert p.passed is True
    assert p.post_peak_drop == pytest.approx(0.2, abs=1e-15)


def test_drop_tol_judges_a_noisy_plateau():
    last = 5.0 - 1e-15  # rounds to 5 - 2**-50 = 5 - 8.88e-16
    p = peak_moment([0, 1, 2, 3], [0, 5, 5, last])
    assert p.passed is True  # default drop_tol=0 keeps the strict rule
    assert p.post_peak_drop == pytest.approx(2.0**-50 / 5.0, rel=1e-12)  # 1.776e-16
    q = peak_moment([0, 1, 2, 3], [0, 5, 5, last], drop_tol=1e-6)
    assert (q.passed, q.post_peak_drop) == (False, 0.0)
    # A real drop of 0.2 passes a 1e-6 tolerance.
    r = peak_moment([0, 1, 2, 3], [0, 5, 3, 4], drop_tol=1e-6)
    assert r.passed is True and r.post_peak_drop == pytest.approx(0.2, abs=1e-15)


@pytest.mark.parametrize("tol", [-1e-6, 1.0, float("nan"), None, True, "1e-6"])
def test_bad_drop_tol_rejected(tol):
    with pytest.raises(ValueError):
        peak_moment([0, 1, 2], [0, 5, 4], drop_tol=tol)


@pytest.mark.parametrize(
    "rot, mom",
    [
        (None, None),  # no columns at all
        (5.0, 5.0),  # scalars, not columns
        ([0, 1, np.timedelta64(100, "s")], [0, 5, 4]),  # duration, not a number
        ([0, 1, np.timedelta64("NaT")], [0, 5, 4]),  # missing duration
        pytest.param([0, 1, 2], [0, 10**400, 4], id="int-too-large"),
        ([0, 1, 2], [-1.7e308, 1.7e308, -1.7e308]),  # drop overflows to inf
        ([0, 1, 2], {"a": 1, "b": 2, "c": 3}),  # mapping, not a column
    ],
)
def test_more_bad_curves_raise_value_error(rot, mom):
    with pytest.raises(ValueError):
        peak_moment(rot, mom)


def test_fully_missing_column_rejected():
    pd = pytest.importorskip("pandas")
    df = pd.DataFrame({"rot": [0.0, 0.01, 0.02], "mom": [np.nan, np.nan, np.nan]})
    with pytest.raises(ValueError):
        peak_moment(df["rot"], df["mom"])
    df["mom"] = pd.array([pd.NA, pd.NA, pd.NA], dtype="Int64")
    with pytest.raises(ValueError):
        peak_moment(df["rot"], df["mom"])


SQUARE = [[0, 0], [2, 0], [2, 2], [0, 2]]


@pytest.mark.parametrize(
    "points, d0",
    [
        (None, 1.0),  # no points at all
        (5.0, 1.0),  # scalar, not points
        ([[0, 0], 5, [0, 1]], 1.0),  # scalar row
        ([[0, 0], {"x": 1, "y": 0}, [0, 1]], 1.0),  # mapping row
        ([[0, 0], [1, np.timedelta64(100, "s")], [0, 1]], 1.0),  # duration
        (SQUARE, np.timedelta64(100, "s")),  # duration diameter
        pytest.param(SQUARE, 10**400, id="int-too-large"),
        (SQUARE, 5e-324),  # ovalization would be inf
        ([[-1e308, 0], [1e308, 0], [0, 1e308]], 1.0),  # width overflows to inf
    ],
)
def test_more_bad_rings_raise_value_error(points, d0):
    with pytest.raises(ValueError):
        ring_ovalization(points, d0)


def test_ring_numpy_integer_types():
    # Square side 2: d_max = sqrt(8), d_min = 2, ovalization (sqrt(8) - 2) / 2.
    o = ring_ovalization(np.array(SQUARE, dtype=np.int64), np.int64(2))
    assert o.ovalization == pytest.approx((math.sqrt(8.0) - 2.0) / 2.0, abs=1e-12)


def test_inward_dent_hidden_by_hull_widths_as_documented():
    # R = 100 mm ring, 360 nodes, Gaussian dent 20 mm deep, sigma 0.1 rad at
    # the top. The diameter through the dent is 180 mm: (200 - 180) / 200 =
    # 0.10, but the hull widths give only d_max 200, d_min 196.05, 0.0198.
    t = np.linspace(0.0, 2.0 * math.pi, 360, endpoint=False)
    r = 100.0 - 20.0 * np.exp(-0.5 * ((t - math.pi / 2.0) / 0.1) ** 2)
    o = ring_ovalization(np.column_stack([r * np.cos(t), r * np.sin(t)]), 200.0)
    assert (200.0 - (r[90] + r[270])) / 200.0 == pytest.approx(0.10, abs=1e-12)
    assert o.d_max == pytest.approx(200.0, abs=1e-9)
    assert o.d_min == pytest.approx(196.049, abs=1e-3)
    assert o.ovalization == pytest.approx(0.0198, abs=1e-4)


def test_no_type_name_bool_check_6682():
    # Issue #6682: under NumPy 2 type(np.True_).__name__ is "bool", not
    # "bool_", so a type-name check lets np.True_ through as 1.0. Refuse
    # NumPy booleans with isinstance(value, (bool, np.bool_)).
    text = Path(elbow_response.__file__).read_text(encoding="utf-8")
    assert '"bool_"' not in text


@pytest.mark.parametrize("flag", [np.True_, np.False_])
def test_numpy_bool_refused_6682(flag):
    with pytest.raises(ValueError):
        peak_moment([0.0, 0.01, 0.02], [0.0, flag, 2.0])
    with pytest.raises(ValueError):
        ring_ovalization([[0, 0], [1, 0], [0, 1]], flag)
