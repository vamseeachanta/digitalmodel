"""After-merge read of #7546: ``bend_geometry`` input domain.

A NaN or infinite vertex coordinate used to pass as a straight vertex (the
clamp ``max(-1, min(1, nan))`` gives 1.0, so theta = 0) and returned a finite
``minimum_straight_m``: a radius that cannot fit passed. Every input is now
checked with :mod:`digitalmodel.common.validate`. Geometry is synthetic.
"""
import datetime
import math
from collections import deque

import numpy as np
import pandas as pd
import pytest

from digitalmodel.subsea.jumper_tools.jumper_cases import bend_geometry

# The PR's inverted-U: legs 4 m, run 30 m. At R = 100 m each 90 degree bend
# needs 100 m of tangent on a 4 m leg, so the radius is refused.
U = [(0.0, 0.0, 0.0), (0.0, 0.0, 4.0), (30.0, 0.0, 4.0), (30.0, 0.0, 0.0)]


def _with_extra_top_vertex(x):
    return U[:2] + [(x, 0.0, 4.0)] + U[2:]


def test_control_radius_refused_without_extra_vertex():
    with pytest.raises(ValueError, match="overlap"):
        bend_geometry(U, 100.0)


@pytest.mark.parametrize("bad", [math.nan, math.inf, -math.inf])
def test_non_finite_interior_vertex_refused(bad):
    with pytest.raises(ValueError, match="vertices must be finite"):
        bend_geometry(_with_extra_top_vertex(bad), 100.0)


@pytest.mark.parametrize("where", [0, -1])
@pytest.mark.parametrize("bad", [math.nan, math.inf])
def test_non_finite_end_vertex_refused(where, bad):
    vertices = [list(v) for v in U]
    vertices[where][0] = bad
    # A fitting radius, so only the coordinate check can refuse it.
    with pytest.raises(ValueError, match="vertices must be finite"):
        bend_geometry(vertices, 1.0)


@pytest.mark.parametrize("bad", [
    np.nan, np.float32("nan"), None, True, np.True_, "1.0", "abc",
    complex(1.0, 0.0), np.timedelta64(1, "s"), np.datetime64("2026-01-01"),
    datetime.timedelta(seconds=1), datetime.date(2026, 1, 1),
])
def test_bad_coordinate_refused(bad):
    vertices = [[0.0, 0.0, 0.0], [0.0, 0.0, 4.0], [30.0, 0.0, 4.0]]
    vertices[1][1] = bad
    with pytest.raises(ValueError):
        bend_geometry(vertices, 1.0)


def test_masked_coordinate_refused():
    vertices = np.ma.masked_array(np.array(U), mask=False)
    vertices[1, 0] = np.ma.masked
    with pytest.raises(ValueError):
        bend_geometry(vertices, 1.0)


def test_fully_missing_column_refused():
    pd = pytest.importorskip("pandas")
    frame = pd.DataFrame(U, columns=["x", "y", "z"])
    frame["z"] = np.nan
    with pytest.raises(ValueError, match="vertices must be finite"):
        bend_geometry(frame, 1.0)


def test_missing_coordinate_on_one_vertex_refused():
    with pytest.raises(ValueError):
        bend_geometry([(0.0, 0.0, 0.0), (0.0, 0.0), (30.0, 0.0, 4.0)], 1.0)


@pytest.mark.parametrize("bad", [[(0.0,), (1.0,), (2.0,)], [(0.0,) * 4, (1.0,) * 4],
                                 [0.0, 1.0, 2.0], "0,0;1,1"])
def test_points_must_be_2d_or_3d(bad):
    with pytest.raises(ValueError):
        bend_geometry(bad, 1.0)


def test_integer_and_numpy_inputs_match_floats():
    reference = bend_geometry(U, 1.0)
    assert bend_geometry(np.array(U, dtype=np.int64), np.int64(1)) == reference
    assert bend_geometry(np.array(U, dtype=np.float32), np.float32(1.0)) == reference
    assert bend_geometry([[int(c) for c in v] for v in U], np.array(1.0)) == reference
    # Hand check: 38 m sharp, less 4 x 1 m of tangent, plus two quarter arcs of R = 1.
    assert reference["length_m"] == pytest.approx(38.0 - 4.0 + math.pi, rel=1e-12)


@pytest.mark.parametrize("bad", [
    np.ma.masked, np.timedelta64(1, "s"), datetime.timedelta(seconds=1),
    datetime.datetime(2026, 1, 1), complex(1.0, 0.0), "1.0", None, np.True_,
    np.float64("nan"), math.inf, 10 ** 400,
])
def test_bad_radius_refused_with_value_error(bad):
    with pytest.raises(ValueError):
        bend_geometry(U, bad)


def test_leg_product_overflow_refused():
    # Legs of 1e200 m: the cosine's denominator 1e400 overflows a float, and
    # main read the angle as 90 degrees with a cosine of 0.
    with pytest.raises(ValueError, match="fit in a float"):
        bend_geometry([(0.0, 0.0), (1e200, 0.0), (2e200, 0.0)], 1.0)


def test_leg_overflow_refused():
    # Finite coordinates 3e308 m apart: math.dist gives an infinite leg.
    with pytest.raises(ValueError, match="fit in a float"):
        bend_geometry([(-1.5e308, 0.0), (0.0, 0.0), (1.5e308, 0.0)], 1.0)


def test_length_overflow_refused():
    # Finite legs 1e308, 1e-10, 1e308 m with finite products: the sum is 2e308.
    vertices = [(0.0, 0.0, 0.0), (1e308, 0.0, 0.0), (1e308, 1e-10, 0.0), (1e308, 1e-10, 1e308)]
    with pytest.raises(ValueError, match="fit in a float"):
        bend_geometry(vertices, 1e-12)


def test_tolerance_clamps_overlap_within_1e_9_of_the_leg():
    # Docstring: an overlap up to 1e-9 of the leg is rounding; the straight is 0.
    dip = [(0.0, 0.0), (0.0, 2.0), (2.0, 2.0)]
    g = bend_geometry(dip, 2.0 * (1 + 1e-10))
    assert g["minimum_straight_m"] == 0.0
    with pytest.raises(ValueError, match="overlap"):
        bend_geometry(dip, 2.0 * (1 + 1e-8))


@pytest.mark.parametrize("hidden", [0, 4])
def test_masked_row_in_deque_is_refused(hidden):
    middle = np.ma.array([3, hidden], mask=[False, True])
    with pytest.raises(ValueError, match="vertices"):
        bend_geometry(deque([(0, 0), middle, (3, 8)]), 4.0)


def test_duration_row_is_not_a_length():
    durations = pd.Series(pd.to_timedelta([3, 4], unit="s"))
    with pytest.raises(ValueError, match="vertices"):
        bend_geometry([(0.0, 0.0), durations], 1.0)
