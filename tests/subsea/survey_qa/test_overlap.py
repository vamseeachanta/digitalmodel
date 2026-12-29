"""Gridded overlap of two lines against the S-44 depth TVU, #2955."""

from math import hypot, isclose, radians, tan

import numpy as np
import pytest

from digitalmodel.subsea.survey_qa.overlap import _index, grid_overlap

DEPTH, ROLL = 20.0, 0.5  # issue #2955 worked example: roll 0.5 deg
Y = np.arange(-20.0, 21.0)  # beams at whole metres, one per 1 m cell


def reciprocal(roll=ROLL, x0=0.0):
    # Reciprocal lines along x = x0; z = d + w*tan(r) with w = s*y.
    x = np.full(Y.size, x0)
    t = tan(radians(roll))
    return (x, Y, DEPTH + Y * t), (x, Y, DEPTH - Y * t)


def test_uncorrected_roll_fails_special_order_and_corrected_passes():
    # Hand value: outer cell y = 20 m, gap = 2*20*tan(0.5 deg) = 40*0.00872687 = 0.349075 m;
    # Special limit = hypot(0.25, 0.0075*20) = 0.2915476 m.
    bad = grid_overlap(*reciprocal(), cell_m=1.0, order="Special")
    assert bad.cells == 41
    assert isclose(bad.max_difference_m, 0.349075, rel_tol=1e-6)
    assert isclose(bad.worst_limit_m, 0.2915476, rel_tol=1e-6)
    assert not bad.within_limit
    good = grid_overlap(*reciprocal(0.0), cell_m=1.0, order="Special")
    assert good.max_difference_m == 0.0 and good.within_limit
    assert isclose(good.margin_m, hypot(0.25, 0.15), rel_tol=1e-9)


def test_rms_of_cell_differences():
    one = grid_overlap((np.array([0.0, 1.0]), np.zeros(2), np.array([10.0, 10.0])),
                       (np.array([0.0, 1.0]), np.zeros(2), np.array([10.3, 9.6])),
                       cell_m=1.0, order="1a")
    # Hand value: gaps 0.3 and 0.4 m, rms = sqrt((0.09 + 0.16) / 2) = 0.3535534 m.
    assert isclose(one.rms_difference_m, 0.3535534, rel_tol=1e-6)
    assert isclose(one.max_difference_m, 0.4, rel_tol=1e-9)


def test_cell_mean_is_used_and_unshared_cells_are_left_out():
    first = (np.array([0.2, 0.7, 5.5]), np.zeros(3), np.array([10.0, 10.2, 99.0]))
    second = (np.array([0.5]), np.zeros(1), np.array([10.1]))
    one = grid_overlap(first, second, cell_m=1.0, order="2")
    assert one.cells == 1 and isclose(one.max_difference_m, 0.0, abs_tol=1e-12)


def test_a_gap_exactly_on_the_limit_counts_as_within():
    a, b = 0.5, 0.013  # Order 1a; depths built from decimals as callers do
    mean = 0.1 * 9  # rounds to a margin of -1.1e-16 m, on the limit
    gap = hypot(a, b * mean)
    one = grid_overlap((np.zeros(1), np.zeros(1), np.array([mean - gap / 2])),
                       (np.zeros(1), np.zeros(1), np.array([mean + gap / 2])),
                       cell_m=1.0, order="1a")
    assert isclose(one.margin_m, 0.0, abs_tol=1e-12) and one.within_limit


def test_a_position_on_a_cell_edge_counts_as_on_it():
    # 0.3 / 0.1 = 2.9999999999999996 in floats: the sounding is on the edge of cell 3.
    first = (np.array([0.0, 0.3]), np.zeros(2), np.array([10.0, 10.0]))
    second = (np.array([0.0, 0.35]), np.zeros(2), np.array([10.0, 10.0]))
    assert grid_overlap(first, second, cell_m=0.1, order="2").cells == 2
    # The first and last elements: a cell edge at the grid's far end.
    last = (np.array([0.0, 0.1 * 3]), np.zeros(2), np.array([10.0, 10.0]))
    assert grid_overlap(last, second, cell_m=0.1, order="2").cells == 2


def test_result_does_not_depend_on_the_map_origin():
    near = grid_overlap(*reciprocal(), cell_m=1.0, order="Special")
    far = grid_overlap(*reciprocal(x0=500e3), cell_m=1.0, order="Special")
    assert far.cells == near.cells
    assert isclose(far.max_difference_m, near.max_difference_m, rel_tol=1e-12)


def test_zero_coordinates_preserve_strict_underflow_setting():
    with np.errstate(under="raise"):
        result = grid_overlap(
            ([0.0], [0.0], [10.0]), ([0.0], [0.0], [10.4]),
            cell_m=0.1, order="Special",
        )
        assert np.geterr()["under"] == "raise"
    assert result.cells == 1
    assert result.max_difference_m == pytest.approx(0.4)
    assert result.margin_m == pytest.approx(hypot(0.25, 0.0075 * 10.2) - 0.4)
    assert not result.within_limit


@pytest.mark.parametrize("y", [4_000_000.0, 4_500_000.0])
def test_northing_translation_preserves_special_order_failure(y):
    first = ([0, 0], [y, y + 0.1], [10, 10.4])
    second = ([0, 0], [y, y + 0.15], [10, 10])
    with np.errstate(under="raise"):
        result = grid_overlap(first, second, cell_m=0.1, order="Special")
    # IHO S-44 ed. 6.2.0 Table 1, Special, outer-cell mean depth 10.2 m.
    assert result.cells == 2
    assert result.max_difference_m == pytest.approx(0.4)
    assert result.margin_m == pytest.approx(hypot(0.25, 0.0075 * 10.2) - 0.4)
    assert not result.within_limit
    # A sounding 1 mm short of the edge still belongs to the first cell.
    inside = ([0, 0], [y, y + 0.099], [10, 10.4])
    assert grid_overlap(inside, second, cell_m=0.1, order="Special").cells == 1


@pytest.mark.parametrize("values, origin, cell", [
    (np.array([np.nan]), 0, 1),
    (np.array([0]), np.bool_(False), 1),
    (np.array([0]), 0, True),
])
def test_index_rejects_invalid_grid_inputs(values, origin, cell):
    with pytest.raises(ValueError):
        _index(values, origin, cell)


def test_numpy_integer_inputs_are_accepted():
    x = np.array([0, 1], dtype=np.int32)
    one = grid_overlap((x, x, np.array([10, 10], dtype=np.int32)),
                       (x, x, np.array([10, 11], dtype=np.int64)),
                       cell_m=np.int32(1), order="2")
    assert one.cells == 2 and isclose(one.max_difference_m, 1.0, rel_tol=1e-12)


OK = (np.zeros(2), np.zeros(2), np.full(2, 10.0))


@pytest.mark.parametrize("bad", [
    (np.array([0.0, np.nan]), np.zeros(2), np.full(2, 10.0)),
    (np.zeros(2), [0.0, None], np.full(2, 10.0)),
    (np.zeros(2), np.zeros(2), np.array([10.0, 0.0])),
    (np.zeros(2), np.zeros(2), np.array([10.0, -1.0])),
    (np.array([True, False]), np.zeros(2), np.full(2, 10.0)),
    (np.zeros(2), np.zeros(2), np.array([10 + 0j, 10])),
    (np.zeros(2), np.ma.masked_array([0.0, 1.0], mask=[0, 1]), np.full(2, 10.0)),
    (np.zeros(2), np.zeros(2), ["10", "10"]),
    (np.zeros(2), np.zeros(2), np.array([np.timedelta64(1, "s")] * 2)),
    (np.zeros(2), np.zeros(3), np.full(2, 10.0)),
    (np.zeros((2, 1)), np.zeros((2, 1)), np.full((2, 1), 10.0)),
    (np.zeros(0), np.zeros(0), np.zeros(0)),
    (np.zeros(2), np.zeros(2)),
    "x y z",
    None,
])
def test_bad_lines_are_refused(bad):
    with pytest.raises(ValueError):
        grid_overlap(bad, OK, cell_m=1.0, order="2")
    with pytest.raises(ValueError):
        grid_overlap(OK, bad, cell_m=1.0, order="2")


@pytest.mark.parametrize("cell", [0.0, -1.0, np.nan, np.inf, None, True, np.bool_(True),
                                  1 + 0j, "1", np.timedelta64(1, "s")])
def test_bad_cell_size_is_refused(cell):
    with pytest.raises(ValueError):
        grid_overlap(OK, OK, cell_m=cell, order="2")


@pytest.mark.parametrize("order", ["3", "special", None, 2, True])
def test_unknown_order_is_refused(order):
    with pytest.raises(ValueError):
        grid_overlap(OK, OK, cell_m=1.0, order=order)


def test_lines_without_a_shared_cell_are_refused():
    far = (np.full(2, 50.0), np.zeros(2), np.full(2, 10.0))
    with pytest.raises(ValueError, match="share no cell"):
        grid_overlap(OK, far, cell_m=1.0, order="2")
