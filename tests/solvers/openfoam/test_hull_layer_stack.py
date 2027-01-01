"""Absolute snappyHexMesh layer stacks against the cell outside them (#2032).

Hand sums are written out in each docstring; inputs are synthetic or are the
public layer spec and cell sizes quoted in issue #2032.
"""

import math

import numpy as np
import pytest

from digitalmodel.solvers.openfoam.hull_layer_stack import (
    LayerStack,
    absolute_layer_stack,
    level_for_cell_to_final_ratio,
    stack_against_cell,
)


def test_doubling_stack_hand_sum():
    """0.002 + 0.004 + 0.008 = 0.014 m; final layer 0.008 m."""
    s = absolute_layer_stack(0.002, 2.0, 3)
    assert math.isclose(s.total_thickness, 0.014, rel_tol=1e-12)
    assert math.isclose(s.final_layer_thickness, 0.008, rel_tol=1e-12)


def test_uniform_stack():
    """r = 1: 4 x 0.01 = 0.04 m, every layer 0.01 m."""
    s = absolute_layer_stack(0.01, 1.0, 4)
    assert math.isclose(s.total_thickness, 0.04, rel_tol=1e-12)
    assert math.isclose(s.final_layer_thickness, 0.01, rel_tol=1e-12)


def test_ratios_against_cell():
    """Cell 0.028 m: 0.028/0.002 = 14, 0.028/0.008 = 3.5, 0.014/0.028 = 0.5."""
    r = stack_against_cell(absolute_layer_stack(0.002, 2, 3), 0.028)
    assert math.isclose(r.cell_to_first, 14.0, rel_tol=1e-12)
    assert math.isclose(r.cell_to_final, 3.5, rel_tol=1e-12)
    assert math.isclose(r.stack_to_cell, 0.5, rel_tol=1e-12)


@pytest.mark.parametrize(
    "cell, cell_to_first, cell_to_final",
    [
        # 1.2**7 = 3.5831808; final = 6.385e-3 * 3.5831808 = 0.0228786 m
        # 0.328 / 6.385e-3 = 51.3704; / 3.5831808 = 14.3365; rudder /4, boss /8
        (0.328, 51.370400, 14.336536),  # hull, level 0
        (0.082, 12.842600, 3.584134),   # rudder, level 2
        (0.041, 6.421300, 1.792067),    # boss, level 3
    ],
)
def test_issue_2032_table(cell, cell_to_first, cell_to_final):
    """Issue spec: 8 layers, r 1.2, first 6.385e-3 m; ratios 51:1, 13:1, 6:1."""
    r = stack_against_cell(absolute_layer_stack(6.385e-3, 1.2, 8), cell)
    assert math.isclose(r.cell_to_first, cell_to_first, rel_tol=1e-6)
    assert math.isclose(r.cell_to_final, cell_to_final, rel_tol=1e-6)


def test_issue_2032_stack_total():
    """6.385e-3 * (1.2**8 - 1) / 0.2 = 6.385e-3 * 16.4990848 = 0.10534666 m."""
    s = absolute_layer_stack(6.385e-3, 1.2, 8)
    assert math.isclose(s.total_thickness, 0.1053466564, rel_tol=1e-9)


def test_numpy_inputs():
    s = absolute_layer_stack(np.float64(0.002), np.float32(2.0), np.int32(3))
    assert s.n_layers == 3 and isinstance(s.n_layers, int)
    assert math.isclose(s.total_thickness, 0.014, rel_tol=1e-6)


def test_level_on_the_edge_counts_as_met():
    """Background 14 * 0.008 = 0.112 m; level 2 gives 0.028 m, 0.028/0.008 = 3.5."""
    s = absolute_layer_stack(0.002, 2, 3)
    level, cell = level_for_cell_to_final_ratio(14 * 0.008, s, 3.5)
    assert level == 2
    assert math.isclose(cell, 0.028, rel_tol=1e-12)
    assert level_for_cell_to_final_ratio(14 * 0.008, s, 3.49)[0] == 3


def test_level_edge_with_float_rounding_counts_as_met():
    """Final 0.001 * 1.2 = 0.0012 m; 0.012 / 2 = 0.006 m; 0.006 / 0.0012 = 5.

    In floats the ratio comes out 5.000000000000001, just above the limit.
    """
    s = absolute_layer_stack(0.001, 1.2, 2)
    level, cell = level_for_cell_to_final_ratio(0.012, s, 5)
    assert level == 1
    assert math.isclose(cell, 0.006, rel_tol=1e-12)


def test_level_zero_when_already_met():
    s = absolute_layer_stack(0.002, 2, 3)
    assert level_for_cell_to_final_ratio(0.008, s, 1.0) == (0, 0.008)


def test_issue_2032_hull_needs_level_2_for_rudder_ratio():
    """Hull 0.328 m at level 0; rudder's 3.584 needs 0.328 / 2**2 = 0.082 m."""
    s = absolute_layer_stack(6.385e-3, 1.2, 8)
    level, cell = level_for_cell_to_final_ratio(0.328, s, 0.082 / s.final_layer_thickness)
    assert level == 2
    assert math.isclose(cell, 0.082, rel_tol=1e-12)


BAD_SCALARS = [0.0, -1.0, math.nan, math.inf, None, True, np.bool_(True),
               "0.002", 1 + 2j, np.ma.masked]


@pytest.mark.parametrize("bad", BAD_SCALARS)
@pytest.mark.parametrize("position", [0, 1, 2])
def test_stack_refuses_bad_inputs(bad, position):
    args = [0.002, 2.0, 3]
    args[position] = bad
    with pytest.raises((TypeError, ValueError)):
        absolute_layer_stack(*args)


@pytest.mark.parametrize("bad", [2.5, np.float64(0.5)])
def test_stack_refuses_fractional_layer_count(bad):
    with pytest.raises(ValueError, match="whole number"):
        absolute_layer_stack(0.002, 2.0, bad)


def test_stack_refuses_overflow():
    with pytest.raises(ValueError, match="overflows"):
        absolute_layer_stack(0.002, 1e10, 100)


@pytest.mark.parametrize("bad", BAD_SCALARS)
def test_ratio_functions_refuse_bad_inputs(bad):
    s = absolute_layer_stack(0.002, 2, 3)
    with pytest.raises((TypeError, ValueError)):
        stack_against_cell(s, bad)
    with pytest.raises((TypeError, ValueError)):
        level_for_cell_to_final_ratio(bad, s, 3.5)
    with pytest.raises((TypeError, ValueError)):
        level_for_cell_to_final_ratio(0.112, s, bad)


def test_ratio_functions_refuse_non_stack():
    with pytest.raises(TypeError):
        stack_against_cell((0.002, 2, 3), 0.028)
    with pytest.raises(TypeError):
        level_for_cell_to_final_ratio(0.112, None, 3.5)


def test_issue_2032_one_in_plane_pass_is_not_enough():
    """0.328 / 2 = 0.164 m; 0.164 / 0.022878609408 = 7.1683 > 3.5841 (0.082 m).

    So route 1 needs two extra refineMesh passes, not one.
    """
    s = absolute_layer_stack(6.385e-3, 1.2, 8)
    target = 0.082 / s.final_layer_thickness
    assert math.isclose(stack_against_cell(s, 0.164).cell_to_final, 7.168268, rel_tol=1e-6)
    assert math.isclose(target, 3.584134, rel_tol=1e-6)
    assert level_for_cell_to_final_ratio(0.328, s, target)[0] == 2
    assert level_for_cell_to_final_ratio(0.328, s, 7.168268 * (1 + 1e-6))[0] == 1


@pytest.mark.parametrize("bad", BAD_SCALARS + [np.timedelta64(1, "s")])
@pytest.mark.parametrize("field", range(5))
def test_layer_stack_constructor_refuses_bad_fields(bad, field):
    """A hand-built stack with NaN final layer used to loop forever."""
    args = [0.002, 2.0, 3, 0.008, 0.014]
    args[field] = bad
    with pytest.raises((TypeError, ValueError)):
        LayerStack(*args)


def test_layer_stack_constructor_refuses_fractional_layers():
    with pytest.raises(ValueError, match="whole number"):
        LayerStack(0.002, 2.0, 2.5, 0.008, 0.014)
