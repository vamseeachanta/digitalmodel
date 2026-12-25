"""The simplified catenary solver refuses NaN, infinite and boolean input (#6473)."""

import math

import numpy as np
import pytest

from digitalmodel.marine_ops.marine_analysis.catenary.simplified import (
    SimplifiedCatenarySolver,
    solve_catenary_dict,
)

BAD = [math.nan, math.inf, -math.inf, True, None, "100"]

FORCE = dict(force=10000.0, weight_per_length=50.0, vertical_distance=100.0)
ANGLE = dict(angle_deg=30.0, vertical_distance=100.0)
FORCES = dict(weight_per_length=50.0, arc_length=100.0, angle_deg=30.0)


@pytest.mark.parametrize("bad", BAD, ids=repr)
@pytest.mark.parametrize("field", sorted(FORCE))
def test_solve_from_force_refuses(field, bad):
    with pytest.raises(ValueError, match=rf"^{field} must be"):
        SimplifiedCatenarySolver().solve_from_force(**{**FORCE, field: bad})


@pytest.mark.parametrize("bad", BAD, ids=repr)
@pytest.mark.parametrize("field", sorted(ANGLE))
def test_solve_from_angle_refuses(field, bad):
    with pytest.raises(ValueError, match=rf"^{field} must be"):
        SimplifiedCatenarySolver().solve_from_angle(**{**ANGLE, field: bad})


@pytest.mark.parametrize("bad", BAD, ids=repr)
@pytest.mark.parametrize("field", sorted(FORCES))
def test_calculate_forces_refuses(field, bad):
    with pytest.raises(ValueError, match=rf"^{field} must be"):
        SimplifiedCatenarySolver().calculate_forces(**{**FORCES, field: bad})


def test_dict_wrapper_refuses_nan_drop():
    with pytest.raises(ValueError, match="^vertical_distance must be"):
        solve_catenary_dict({"F": 10000.0, "w": 50.0, "d": math.nan})


def test_numpy_integers_match_floats():
    # H = 10000 - 50*100 = 5000 N, a = 100 m, X = 100*acosh(2) = 131.696 m,
    # S = 100*sinh(acosh(2)) = 100*sqrt(3) = 173.205 m.
    solver = SimplifiedCatenarySolver()
    result = solver.solve_from_force(np.int32(10000), np.int32(50), np.int32(100))
    assert result.horizontal_tension == 5000.0
    assert result.arc_length == pytest.approx(100 * math.sqrt(3))
    assert result.horizontal_distance == pytest.approx(100 * math.acosh(2))
    geometry = solver.solve_from_angle(np.int64(30), np.float32(100))
    assert geometry.arc_length == pytest.approx(100 * math.sqrt(3))
    assert solver.calculate_forces(np.int32(50), np.int32(100), np.int32(30)) == (
        pytest.approx((5000.0, 10000.0, 10000.0 * math.cos(math.radians(30))))
    )
