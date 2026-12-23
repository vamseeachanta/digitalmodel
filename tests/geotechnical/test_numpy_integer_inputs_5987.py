"""#5987: pile, p-y and sand-lateral input checks accept NumPy integers.

A value read from a NumPy integer array (np.int32, np.int64, np.uint16) must
give the same result as the equal Python number. NaN, bool, None and
non-physical values are still refused. Inputs are assumed examples.
"""

import numpy as np
import pytest

from digitalmodel.geotechnical.pile_resistance import SandPoint, sand_lateral_resistance
from digitalmodel.geotechnical.piles import (
    axial_capacity,
    end_bearing_sand,
    sand_design_parameters,
    skin_friction_sand,
)
from digitalmodel.geotechnical.py_curves import SoftClay, soft_clay_py

NUMPY_INTS = (np.int32, np.int64, np.uint16)
DENSE_SAND = sand_design_parameters("dense", "sand")  # Table 1: beta 0.46, Nq 40


@pytest.mark.parametrize("kind", NUMPY_INTS)
def test_sand_friction_and_bearing_accept_numpy_integers(kind):
    assert skin_friction_sand(kind(100), DENSE_SAND).unit_friction_kpa == pytest.approx(46.0)
    assert end_bearing_sand(kind(100), DENSE_SAND).unit_bearing_kpa == pytest.approx(4000.0)


@pytest.mark.parametrize("kind", NUMPY_INTS)
def test_axial_capacity_accepts_numpy_integer_dimensions(kind):
    layers = [{"type": "clay", "thickness_m": 20.0, "sigma_v_kpa": 100.0, "su_kpa": 50.0}]
    reference = axial_capacity(1.0, 20.0, layers, tip_condition="plugged")
    result = axial_capacity(kind(1), kind(20), layers, tip_condition="plugged")
    assert result.total_capacity_kn == pytest.approx(reference.total_capacity_kn)


@pytest.mark.parametrize("kind", NUMPY_INTS)
def test_soft_clay_py_accepts_numpy_integer_depth(kind):
    soil = SoftClay(20.0, 6.0, 0.02, 0.5)
    reference = soft_clay_py(soil, depth_m=5.0, diameter_m=1.0, displacements_m=(0, 0.05))
    result = soft_clay_py(soil, depth_m=kind(5), diameter_m=kind(1), displacements_m=(0, 0.05))
    assert result.ultimate_kn_m == pytest.approx(reference.ultimate_kn_m)


@pytest.mark.parametrize("kind", NUMPY_INTS)
def test_sand_point_accepts_numpy_integers(kind):
    point = SandPoint(kind(3), kind(2), kind(30), 1.0, 2.0, 8.0)
    assert sand_lateral_resistance(point).ultimate_kn_m == pytest.approx(210.0)


@pytest.mark.parametrize("bad", [np.nan, np.float64("nan"), np.inf, np.bool_(True), True, None, "100"])
def test_non_numbers_still_refused(bad):
    with pytest.raises(ValueError):
        skin_friction_sand(bad, DENSE_SAND)
    with pytest.raises(ValueError):
        soft_clay_py(SoftClay(20.0, 6.0, 0.02, 0.5), depth_m=bad, diameter_m=1.0,
                     displacements_m=(0, 0.05))
    with pytest.raises(ValueError):
        SandPoint(bad, 2.0, 30.0, 1.0, 2.0, 8.0)


def test_negative_numpy_integer_still_refused():
    with pytest.raises(ValueError):
        end_bearing_sand(np.int64(-1), DENSE_SAND)
    with pytest.raises(ValueError):
        SandPoint(np.int32(-3), 2.0, 30.0, 1.0, 2.0, 8.0)
