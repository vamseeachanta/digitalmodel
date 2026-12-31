"""Regressions for #6296: ``n_modes`` checks in the rectangular and oval sloshing periods.

``cylindrical_tank_periods`` already refused an ``n_modes`` that is not an integer
>= 1 (bool refused). The rectangular, oval and horizontal-cylinder functions
returned ``[]`` for 0, -1 or NaN, rounded 2.5 up to 3 modes and read ``True`` as
1 mode; ``screen_tank`` and ``router`` then raised ``IndexError`` on ``periods[0]``.
"""

import math

import numpy as np
import pytest

from digitalmodel.hydrodynamics import sloshing as s

BAD_N_MODES = [0, -1, math.nan, 2.5, True, False, "2", None]


@pytest.mark.parametrize("n_modes", BAD_N_MODES, ids=repr)
def test_rectangular_refuses_bad_n_modes(n_modes):
    with pytest.raises(ValueError, match="n_modes"):
        s.rectangular_tank_periods(10.0, 5.0, n_modes)


@pytest.mark.parametrize("n_modes", BAD_N_MODES, ids=repr)
def test_oval_refuses_bad_n_modes(n_modes):
    with pytest.raises(ValueError, match="n_modes"):
        s.oval_tank_periods(4.0, 3.0, 0.5, n_modes)


@pytest.mark.parametrize("n_modes", BAD_N_MODES, ids=repr)
def test_horizontal_cylinder_refuses_bad_n_modes(n_modes):
    with pytest.raises(ValueError, match="n_modes"):
        s.horizontal_cylinder_periods(4.0, 0.5, n_modes)


@pytest.mark.parametrize("n_modes", [0, 2.5, True])
def test_screen_tank_raises_value_error_not_index_error(n_modes):
    with pytest.raises(ValueError, match="n_modes"):
        s.screen_tank("rectangular", 5.0, length=10.0, n_modes=n_modes)


def test_router_raises_value_error_not_index_error():
    cfg = {"sloshing": {"geometry": "rectangular", "fill_depth": 5, "length": 10, "n_modes": 0}}
    with pytest.raises(ValueError, match="n_modes"):
        s.router(cfg)


def test_numpy_integers_still_accepted():
    assert len(s.rectangular_tank_periods(10.0, 5.0, np.int64(2))) == 2
    assert len(s.oval_tank_periods(4.0, 3.0, 0.5, np.int32(2))) == 2
    assert len(s.horizontal_cylinder_periods(4.0, 0.5, np.int64(3))) == 3


def test_valid_n_modes_unchanged():
    # Lamb's antisymmetric modes n = 1, 3, 5: T_n = 2 pi / sqrt(g k tanh(k h)), k = n pi / L.
    L, h, g = 10.0, 5.0, s.G_STD
    expected = []
    for n in (1, 3, 5):
        k = n * math.pi / L
        expected.append(2.0 * math.pi / math.sqrt(g * k * math.tanh(k * h)))
    assert s.rectangular_tank_periods(L, h, 3) == pytest.approx(expected, rel=1e-12)
    # Rectangular and oval have no fixed upper mode count (cylindrical stops at 4 roots).
    assert len(s.rectangular_tank_periods(L, h, 6)) == 6
    assert len(s.oval_tank_periods(4.0, 3.0, 0.5, 6)) == 6


def test_cylindrical_message_and_bounds_unchanged():
    with pytest.raises(ValueError, match="n_modes"):
        s.cylindrical_tank_periods(40.0, 20.0, 0)
    with pytest.raises(ValueError, match="n_modes must be <= 4"):
        s.cylindrical_tank_periods(40.0, 20.0, 5)
