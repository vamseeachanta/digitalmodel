"""Issue 6517 item 4: the range checks of assembly.py and conductor_response.py refuse NaN.

``x < 1`` is False for NaN, so a NaN fleet-angle factor, component count, shear or
grid size used to pass the check and return NaN (or a NaN-filled grid).
"""
from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.drilling_riser.assembly import StackupItem, minimum_top_tension_16q
from digitalmodel.drilling_riser.conductor_response import solve_conductor_moment

NAN = math.nan
BAD_REALS = [NAN, math.inf, None, True, "1.02"]


@pytest.mark.parametrize("bad", BAD_REALS)
def test_fleet_angle_factor_refuses_bad_value(bad):
    with pytest.raises((ValueError, TypeError)):
        minimum_top_tension_16q(1000.0, n_units=8, n_fail=1, efficiency=0.9, fleet_angle_factor=bad)


def test_fleet_angle_factor_numpy_scalar():
    # 1000 * 8 / (0.9 * 7) * 1.02 = 1295.238...
    got = minimum_top_tension_16q(
        1000.0, n_units=8, n_fail=1, efficiency=0.9, fleet_angle_factor=np.float32(1.02))
    assert got == pytest.approx(1000.0 * 8 / (0.9 * 7) * 1.02, rel=1e-6)


@pytest.mark.parametrize("bad", [NAN, 2.5, 2.0, True, np.bool_(True), "3", None])
def test_component_count_refuses_non_integer(bad):
    with pytest.raises((ValueError, TypeError)):
        StackupItem(component={"component_id": "X"}, count=bad)


def test_component_count_accepts_numpy_int():
    assert StackupItem(component={}, count=np.int32(3)).count == 3


_CONDUCTOR = dict(shear_n=1.0e5, stand_off_m=10.0, soil_modulus_n_per_m2=5.0e6, ei_nm2=1.0e9)


@pytest.mark.parametrize("which", list(_CONDUCTOR) + ["n_char_lengths"])
@pytest.mark.parametrize("bad", BAD_REALS)
def test_conductor_refuses_bad_real(which, bad):
    kw = dict(_CONDUCTOR)
    kw[which] = bad
    with pytest.raises((ValueError, TypeError)):
        solve_conductor_moment(**kw)


@pytest.mark.parametrize("bad", [0, 1, 2.5, NAN, True, "201"])
def test_conductor_refuses_bad_n_nodes(bad):
    with pytest.raises((ValueError, TypeError)):
        solve_conductor_moment(**_CONDUCTOR, n_nodes=bad)


def test_conductor_numpy_inputs_match_floats():
    a = solve_conductor_moment(
        shear_n=np.float32(1.0e5), stand_off_m=np.int32(10), soil_modulus_n_per_m2=5.0e6,
        ei_nm2=1.0e9, n_nodes=np.int32(2))
    b = solve_conductor_moment(**_CONDUCTOR, n_nodes=2)
    assert a.x_m.shape == (2,)
    assert np.array_equal(a.moment_nm, b.moment_nm)
    # M0 = H * h_stack = 1e5 N * 10 m
    assert a.stand_off_moment_nm == 1.0e6
