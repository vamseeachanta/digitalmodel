"""Issue #6655: NaN and non-integer inputs pass two drilling-riser range checks."""

import math

import numpy as np
import pytest

from digitalmodel.drilling_riser.assembly import StackupItem, minimum_top_tension_16q
from digitalmodel.drilling_riser.conductor_response import solve_conductor_moment

_COMPONENT = {"component_id": "joint-a"}
_CONDUCTOR = dict(shear_n=1.0e5, stand_off_m=10.0, soil_modulus_n_per_m2=5.0e6, ei_nm2=2.0e9)


@pytest.mark.parametrize("count", [math.nan, 2.5, 2.0, True, None, "3", np.float64(2.0)])
def test_stackup_count_refuses_non_integers(count):
    with pytest.raises((TypeError, ValueError)):
        StackupItem(component=_COMPONENT, count=count)


@pytest.mark.parametrize("count", [0, -1, np.int32(0)])
def test_stackup_count_refuses_below_one(count):
    with pytest.raises(ValueError):
        StackupItem(component=_COMPONENT, count=count)


@pytest.mark.parametrize("count", [1, 12, np.int32(3), np.int64(40), np.uint8(2)])
def test_stackup_count_accepts_integers(count):
    assert StackupItem(component=_COMPONENT, count=count).count == count


@pytest.mark.parametrize("factor", [math.nan, math.inf, None, True, "1.1", 0.99])
def test_fleet_angle_factor_refuses_bad_values(factor):
    with pytest.raises((TypeError, ValueError)):
        minimum_top_tension_16q(
            1000.0, n_units=8, n_fail=1, efficiency=0.9, fleet_angle_factor=factor
        )


def test_fleet_angle_factor_accepts_numpy_scalar():
    # 1000 * 8 / (0.9 * 7) * 1.25 = 1587.302 kN
    value = minimum_top_tension_16q(
        1000.0, n_units=8, n_fail=1, efficiency=0.9, fleet_angle_factor=np.float32(1.25)
    )
    assert value == pytest.approx(1000.0 * 8 / (0.9 * 7) * 1.25)


@pytest.mark.parametrize(
    "name", ["shear_n", "stand_off_m", "soil_modulus_n_per_m2", "ei_nm2", "n_char_lengths"]
)
@pytest.mark.parametrize("bad", [math.nan, math.inf, None, True, "1"])
def test_conductor_refuses_non_finite_inputs(name, bad):
    with pytest.raises((TypeError, ValueError)):
        solve_conductor_moment(**{**_CONDUCTOR, name: bad})


@pytest.mark.parametrize("n_char_lengths", [0.0, -1.0])
def test_conductor_refuses_nonpositive_depth(n_char_lengths):
    with pytest.raises(ValueError):
        solve_conductor_moment(**_CONDUCTOR, n_char_lengths=n_char_lengths)


@pytest.mark.parametrize("n_nodes", [1, 0, -3, 2.0, 50.5, True, math.nan, None, np.int32(1)])
def test_conductor_refuses_bad_node_count(n_nodes):
    with pytest.raises((TypeError, ValueError)):
        solve_conductor_moment(**_CONDUCTOR, n_nodes=n_nodes)


def test_conductor_accepts_numpy_scalars_and_matches_float_result():
    reference = solve_conductor_moment(**_CONDUCTOR, n_nodes=101)
    numpy_inputs = {key: np.float32(value) for key, value in _CONDUCTOR.items()}
    result = solve_conductor_moment(**numpy_inputs, n_char_lengths=np.int64(8), n_nodes=np.int32(101))
    assert result.x_m.shape == (101,)
    assert result.max_moment_nm == pytest.approx(reference.max_moment_nm, rel=1e-6)
    # M0 = H * h_stack = 1e5 N * 10 m
    assert result.stand_off_moment_nm == pytest.approx(1.0e6)


@pytest.mark.parametrize(
    "count", [np.timedelta64(2, "D"), np.timedelta64(1), np.timedelta64("NaT")]
)
def test_stackup_count_refuses_timedelta64(count):
    # np.timedelta64 subclasses np.signedinteger, so an integer check alone lets it (and NaT) through.
    with pytest.raises(TypeError):
        StackupItem(component=_COMPONENT, count=count)


def test_stackup_count_is_required():
    with pytest.raises(TypeError):
        StackupItem(component=_COMPONENT)
