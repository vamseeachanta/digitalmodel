# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Follow-up to #7547 (after-merge read): threshold crash and input domain.

Threshold case: x_r 0, q_u 5000 kPa, RQD 0, b 1 m, k_rm 0.00005 gives
p_ur = 1 * 5000 * 1 * 1 = 5000 kN/m, y_rm = 5e-5 m, y_u = 16 y_rm = 8e-4 m.
E_i = 5000 / (16 * 5e-5 * 1) / 100 = 62500 kPa gives E_py = 100 E_i =
6.25e6 kN/m2 and p_ur / E_py = 8e-4 m, so y_A = y_u exactly: the linear
branch reaches p_ur at the end of the power branch.
"""

import datetime
from decimal import Decimal

import numpy as np
import pytest

from digitalmodel.geotechnical.lateral_pile_cases import DEFAULT_NUMERICS, _curves
from digitalmodel.geotechnical.weak_rock_py import (
    reese_1997_weak_rock_parameters,
    reese_1997_weak_rock_py,
)

E_ON_THRESHOLD = 5e3 / (16 * 5e-5 * 1.0) / 100
THRESHOLD = {"depth_below_rock_m": 0.0, "ucs_kpa": 5e3, "rqd_percent": 0.0,
             "diameter_m": 1.0, "k_rm": 5e-5}
ROCK = {"depth_below_rock_m": 2.0, "initial_modulus_kpa": 2.0e5, "ucs_kpa": 5.0e3,
        "rqd_percent": 50.0, "diameter_m": 2.0, "k_rm": 0.0005}


def test_threshold_modulus_is_62500_kpa():
    assert E_ON_THRESHOLD == pytest.approx(62500.0, rel=1e-15)
    p = reese_1997_weak_rock_parameters(initial_modulus_kpa=E_ON_THRESHOLD, **THRESHOLD)
    assert p["ultimate_resistance_kn_m"] == 5000.0
    assert p["y_ultimate_m"] == pytest.approx(8e-4, rel=1e-15)
    assert p["y_a_m"] == pytest.approx(8e-4, rel=1e-12)


@pytest.mark.parametrize("factor", [1 + 4e-16, 1 + 1e-15, 1 + 2e-15, 1 + 5e-15])
def test_y_a_a_few_ulps_below_y_u_gives_a_curve(factor):
    curve = reese_1997_weak_rock_py(initial_modulus_kpa=E_ON_THRESHOLD * factor, **THRESHOLD)
    ys, ps = curve.displacements_m, curve.resistances
    assert all(b > a for a, b in zip(ys, ys[1:]))
    assert all(b >= a for a, b in zip(ps, ps[1:]))
    assert ps[-1] == 5000.0
    assert ys[-1] == pytest.approx(8e-4, rel=1e-12)
    # Every point lies on the backbone p = min(E_py y, p_ur) within 1e-12.
    e_py = 100 * E_ON_THRESHOLD * factor
    for y, p in zip(ys[1:], ps[1:]):
        assert p == pytest.approx(min(e_py * y, 5000.0), rel=1e-12)


@pytest.mark.parametrize("factor, points", [(1 + 1e-15, np.uint64(40)), (2.0, np.int32(2))])
def test_power_branch_keeps_both_endpoints_exactly(factor, points):
    inputs = dict(initial_modulus_kpa=E_ON_THRESHOLD * factor, **THRESHOLD)
    y_a = reese_1997_weak_rock_parameters(**inputs)["y_a_m"]
    curve = reese_1997_weak_rock_py(points=points, **inputs)
    ys = curve.displacements_m
    assert ys[:2] == (0.0, y_a)
    assert all(a < b for a, b in zip(ys, ys[1:]))
    # The power law reaches p_ur when (y / y_rm)**0.25 = 2.
    assert ys[-1] == 16 * 5e-5 * 1.0
    assert curve.resistances[-1] == 5000.0


@pytest.mark.parametrize("factor", [1.0, 1 + 2e-16, 1 + 1e-14, 1 + 1e-9, 2.0])
def test_threshold_neighbours_keep_their_curves(factor):
    curve = reese_1997_weak_rock_py(initial_modulus_kpa=E_ON_THRESHOLD * factor, **THRESHOLD)
    expected_points = 2 if factor <= 1 + 2e-16 else 41
    assert len(curve.displacements_m) == expected_points
    assert curve.resistances[-1] == 5000.0


def test_dense_modulus_sweep_across_threshold_never_raises():
    for step in range(-200, 201):
        factor = 1.0 + step * 1.1102230246251565e-16
        reese_1997_weak_rock_py(initial_modulus_kpa=E_ON_THRESHOLD * factor, **THRESHOLD)


def test_numpy_scalars_give_the_same_curve():
    plain = reese_1997_weak_rock_py(**ROCK)
    numpy_inputs = {name: np.float64(value) for name, value in ROCK.items()}
    numpy_inputs["rqd_percent"] = np.int64(50)
    numpy_inputs["diameter_m"] = np.int32(2)
    assert reese_1997_weak_rock_py(points=np.int64(40), **numpy_inputs) == plain


BAD_TYPES = [True, np.bool_(True), None, "5000", 1 + 0j, np.complex128(1),
             np.timedelta64(5, "s"), np.datetime64("2026-01-01"),
             datetime.timedelta(seconds=5), datetime.datetime(2026, 1, 1), np.ma.masked]


@pytest.mark.parametrize("name", list(ROCK))
@pytest.mark.parametrize("bad", BAD_TYPES, ids=repr)
def test_refuses_non_real_types_for_every_input(name, bad):
    with pytest.raises(TypeError):
        reese_1997_weak_rock_py(**(ROCK | {name: bad}))


@pytest.mark.parametrize("name", list(ROCK))
@pytest.mark.parametrize("bad", [float("nan"), float("inf"), -float("inf")])
def test_refuses_non_finite_values_for_every_input(name, bad):
    with pytest.raises(ValueError):
        reese_1997_weak_rock_py(**(ROCK | {name: bad}))


@pytest.mark.parametrize("points", [2.9, 1, 0, -3, float("nan")])
def test_refuses_points_outside_whole_numbers_from_2(points):
    with pytest.raises(ValueError):
        reese_1997_weak_rock_py(points=points, **ROCK)


@pytest.mark.parametrize("points", [Decimal("1.99999999999999999"), Decimal("2.00000000000000001")])
def test_refuses_fractional_points_that_round_to_two(points):
    with pytest.raises(ValueError, match="points"):
        reese_1997_weak_rock_py(points=points, **ROCK)


@pytest.mark.parametrize("points", [True, np.bool_(True), "40", None, np.timedelta64(40)])
def test_refuses_points_of_non_real_type(points):
    with pytest.raises(TypeError):
        reese_1997_weak_rock_py(points=points, **ROCK)


def test_points_2_gives_three_points():
    curve = reese_1997_weak_rock_py(points=2, **ROCK)
    assert len(curve.displacements_m) == 3
    assert curve.displacements_m[-1] == pytest.approx(0.016, rel=1e-12)


def _spec(**layer_changes):
    layer = {"top_m": 0.0, "bottom_m": 30.0, "initial_modulus_kpa": 2.0e5,
             "ucs_kpa": 5.0e3, "rqd_percent": 50.0, "k_rm": 0.0005} | layer_changes
    return {"geometry": {"diameter_m": 2.0, "embedded_length_m": 30.0, "ei_kn_m2": 2.0e7},
            "soil": {"method": "reese_1997_weak_rock", "layers": [layer]},
            "load_case": {"head_shear_kn": 500.0, "head_moment_kn_m": 0.0, "cyclic": False}}


@pytest.mark.parametrize("name", ["initial_modulus_kpa", "ucs_kpa", "rqd_percent", "k_rm"])
@pytest.mark.parametrize("bad", ["5000", None, True, np.timedelta64(5), 1 + 0j], ids=repr)
def test_case_layer_refuses_non_real_inputs(name, bad):
    with pytest.raises(TypeError):
        _curves(_spec(**{name: bad}), (2.0,), DEFAULT_NUMERICS)


def test_case_layer_refuses_bad_value_even_without_a_node_in_it():
    spec = _spec(bottom_m=10.0)
    spec["soil"]["layers"].append({"top_m": 10.0, "bottom_m": 30.0,
                                   "initial_modulus_kpa": 2.0e5, "ucs_kpa": float("nan"),
                                   "rqd_percent": 50.0, "k_rm": 0.0005})
    with pytest.raises(ValueError, match="layers\\[1\\].ucs_kpa"):
        _curves(spec, (2.0,), DEFAULT_NUMERICS)


@pytest.mark.parametrize("diameter", ["2", True, None])
def test_case_refuses_non_real_diameter(diameter):
    spec = _spec()
    spec["geometry"]["diameter_m"] = diameter
    with pytest.raises(TypeError):
        _curves(spec, (2.0,), DEFAULT_NUMERICS)


def test_case_numbers_unchanged_and_numpy_layer_values_accepted():
    plain = _curves(_spec(), (0.0, 2.0, 10.0), DEFAULT_NUMERICS)
    numpy = _curves(_spec(initial_modulus_kpa=np.float64(2.0e5), rqd_percent=np.int64(50)),
                    (0.0, 2.0, 10.0), DEFAULT_NUMERICS)
    assert plain == numpy
    # p_ur = (2/3) 5000 * 2 * f: f = 1 at x_r 0, 1 + 1.4 * 2 / 2 = 2.4 at 2 m,
    # and the cap 5.2 at 10 m (1 + 1.4 * 5 = 8 > 5.2).
    assert [c.resistances[-1] for c in plain] == pytest.approx(
        [6666.666666666667, 16000.0, 34666.666666666667], rel=1e-12)


def test_case_empty_depths_give_no_curves():
    assert _curves(_spec(), (), DEFAULT_NUMERICS) == ()


def test_case_uses_the_upper_layer_at_a_decimal_interface():
    interface = Decimal("1.4")
    spec = _spec(bottom_m=interface)
    upper = spec["soil"]["layers"][0]
    spec["soil"]["layers"].append(
        upper | {"top_m": interface, "bottom_m": 30.0, "ucs_kpa": 1.0e4}
    )
    depths = (interface, np.nextafter(float(interface), np.inf))
    at, below = _curves(spec, depths, DEFAULT_NUMERICS)
    # (2/3) * 5000 * 2 * (1 + 1.4 * 1.4 / 2) = 13200 kN/m. UCS doubles below.
    assert at.resistances[-1] == pytest.approx(13200.0, rel=1e-12)
    assert below.resistances[-1] == pytest.approx(26400.0, rel=1e-12)


@pytest.mark.parametrize("depths", [np.array(2), np.array([[2, 3]]), np.empty((0, 1))])
def test_case_refuses_non_vector_depths(depths):
    with pytest.raises(ValueError, match="depths"):
        _curves(_spec(), depths, DEFAULT_NUMERICS)


@pytest.mark.parametrize("depths", [np.full(2, np.nan), np.ma.array([1, 2], mask=True)])
def test_case_refuses_a_fully_missing_depth_column(depths):
    with pytest.raises(ValueError, match="depths"):
        _curves(_spec(), depths, DEFAULT_NUMERICS)
