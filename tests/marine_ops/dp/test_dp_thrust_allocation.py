"""Hand checks for the quadratic thrust allocation (#3929, QP slice)."""

import math

import numpy as np
import pytest

from digitalmodel.marine_ops.dp_capability import Thruster
from digitalmodel.marine_ops.dp_thrust_allocation import allocate_thrust

_LAYOUT = (("T1", 30, 10), ("T2", 30, -10), ("T3", -30, 10), ("T4", -30, -10))


def _four_azimuths():
    return [Thruster(name, x, y, 100.0) for name, x, y in _LAYOUT]


def _pair(**t2):
    # Two azimuths on the x axis: sway and yaw balance force fy1 = fy2 = 0 for a surge demand.
    return [Thruster("T1", 10.0, 0.0, 100.0), Thruster("T2", -10.0, 0.0, 50.0, **t2)]


def test_surge_shared_equally():
    # 100 kN surge over four equal thrusters: 25 kN each, cost 4 x 25^2 = 2500.
    a = allocate_thrust(_four_azimuths(), (100.0, 0.0, 0.0))
    assert a.feasible
    for fx, fy in a.thrust_kN.values():
        assert (fx, fy) == pytest.approx((25.0, 0.0), abs=1e-6)
    assert a.cost == pytest.approx(2500.0, rel=1e-9)


def test_pure_yaw_is_minimum_norm():
    # f_i = Mz (-y_i, x_i) / sum(x^2 + y^2) = 4000 / 4000 (-y_i, x_i); cost 4 x (10^2 + 30^2) = 4000.
    a = allocate_thrust(_four_azimuths(), (0.0, 0.0, 4000.0))
    for name, x, y in _LAYOUT:
        assert a.thrust_kN[name] == pytest.approx((-y, x), abs=1e-6)
    assert a.cost == pytest.approx(4000.0, rel=1e-9)


def test_weights_match_closed_form():
    # Unsaturated weighted least norm: f = W^-1 B^T (B W^-1 B^T)^-1 tau.
    weights = {"T1": 4.0, "T2": 1.0, "T3": 2.0, "T4": 1.0}
    tau = np.array([60.0, -30.0, 500.0])
    b = np.zeros((3, 8))
    w = np.zeros(8)
    for i, (name, x, y) in enumerate(_LAYOUT):
        b[:, 2 * i] = (1.0, 0.0, -y)
        b[:, 2 * i + 1] = (0.0, 1.0, x)
        w[2 * i: 2 * i + 2] = weights[name]
    f = (b / w).T @ np.linalg.solve((b / w) @ b.T, tau)
    a = allocate_thrust(_four_azimuths(), tau, weights=np.array([4.0, 1.0, 2.0, 1.0]))
    for i, (name, _, _) in enumerate(_LAYOUT):
        assert a.thrust_kN[name] == pytest.approx(tuple(f[2 * i: 2 * i + 2]), abs=1e-5)
    assert a.cost == pytest.approx(float(np.sum(w * f**2)), rel=1e-7)


def test_thrust_limit_moves_load_to_the_other_thruster():
    # 120 kN surge: equal shares (60, 60) exceed T2's 50 kN, so (70, 50); cost 70^2 + 50^2 = 7400.
    a = allocate_thrust(_pair(), (120.0, 0.0, 0.0))
    assert a.thrust_kN["T1"] == pytest.approx((70.0, 0.0), abs=1e-5)
    assert a.thrust_kN["T2"] == pytest.approx((50.0, 0.0), abs=1e-5)
    assert a.cost == pytest.approx(7400.0, rel=1e-6)


def test_forbidden_zone_and_infeasible_demand():
    # T2 may not push between -30 and 30 deg, and fy2 = 0, so T2 gives fx2 <= 0: T1 carries 80 kN.
    a = allocate_thrust(_pair(forbidden_zones_deg=((-30.0, 30.0),)), (80.0, 0.0, 0.0))
    assert a.thrust_kN["T1"] == pytest.approx((80.0, 0.0), abs=1e-5)
    assert a.thrust_kN["T2"] == pytest.approx((0.0, 0.0), abs=1e-5)
    # 120 kN needs more than T1's 100 kN: no allocation.
    b = allocate_thrust(_pair(forbidden_zones_deg=((-30.0, 30.0),)), (120.0, 0.0, 0.0))
    assert not b.feasible and b.thrust_kN == {} and b.cost == math.inf


def test_tunnel_thruster_shares_sway():
    # Tunnel at x = 40 along 90 deg, azimuth at x = -40: yaw balance gives 50 kN each.
    ts = [Thruster("TT", 40.0, 0.0, 80.0, azimuth=False, direction_deg=90.0),
          Thruster("AZ", -40.0, 0.0, 80.0)]
    a = allocate_thrust(ts, np.array([0, 100, 0], dtype=np.int32))
    assert a.thrust_kN["TT"] == pytest.approx((0.0, 50.0), abs=1e-5)
    assert a.thrust_kN["AZ"] == pytest.approx((0.0, 50.0), abs=1e-5)


def test_zero_demand_is_zero_thrust():
    a = allocate_thrust(_four_azimuths(), (0.0, 0.0, 0.0))
    assert a.feasible and a.cost == pytest.approx(0.0, abs=1e-9)


@pytest.mark.parametrize("demand", [
    (math.nan, 0.0, 0.0), (math.inf, 0.0, 0.0), (True, 0.0, 0.0), (np.bool_(1), 0.0, 0.0),
    (None, 0.0, 0.0), (1j, 0.0, 0.0), ("10", 0.0, 0.0), (1.0, 2.0),
    np.ma.masked_array([1.0, 0.0, 0.0], mask=[1, 0, 0]),
    (np.timedelta64(1, "s"), 0.0, 0.0), (np.datetime64("2026-01-01"), 0.0, 0.0),
])
def test_bad_demand_refused(demand):
    with pytest.raises((TypeError, ValueError)):
        allocate_thrust(_four_azimuths(), demand)


@pytest.mark.parametrize("weights", [
    (1.0, 1.0, 1.0, 0.0), (1.0, 1.0, 1.0, -1.0), (1.0, 1.0, 1.0, math.nan),
    (1.0, 1.0, 1.0, True), (1.0, 1.0, 1.0), "1111", (1.0, 1.0, 1.0, 1j),
])
def test_bad_weights_refused(weights):
    with pytest.raises((TypeError, ValueError)):
        allocate_thrust(_four_azimuths(), (10.0, 0.0, 0.0), weights=weights)


@pytest.mark.parametrize("n_sides", [True, 6, 10, 8.0, None])
def test_bad_n_sides_refused(n_sides):
    with pytest.raises((TypeError, ValueError)):
        allocate_thrust(_four_azimuths(), (10.0, 0.0, 0.0), n_sides=n_sides)


def test_numpy_integer_inputs_accepted():
    a = allocate_thrust(_four_azimuths(), (100.0, 0.0, 0.0),
                        weights=np.ones(4, dtype=np.int32), n_sides=np.int32(72))
    assert a.cost == pytest.approx(2500.0, rel=1e-9)
