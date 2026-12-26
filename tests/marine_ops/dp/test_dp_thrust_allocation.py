"""Hand checks for the quadratic thrust allocation (#3929, QP slice)."""

import math

import numpy as np
import pytest

from digitalmodel.marine_ops.dp_capability import Thruster
from digitalmodel.marine_ops.dp_thrust_allocation import _least_cost, allocate_thrust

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


# Rate limits (#3929): each thrust vector may move at most max_change_kN from previous_kN.
_ZERO = {"T1": (0.0, 0.0), "T2": (0.0, 0.0)}


def test_rate_limit_moves_load_to_the_other_thruster():
    # 60 kN surge, free optimum (30, 30). T1 may move 20 kN from rest (the polygon has a
    # vertex on the x axis, so the full 20 kN): T1 = 20, T2 = 40; cost 20^2 + 40^2 = 2000.
    a = allocate_thrust(_pair(), (60.0, 0.0, 0.0), previous_kN=_ZERO,
                        max_change_kN=(20.0, 100.0))
    assert a.thrust_kN["T1"] == pytest.approx((20.0, 0.0), abs=1e-5)
    assert a.thrust_kN["T2"] == pytest.approx((40.0, 0.0), abs=1e-5)
    assert a.cost == pytest.approx(2000.0, rel=1e-6)


def test_rate_limit_can_make_a_demand_infeasible():
    # From rest with 10 kN each, at most 20 kN of surge: 60 kN has no allocation.
    a = allocate_thrust(_pair(), (60.0, 0.0, 0.0), previous_kN=_ZERO,
                        max_change_kN=np.array([10, 10], dtype=np.int32))
    assert not a.feasible and a.thrust_kN == {} and a.cost == math.inf


def test_zero_change_freezes_a_thruster():
    # T2 held at its previous 5 kN surge: T1 gives the other 55 kN.
    a = allocate_thrust(_pair(), (60.0, 0.0, 0.0),
                        previous_kN={"T1": (0.0, 0.0), "T2": (5.0, 0.0)},
                        max_change_kN=(100.0, 0.0))
    assert a.thrust_kN["T1"] == pytest.approx((55.0, 0.0), abs=1e-5)
    assert a.thrust_kN["T2"] == pytest.approx((5.0, 0.0), abs=1e-5)


def _tunnel_pair():
    return [Thruster("TT", 40.0, 0.0, 80.0, azimuth=False, direction_deg=90.0),
            Thruster("AZ", -40.0, 0.0, 80.0)]


def test_rate_limit_on_a_tunnel_thruster():
    # Yaw balance needs 50 kN sway from each. TT from 30 kN may move 30: reaches 50.
    ok = allocate_thrust(_tunnel_pair(), (0.0, 100.0, 0.0),
                         previous_kN={"TT": (0.0, 30.0), "AZ": (0.0, 0.0)},
                         max_change_kN=(30.0, 80.0))
    assert ok.thrust_kN["TT"] == pytest.approx((0.0, 50.0), abs=1e-5)
    # From 10 kN, TT reaches 40 at most: the demand cannot be met.
    no = allocate_thrust(_tunnel_pair(), (0.0, 100.0, 0.0),
                         previous_kN={"TT": (0.0, 10.0), "AZ": (0.0, 0.0)},
                         max_change_kN=(30.0, 80.0))
    assert not no.feasible


_GOOD_PREV = {"T1": (0.0, 0.0), "T2": (0.0, 0.0)}


@pytest.mark.parametrize("previous, change", [
    (_GOOD_PREV, None), (None, (10.0, 10.0)),
    ({"T1": (0.0, 0.0)}, (10.0, 10.0)),
    ({**_GOOD_PREV, "T9": (0.0, 0.0)}, (10.0, 10.0)),
    ({"T1": (math.nan, 0.0), "T2": (0.0, 0.0)}, (10.0, 10.0)),
    ({"T1": (True, 0.0), "T2": (0.0, 0.0)}, (10.0, 10.0)),
    ({"T1": (None, 0.0), "T2": (0.0, 0.0)}, (10.0, 10.0)),
    ({"T1": (1j, 0.0), "T2": (0.0, 0.0)}, (10.0, 10.0)),
    ({"T1": ("0", 0.0), "T2": (0.0, 0.0)}, (10.0, 10.0)),
    ({"T1": (0.0,), "T2": (0.0, 0.0)}, (10.0, 10.0)),
    ({"T1": np.ma.masked_array([0.0, 0.0], mask=[1, 0]), "T2": (0.0, 0.0)}, (10.0, 10.0)),
    ({"T1": (np.timedelta64(1, "s"), 0.0), "T2": (0.0, 0.0)}, (10.0, 10.0)),
    ([(0.0, 0.0), (0.0, 0.0)], (10.0, 10.0)),
    (_GOOD_PREV, (10.0, -1.0)), (_GOOD_PREV, (10.0, math.nan)), (_GOOD_PREV, (10.0, math.inf)),
    (_GOOD_PREV, (10.0, True)), (_GOOD_PREV, (10.0,)), (_GOOD_PREV, (10.0, None)),
    (_GOOD_PREV, (10.0, 1j)), (_GOOD_PREV, "11"),
    (_GOOD_PREV, (10.0, np.datetime64("2026-01-01"))),
])
def test_bad_rate_limit_inputs_refused(previous, change):
    with pytest.raises((TypeError, ValueError), match=r"^(previous_kN|max_change_kN)"):
        allocate_thrust(_pair(), (10.0, 0.0, 0.0), previous_kN=previous, max_change_kN=change)


def test_previous_off_the_line_of_a_fixed_thruster_refused():
    with pytest.raises(ValueError, match=r"^previous_kN\['TT'\]"):
        allocate_thrust(_tunnel_pair(), (0.0, 10.0, 0.0),
                        previous_kN={"TT": (5.0, 10.0), "AZ": (0.0, 0.0)},
                        max_change_kN=(30.0, 80.0))


# After-merge read of #7071: holding thrusters and limits that are just met.
_NAMES = ("T1", "T2", "T3", "T4")


@pytest.mark.parametrize("demand, previous, cost", [
    # Fx 42.5 + 32.5 + 42.5 + 32.5 = 150, Fy 5 + 5 + 35 + 35 = 80,
    # Mz = sum(x fy - y fx) = -275 + 475 - 1475 - 725 = -2000;
    # cost 1831.25 + 1081.25 + 3031.25 + 2281.25 = 8225.
    ((150.0, 80.0, -2000.0), ((42.5, 5.0), (32.5, 5.0), (42.5, 35.0), (32.5, 35.0)), 8225.0),
    # Fx 55 + 70 + 55 + 70 = 250, Fy 47.5 + 47.5 + 2.5 + 2.5 = 100,
    # Mz = 875 + 2125 - 625 + 625 = 3000; cost 5281.25 + 7156.25 + 3031.25 + 4906.25 = 20375.
    ((250.0, 100.0, 3000.0), ((55.0, 47.5), (70.0, 47.5), (55.0, 2.5), (70.0, 2.5)), 20375.0),
])
def test_every_thruster_held_at_a_balanced_previous_thrust(demand, previous, cost):
    # Largest |T| = hypot(70, 47.5) = 84.6 kN, inside the 99.9 kN apothem.
    prev = dict(zip(_NAMES, previous))
    a = allocate_thrust(_four_azimuths(), demand, previous_kN=prev, max_change_kN=(0, 0, 0, 0))
    assert a.feasible
    for name in _NAMES:
        assert a.thrust_kN[name] == pytest.approx(prev[name], abs=1e-9)
    assert a.cost == pytest.approx(cost, rel=1e-12)


@pytest.mark.parametrize("demand, cost", [
    ((150.0, 80.0, -2000.0), 8225.0), ((250.0, 100.0, 3000.0), 20375.0),
    ((60.0, -30.0, 500.0), 1187.5), ((100.0, 0.0, 0.0), 2500.0),
])
@pytest.mark.parametrize("change", [(0, 0, 0, 0), (0, 0, 5, 5), (0, 0, 0, 5), (1e-9,) * 4])
def test_feeding_back_a_steady_result_keeps_it(demand, cost, change):
    # The loop a caller runs: the last result is the previous thrust. With the same demand
    # it already meets the balance and every limit, so it is the answer again.
    step1 = allocate_thrust(_four_azimuths(), demand)
    assert step1.cost == pytest.approx(cost, rel=1e-9)
    a = allocate_thrust(_four_azimuths(), demand, previous_kN=step1.thrust_kN,
                        max_change_kN=change)
    assert a.feasible
    for name in _NAMES:
        assert a.thrust_kN[name] == pytest.approx(step1.thrust_kN[name], abs=1e-6)
    assert a.cost == pytest.approx(cost, rel=1e-9)


def _within_limits(a, limits):
    # _LIMIT_RTOL x largest limit: 1e-6 x 100 = 1e-4 kN.
    return all(math.hypot(*a.thrust_kN[n]) <= lim + 1e-4 for n, lim in limits.items())


def test_rate_limit_just_short_of_the_demand_returns_a_result():
    # 60 kN surge needs 30 kN from each; 30 - 1e-9 each falls 2e-9 kN short, inside the
    # 1e-4 kN tolerance: a result at (30, 30), cost 30^2 + 30^2 = 1800, not a RuntimeError.
    d = 1e-9
    a = allocate_thrust(_pair(), (60.0, 0.0, 0.0), previous_kN=_ZERO,
                        max_change_kN=(30.0 - d, 30.0 - d))
    assert a.feasible
    assert a.thrust_kN["T1"] == pytest.approx((30.0, 0.0), abs=1e-4)
    assert a.thrust_kN["T2"] == pytest.approx((30.0, 0.0), abs=1e-4)
    assert a.cost == pytest.approx(1800.0, rel=1e-5)
    # 1e-3 short each is 2e-3 kN in all, beyond the tolerance: infeasible, not a raise.
    b = allocate_thrust(_pair(), (60.0, 0.0, 0.0), previous_kN=_ZERO,
                        max_change_kN=(30.0 - 1e-3, 30.0 - 1e-3))
    assert not b.feasible and b.cost == math.inf


def test_tunnel_rate_limit_just_short_of_the_demand_returns_a_result():
    # TT from 30 kN needs +20 to reach 50 (yaw balance, 50 kN each); 20 - 1e-9 is inside tolerance.
    a = allocate_thrust(_tunnel_pair(), (0.0, 100.0, 0.0),
                        previous_kN={"TT": (0.0, 30.0), "AZ": (0.0, 0.0)},
                        max_change_kN=(20.0 - 1e-9, 80.0))
    assert a.feasible
    assert a.thrust_kN["TT"] == pytest.approx((0.0, 50.0), abs=1e-4)
    assert a.thrust_kN["AZ"] == pytest.approx((0.0, 50.0), abs=1e-4)
    assert a.cost == pytest.approx(5000.0, rel=1e-5)


@pytest.mark.parametrize("d", [1e-12, 1e-9, 1e-7])
def test_demand_just_past_the_thrust_limit_returns_a_result(d):
    # Pre-existing (#6954): the pair holds 100 + 50 = 150 kN surge at most; 150 + d is
    # within the 1e-4 kN tolerance, so a result at (100, 50), cost 100^2 + 50^2 = 12500.
    a = allocate_thrust(_pair(), (150.0 + d, 0.0, 0.0))
    assert a.feasible and _within_limits(a, {"T1": 100.0, "T2": 50.0})
    assert a.cost == pytest.approx(12500.0, rel=1e-5)
    # Tunnel pair: 80 + 80 = 160 kN sway at most.
    b = allocate_thrust(_tunnel_pair(), (0.0, 160.0 + d, 0.0))
    assert b.feasible and _within_limits(b, {"TT": 80.0, "AZ": 80.0})
    assert b.cost == pytest.approx(12800.0, rel=1e-5)
    # 1e-3 kN past the limit is beyond the tolerance: infeasible.
    assert not allocate_thrust(_pair(), (150.0 + 1e-3, 0.0, 0.0)).feasible


def test_thruster_held_outside_its_limits_is_infeasible():
    # T2 held at 60 kN surge, beyond its 50 kN limit: no allocation holds it there.
    a = allocate_thrust(_pair(), (120.0, 0.0, 0.0),
                        previous_kN={"T1": (0.0, 0.0), "T2": (60.0, 0.0)},
                        max_change_kN=(100.0, 0.0))
    assert not a.feasible
    # T1 held at 180 deg, inside its 150-210 deg forbidden zone.
    b = allocate_thrust(_pair(forbidden_zones_deg=((150.0, 210.0),)), (-30.0, 0.0, 0.0),
                        previous_kN={"T1": (-20.0, 0.0), "T2": (0.0, 0.0)},
                        max_change_kN=(0.0, 100.0))
    assert not b.feasible
    # Every thruster held, but their sum misses the demand: infeasible, not a raise.
    c = allocate_thrust(_pair(), (40.0, 0.0, 0.0), previous_kN=_ZERO, max_change_kN=(0, 0))
    assert not c.feasible


def test_held_thruster_at_an_edge_midpoint():
    # Midpoint of the 0-5 deg polygon edge: |T| = 100 cos(2.5 deg), so cost = 100^2 cos^2(2.5 deg).
    m = (50.0 * (1.0 + math.cos(math.radians(5.0))), 50.0 * math.sin(math.radians(5.0)))
    a = allocate_thrust(_pair(), (m[0], m[1], 10.0 * m[1]),
                        previous_kN={"T1": m, "T2": (0.0, 0.0)}, max_change_kN=(0.0, 100.0))
    assert a.feasible
    assert a.cost == pytest.approx((100.0 * math.cos(math.radians(2.5))) ** 2, rel=1e-12)


def test_numpy_integer_rate_inputs_accepted():
    # np.int64 previous thrust and change: T2 held at 5 kN, T1 gives 55; cost 55^2 + 5^2 = 3050.
    a = allocate_thrust(_pair(), (60.0, 0.0, 0.0),
                        previous_kN={"T1": np.array([0, 0], dtype=np.int64),
                                     "T2": (np.int64(5), np.int64(0))},
                        max_change_kN=np.array([100, 0], dtype=np.int64))
    assert a.cost == pytest.approx(3050.0, rel=1e-9)


@pytest.mark.parametrize("previous, change", [
    (_GOOD_PREV, np.array([])), (_GOOD_PREV, np.empty((2, 0))),
    ({"T1": np.array([]), "T2": (0.0, 0.0)}, (10.0, 10.0)),
    (_GOOD_PREV, (10.0, np.timedelta64(1, "s"))), (_GOOD_PREV, np.array([1, 2], dtype="m8[s]")),
    (_GOOD_PREV, np.ma.masked_array([1.0, 1.0], mask=[0, 1])),
    (_GOOD_PREV, np.array([True, False])), (_GOOD_PREV, (np.bool_(1), 1.0)),
    ({"T1": (np.datetime64("2026-01-01"), 0.0), "T2": (0.0, 0.0)}, (10.0, 10.0)),
    ({"T1": (np.bool_(0), 0.0), "T2": (0.0, 0.0)}, (10.0, 10.0)),
])
def test_more_bad_rate_limit_inputs_refused(previous, change):
    with pytest.raises((TypeError, ValueError), match=r"^(previous_kN|max_change_kN)"):
        allocate_thrust(_pair(), (10.0, 0.0, 0.0), previous_kN=previous, max_change_kN=change)


@pytest.mark.parametrize("n_sides", [np.timedelta64(72), np.bool_(1), np.ma.masked, "72", 72j,
                                     np.array(72), np.datetime64("2026-01-01")])
def test_more_bad_n_sides_refused(n_sides):
    with pytest.raises((TypeError, ValueError), match=r"^n_sides"):
        allocate_thrust(_four_azimuths(), (10.0, 0.0, 0.0), n_sides=n_sides)


@pytest.mark.parametrize("field, value", [
    ("x_m", np.bool_(1)), ("x_m", np.timedelta64(5, "s")), ("y_m", np.datetime64("2026-01-01")),
    ("x_m", np.ma.masked), ("y_m", None), ("x_m", "1"), ("y_m", 1j), ("x_m", math.nan),
    ("max_thrust_kN", np.bool_(1)), ("max_thrust_kN", 0.0), ("direction_deg", np.bool_(0)),
    ("reverse_fraction", np.bool_(1)), ("reverse_fraction", 1.5), ("azimuth", 1),
    ("forbidden_zones_deg", ((np.timedelta64(1, "s"), 30.0),)),
    ("forbidden_zones_deg", ((np.bool_(0), 30.0),)),
])
def test_bad_thruster_fields_refused(field, value):
    args = {"name": "T1", "x_m": 0.0, "y_m": 0.0, "max_thrust_kN": 100.0, field: value}
    with pytest.raises((TypeError, ValueError), match=r"^T1: "):
        Thruster(**args)


@pytest.mark.parametrize("thrusters", ["T1", [("T1", 0.0, 0.0, 100.0)], 5])
def test_thrusters_must_be_thruster_objects(thrusters):
    with pytest.raises(TypeError, match=r"^thrusters"):
        allocate_thrust(thrusters, (10.0, 0.0, 0.0))


# After-merge read of #7632.
@pytest.mark.parametrize("d", [1.001e-4, 1.02e-4, 1.065e-4])
def test_demand_just_past_the_widest_margin_gives_a_value(d):
    # CHANGES 1: 150 + d needs 50 x d kN per thruster past its limit, under 1e-4 kN.
    # Main raised "Inequality constraints incompatible" here. Each limit is exceeded by
    # at most 1e-4 kN, so cost <= (100 + 1e-4)^2 + (50 + 1e-4)^2 = 12500.03.
    a = allocate_thrust(_pair(), (150.0 + d, 0.0, 0.0))
    assert a.feasible and _within_limits(a, {"T1": 100.0, "T2": 50.0})
    assert sum(f[0] for f in a.thrust_kN.values()) == pytest.approx(150.0 + d, abs=1e-9)
    assert 12500.0 < a.cost <= 12500.03


def test_sweep_across_the_old_runtime_error_band_never_raises():
    # 1.0e-4 to 1.1e-4 in 0.5e-6 steps: a value or infeasible, never a RuntimeError.
    feasible = []
    for d in np.linspace(1.0e-4, 1.1e-4, 21):
        a = allocate_thrust(_pair(), (150.0 + d, 0.0, 0.0))
        if a.feasible:
            assert _within_limits(a, {"T1": 100.0, "T2": 50.0}) and a.cost <= 12500.03
        feasible.append(a.feasible)
    # Feasible ends no later than infeasible starts (no flip back).
    assert feasible == sorted(feasible, reverse=True) and feasible[0]


@pytest.mark.parametrize("d", [5.025e-5, 5.1e-5, 5.35e-5])
def test_rate_limit_just_past_the_widest_margin_gives_a_value(d):
    # CHANGES 1: 30 - d each falls 2 d short of 60 kN, under 1e-4 kN; main raised
    # "Positive directional derivative for linesearch". Result (30, 30), cost 1800.
    a = allocate_thrust(_pair(), (60.0, 0.0, 0.0), previous_kN=_ZERO,
                        max_change_kN=(30.0 - d, 30.0 - d))
    assert a.feasible
    for name in ("T1", "T2"):
        assert a.thrust_kN[name] == pytest.approx((30.0, 0.0), abs=1e-4)
        assert math.hypot(*a.thrust_kN[name]) <= 30.0 - d + 1e-4
    assert a.cost == pytest.approx(1800.0, rel=1e-6)


_HELD = dict(zip(_NAMES, ((42.5, 5.0), (32.5, 5.0), (42.5, 35.0), (32.5, 35.0))))


@pytest.mark.parametrize("d, feasible", [(0.0, True), (5e-5, True), (9e-5, True),
                                         (1.1e-4, False), (1.9e-3, False)])
def test_held_thrusters_meet_the_force_balance_within_the_stated_tolerance(d, feasible):
    # CHANGES 2: every thruster held at Fx 150, Fy 80, Mz -2000. A demand Fx 150 + d misses
    # the force balance by d; the docstring allows 1e-6 x 100 = 1e-4 kN. Main returned
    # feasible at d = 1.9e-3 (its tolerance was 1e-6 x 2000 = 2e-3 kN, set by the moment).
    a = allocate_thrust(_four_azimuths(), (150.0 + d, 80.0, -2000.0), previous_kN=_HELD,
                        max_change_kN=(0, 0, 0, 0))
    assert a.feasible is feasible
    if feasible:
        assert a.cost == pytest.approx(8225.0, rel=1e-12)


def test_held_thruster_moment_tolerance_follows_check_balance():
    # Moment row: 1e-6 x max(100, 2000) = 2e-3 kN m allowed; 1e-3 is held, 3e-3 is not.
    ok = allocate_thrust(_four_azimuths(), (150.0, 80.0, -2000.0 + 1e-3), previous_kN=_HELD,
                         max_change_kN=(0, 0, 0, 0))
    assert ok.feasible
    no = allocate_thrust(_four_azimuths(), (150.0, 80.0, -2000.0 + 3e-3), previous_kN=_HELD,
                         max_change_kN=(0, 0, 0, 0))
    assert not no.feasible


_A = np.array([[1.0, 1.0]])


@pytest.mark.parametrize("field, value", [
    ("b_eq", np.array([np.nan])), ("b_eq", [None]), ("b_eq", np.array([True])),
    ("b_eq", np.array([1], dtype="timedelta64[s]")), ("b_eq", [np.timedelta64(1, "s")]),
    ("b_eq", np.array([1 + 0j])), ("b_eq", np.ma.masked_array([1.0], mask=[True])),
    ("b_eq", ["1"]), ("cost_w", np.array([1.0, np.inf])), ("cost_w", [True, 1.0]),
    ("cost_w", [1.0, -1.0]), ("eq_tol", np.nan), ("eq_tol", -1.0), ("eq_tol", True),
    ("a_eq", np.array([[1.0, np.nan]])), ("b_ub", [np.datetime64("2026-01-01")]),
])
def test_least_cost_refuses_bad_inputs(field, value):
    from digitalmodel.marine_ops.dp_thrust_allocation import _least_cost
    args = {"a_ub": np.zeros((1, 2)), "b_ub": np.ones(1), "a_eq": _A, "b_eq": np.ones(1),
            "cost_w": np.ones(2), "eq_tol": 1e-6}
    args[field] = value
    with pytest.raises(ValueError, match=f"^{field} must"):
        _least_cost(**args)


def test_least_cost_accepts_numpy_integers_and_checks_shapes():
    from digitalmodel.marine_ops.dp_thrust_allocation import _least_cost
    # x1 + x2 = 1 at least x1^2 + x2^2: (0.5, 0.5), integer arrays as given.
    z = _least_cost(np.zeros((1, 2), dtype=np.int64), np.ones(1, dtype=np.int32),
                    np.ones((1, 2), dtype=np.int8), np.ones(1, dtype=np.uint64),
                    np.ones(2, dtype=np.int16), np.float32(1e-6))
    assert z == pytest.approx([0.5, 0.5], abs=1e-9)
    with pytest.raises(ValueError, match="shape"):
        _least_cost(np.zeros((1, 3)), np.ones(1), _A, np.ones(1), np.ones(2), 1e-6)
    with pytest.raises(ValueError, match="shape"):
        _least_cost(np.zeros((1, 2)), np.ones(1), _A, np.ones(1), np.array([1.0, 0.0]), 1e-6)


# After-merge read of #6954 and #7090: the solve uses the weights divided by the largest,
# so the thrust does not depend on the weight unit or scale (#7090, one line).

@pytest.mark.parametrize("c", [1e-9, 1e-8, 1.0, 1e6, 1e9, 1e12])
def test_uniform_weight_scale_leaves_thrust_unchanged(c):
    # Weights c x (1, 1): same (70, 50) split as unit weights, cost 7400 c.
    a = allocate_thrust(_pair(), (120.0, 0.0, 0.0), weights=(c, c))
    assert a.thrust_kN["T1"] == pytest.approx((70.0, 0.0), abs=1e-5)
    assert a.thrust_kN["T2"] == pytest.approx((50.0, 0.0), abs=1e-5)
    assert a.cost == pytest.approx(7400.0 * c, rel=1e-6)


def test_weight_unit_does_not_change_thrust():
    # Inverse-square capacity weights with T in N are those in kN times 1e-6: same thrust.
    ts = [Thruster("PS", -40.0, 8.0, 1000.0), Thruster("SB", -40.0, -8.0, 1000.0),
          Thruster("BOW", 40.0, 0.0, 600.0)]
    demand = (1200.0, 300.0, 2000.0)
    kn = allocate_thrust(ts, demand, weights=[1.0 / t.max_thrust_kN**2 for t in ts])
    n = allocate_thrust(ts, demand, weights=[1.0 / (1e3 * t.max_thrust_kN)**2 for t in ts])
    for t in ts:
        assert n.thrust_kN[t.name] == pytest.approx(kn.thrust_kN[t.name], abs=1e-6)
    assert n.cost == pytest.approx(kn.cost * 1e-6, rel=1e-9)


def test_numpy_integer_weights_scaled():
    a = allocate_thrust(_pair(), (120.0, 0.0, 0.0), weights=np.array([10**9, 10**9], dtype=np.int64))
    assert a.thrust_kN["T1"] == pytest.approx((70.0, 0.0), abs=1e-5)
    assert a.cost == pytest.approx(7400.0e9, rel=1e-6)


@pytest.mark.parametrize("zone", [(180.0, 360.0), (190.0, 360.0), (90.0, 360.0)])
def test_thrust_along_a_sector_edge(zone):
    # T2's allowed wedge starts on the 0 deg ray, and the balance forces T2 onto that ray.
    # 120 kN: (70, 50), cost 7400 (not the LP start (100, 20), cost 10400).
    a = allocate_thrust(_pair(forbidden_zones_deg=(zone,)), (120.0, 0.0, 0.0))
    assert a.thrust_kN["T1"] == pytest.approx((70.0, 0.0), abs=1e-5)
    assert a.thrust_kN["T2"] == pytest.approx((50.0, 0.0), abs=1e-5)
    assert a.cost == pytest.approx(7400.0, rel=1e-6)
    # 60 kN: (30, 30), cost 900 + 900 = 1800.
    b = allocate_thrust(_pair(forbidden_zones_deg=(zone,)), (60.0, 0.0, 0.0))
    assert b.thrust_kN["T1"] == pytest.approx((30.0, 0.0), abs=1e-5)
    assert b.thrust_kN["T2"] == pytest.approx((30.0, 0.0), abs=1e-5)
    assert b.cost == pytest.approx(1800.0, rel=1e-6)


_FEW = [
    # One azimuth at the origin: all of the 50 kN surge, cost 2500.
    ([Thruster("A", 0.0, 0.0, 100.0)], (50.0, 0.0, 0.0), {"A": (50.0, 0.0)}, 2500.0),
    ([Thruster("A", 0.0, 0.0, 100.0)], (0.0, 0.0, 0.0), {"A": (0.0, 0.0)}, 0.0),
    # At y = 5: Mz = x Fy - y Fx = -5 x 50 = -250.
    ([Thruster("A", 0.0, 5.0, 100.0)], (50.0, 0.0, -250.0), {"A": (50.0, 0.0)}, 2500.0),
    # Fixed props at y = +-5: -5 f1 + 5 f2 = 0 and f1 + f2 = 100, so 50 each, cost 5000.
    ([Thruster("P", 0.0, 5.0, 100.0, azimuth=False), Thruster("S", 0.0, -5.0, 100.0, azimuth=False)],
     (100.0, 0.0, 0.0), {"P": (50.0, 0.0), "S": (50.0, 0.0)}, 5000.0),
    # Tunnels at x = 30 and -20: f1 + f2 = 60, 30 f1 - 20 f2 = 800, so (40, 20), cost 2000.
    ([Thruster("B", 30.0, 0.0, 100.0, azimuth=False, direction_deg=90.0),
      Thruster("S", -20.0, 0.0, 100.0, azimuth=False, direction_deg=90.0)],
     (0.0, 60.0, 800.0), {"B": (0.0, 40.0), "S": (0.0, 20.0)}, 2000.0),
]


@pytest.mark.parametrize("ts, demand, thrust, cost", _FEW)
def test_fewer_free_variables_than_balance_rows(ts, demand, thrust, cost):
    a = allocate_thrust(ts, demand)
    assert a.feasible
    for name, f in thrust.items():
        assert a.thrust_kN[name] == pytest.approx(f, abs=1e-6)
    assert a.cost == pytest.approx(cost, rel=1e-9, abs=1e-9)


def test_single_thruster_infeasible_demand():
    # A lone azimuth at the origin cannot give a yaw moment.
    a = allocate_thrust([Thruster("A", 0.0, 0.0, 100.0)], (10.0, 0.0, 5.0))
    assert not a.feasible and a.cost == math.inf


@pytest.mark.parametrize("zones, limit, thrust", [
    ((), 150.0, {"T1": (100.0, 0.0), "T2": (50.0, 0.0)}),
    (((-30.0, 30.0),), 100.0, {"T1": (100.0, 0.0), "T2": (0.0, 0.0)}),
])
@pytest.mark.parametrize("excess", [0.0, 1e-12, 1e-10, 1e-9])
def test_demand_within_rounding_of_the_limit(zones, limit, thrust, excess):
    # Never an exception: an allocation at the limit (within _LIMIT_RTOL) or no allocation.
    a = allocate_thrust(_pair(forbidden_zones_deg=zones), (limit * (1.0 + excess), 0.0, 0.0))
    if excess == 0.0:
        assert a.feasible
    if a.feasible:
        for name, f in thrust.items():
            assert a.thrust_kN[name] == pytest.approx(f, abs=1e-4)
    else:
        assert a.thrust_kN == {} and a.cost == math.inf


@pytest.mark.parametrize("demand", [np.full(3, np.nan), [None, None, None]])
def test_fully_missing_demand_refused(demand):
    with pytest.raises((TypeError, ValueError)):
        allocate_thrust(_pair(), demand)


def test_fully_missing_weights_refused():
    with pytest.raises((TypeError, ValueError)):
        allocate_thrust(_pair(), (10.0, 0.0, 0.0), weights=np.full(2, np.nan))


# Second read of #7090: max_change_kN = 0 holds a thruster at its previous thrust; a
# demand within rounding of the held total gives the held thrust or no allocation.
_HELD_PR = [
    # Pair held at (70, 0) and (50, 0): surge 70 + 50 = 120.
    (_pair, (120.0, 0.0, 0.0), {"T1": (70.0, 0.0), "T2": (50.0, 0.0)}, 0),
    # Pair held at (60, 0) and (40, 0): surge 100.
    (_pair, (100.0, 0.0, 0.0), {"T1": (60.0, 0.0), "T2": (40.0, 0.0)}, 0),
    # Off-axis hold: Fx 30 + 20 = 50, Fy 5 - 5 = 0, Mz = 10 x 5 + (-10) x (-5) = 100.
    (_pair, (50.0, 0.0, 100.0), {"T1": (30.0, 5.0), "T2": (20.0, -5.0)}, 0),
    # Four azimuths held at (25, 0): surge 100; d added to Fx, Fy or Mz (x 100).
    (_four_azimuths, (100.0, 0.0, 0.0), {n: (25.0, 0.0) for n, _, _ in _LAYOUT}, 0),
    (_four_azimuths, (100.0, 0.0, 0.0), {n: (25.0, 0.0) for n, _, _ in _LAYOUT}, 1),
    (_four_azimuths, (100.0, 0.0, 0.0), {n: (25.0, 0.0) for n, _, _ in _LAYOUT}, 2),
]


@pytest.mark.parametrize("layout, demand, held, axis", _HELD_PR)
@pytest.mark.parametrize("d", [0.0, 1e-9, 1e-8, 1e-7])
def test_held_thruster_with_demand_within_rounding(layout, demand, held, axis, d):
    # Never an exception: the held thrust (within _LIMIT_RTOL) or no allocation.
    tau = list(demand)
    tau[axis] += d * (100.0 if axis == 2 else 1.0)
    a = allocate_thrust(layout(), tau, previous_kN=held, max_change_kN=[0.0] * len(held))
    if d == 0.0:
        assert a.feasible
    if a.feasible:
        for name, f in held.items():
            assert a.thrust_kN[name] == pytest.approx(f, abs=1e-4)
    else:
        assert a.thrust_kN == {} and a.cost == math.inf


@pytest.mark.parametrize("weights, thrust", [
    # T2 cheap: T2 at its 50 kN limit, T1 = 120 - 50 = 70.
    ((1.0, 1e-6), {"T1": (70.0, 0.0), "T2": (50.0, 0.0)}),
    ((1e6, 1.0), {"T1": (70.0, 0.0), "T2": (50.0, 0.0)}),
    # T1 cheap: T1 at its 100 kN limit, T2 = 20.
    ((1e-6, 1.0), {"T1": (100.0, 0.0), "T2": (20.0, 0.0)}),
    (np.array([1, 10**6], dtype=np.int32), {"T1": (100.0, 0.0), "T2": (20.0, 0.0)}),
])
def test_large_weight_ratio_solved(weights, thrust):
    a = allocate_thrust(_pair(), (120.0, 0.0, 0.0), weights=weights)
    for name, f in thrust.items():
        assert a.thrust_kN[name] == pytest.approx(f, abs=1e-6)


@pytest.mark.parametrize("c", [1e-300, 1e300])
def test_extreme_uniform_weight_scale(c):
    a = allocate_thrust(_pair(), (120.0, 0.0, 0.0), weights=(c, c))
    assert a.thrust_kN["T1"] == pytest.approx((70.0, 0.0), abs=1e-6)
    assert a.thrust_kN["T2"] == pytest.approx((50.0, 0.0), abs=1e-6)


# Fourth read of #7090: skewed weights stopped SLSQP early with a feasible, costly
# result. Fifth read: the relative stop that fixed it raised on ordinary inputs.
# SLSQP now works on the balance written in variables whose cost is a plain sum of
# squares (the square-root-of-weight scaling of the fifth read was cut in the sixth);
# weight ratios past 1e6 are refused, as the solve can raise or end measurably above
# an independent QP solver there (PR body).

def _skewed():
    return [Thruster("A", 20.0, 5.0, 1000.0), Thruster("B", 20.0, -10.0, 1000.0),
            Thruster("C", 50.0, 0.0, 1000.0)]


def test_skewed_weights_give_the_least_cost():
    # Weights (1e6, 1, 1). With A at zero, B and C give Fx = 1300, Fy = -700 and
    # Mz = 10 fxB + 20 fyB + 50 fyC = -8000, so fxB = 2700 + 3 s for fyB = s; the cost
    # (2700 + 3s)^2 + s^2 + (1400 + 3s)^2 + (700 + s)^2 is least at 13000 + 20 s = 0,
    # s = -650: B (750, -650), |B| = 992.5 kN, C (550, -50), cost 562500 + 422500
    # + 302500 + 2500 = 1290000. A's small share lowers that to 1289999.375 (Clarabel).
    # Round 3 of this PR gave 1292039.4 (0.16 % high); main was already right here.
    a = allocate_thrust(_skewed(), (1300.0, -700.0, -8000.0), weights=(1e6, 1.0, 1.0))
    assert a.feasible
    assert a.cost <= 1290000.0
    assert a.cost == pytest.approx(1289999.375, rel=1e-9)
    assert a.thrust_kN["B"] == pytest.approx((750.0, -650.0), abs=1e-2)
    assert a.thrust_kN["C"] == pytest.approx((550.0, -50.0), abs=1e-2)
    assert a.thrust_kN["A"] == pytest.approx((0.0, 0.0), abs=1e-2)


def _four_skewed():
    return [Thruster("A", -24.0, 9.0, 600.0), Thruster("B", -2.0, -11.0, 1000.0),
            Thruster("C", 37.0, 10.0, 600.0), Thruster("D", 44.0, 10.0, 600.0)]


@pytest.mark.parametrize("w, cost", [(5.0, 199.864249354), (50.0, 199.916357628)])
def test_four_azimuths_skewed_weights(w, cost):
    # Weights (w, 8e-4, 1.4e-2, 5e-5): ratio w / 5e-5 = 1e5 and 1e6. Cost from Clarabel.
    a = allocate_thrust(_four_skewed(), (890.0, 468.0, 11.0), weights=(w, 8e-4, 1.4e-2, 5e-5))
    assert a.feasible
    assert a.cost == pytest.approx(cost, rel=1e-8)


@pytest.mark.parametrize("w", [1e3, 1e4, 1e5])
def test_four_azimuths_ratio_past_1e6_refused(w):
    # Ratio w / 5e-5 = 2e7, 2e8 and 2e9; before the fix 1e4 and 1e5 gave 249.7 and 1868
    # (least 199.92) with feasible=True.
    with pytest.raises(ValueError, match="ratio"):
        allocate_thrust(_four_skewed(), (890.0, 468.0, 11.0), weights=(w, 8e-4, 1.4e-2, 5e-5))


def test_weight_ratio_bound_is_exact():
    allocate_thrust(_pair(), (120.0, 0.0, 0.0), weights=(1e6, 1.0))
    with pytest.raises(ValueError, match="ratio"):
        allocate_thrust(_pair(), (120.0, 0.0, 0.0), weights=(np.nextafter(1e6, 2e6), 1.0))


def test_huge_weights_keep_the_cheapest_sector():
    # Both thrusters forbid 45 to 135 deg. Unit weights: fy1 + fy2 = -40 and
    # 10 fy1 - 10 fy2 = -200 give fy = (-30, -10), fx 15 each, cost 1450. At weights
    # 1e308 the cost overflows to inf; the sector is still chosen by the scaled cost.
    ts = [Thruster("T1", 10.0, 0.0, 100.0, forbidden_zones_deg=((45.0, 135.0),)),
          Thruster("T2", -10.0, 0.0, 50.0, forbidden_zones_deg=((45.0, 135.0),))]
    ref = allocate_thrust(ts, (30.0, -40.0, -200.0))
    assert ref.cost == pytest.approx(1450.0, rel=1e-9)
    big = allocate_thrust(ts, (30.0, -40.0, -200.0), weights=(1e308, 1e308))
    assert big.feasible and big.cost == math.inf
    assert big.thrust_kN["T1"] == pytest.approx((15.0, -30.0), abs=1e-6)
    assert big.thrust_kN["T2"] == pytest.approx((15.0, -10.0), abs=1e-6)


@pytest.mark.parametrize("weights", [
    (1.0, 1e-12), (1.0, 1e-24), (1.0, 1e-300), (1e-40, 1.0), (1e12, 1.0),
    (1e200, 1e-200), (1.0, 5e-324), (1e308, 1e-1),
    np.array([1, 2147483647], dtype=np.int32),
])
def test_weight_ratio_past_1e6_refused(weights):
    with pytest.raises(ValueError, match="ratio"):
        allocate_thrust(_pair(), (120.0, 0.0, 0.0), weights=weights)


# Fifth read of #7090: default weights, ordinary inputs. The relative SLSQP stop
# raised RuntimeError (line search) at Mz -151 and on (2, 1, -33) below; main solves
# both. Costs from Clarabel 0.11.1 over every sector (interior point, so a hair above).

def _read5_trio():
    return [Thruster("A", -38.0, 11.0, 100.0),
            Thruster("B", 25.0, 10.0, 2000.0, forbidden_zones_deg=((222.0, 354.0),)),
            Thruster("C", 12.0, 6.0, 1000.0)]


@pytest.mark.parametrize("mz, cost", [(-150.0, 32.622948485), (-151.0, 32.8474008558),
                                      (-152.0, 33.0730605501)])
def test_default_weights_ordinary_demand_solved(mz, cost):
    a = allocate_thrust(_read5_trio(), (1.0, -5.0, mz))
    assert a.feasible
    assert a.cost == pytest.approx(cost, rel=1e-7)


def test_small_demand_five_thrusters_least_cost():
    # Demand (2, 1, -33) kN, kN m on thrusters of up to 2000 kN: costs near 1e-7 in
    # scaled units. Clarabel gives 1.66349690882 (its absolute gap stop is 1e-12, so
    # good to about 1e-6 here); main gives 1.66349661477. The relative stop raised.
    ts = [Thruster("T0", -34.0, 7.0, 2000.0, forbidden_zones_deg=((73.0, 150.0),)),
          Thruster("T1", -33.0, 12.0, 600.0, forbidden_zones_deg=((341.0, 471.0),)),
          Thruster("T2", 46.0, 11.0, 600.0),
          Thruster("T3", 34.0, -7.0, 300.0),
          Thruster("T4", 29.0, 8.0, 300.0, forbidden_zones_deg=((316.0, 405.0),))]
    a = allocate_thrust(ts, (2.0, 1.0, -33.0))
    assert a.feasible
    assert a.cost == pytest.approx(1.66349690882, rel=1e-6)


def test_spread_weights_ratio_1e6_solved():
    # Weights spread over the whole 1e6 ratio (Clarabel 375167.747681). Main's result
    # here depends on the platform: one run gave 375023.378 with T2 0.0033 deg inside
    # its forbidden sector (within the limit tolerance), another raised RuntimeError.
    ts = [Thruster("T0", 15.0, -9.0, 100.0), Thruster("T1", -20.0, 13.0, 2000.0),
          Thruster("T2", 42.0, 7.0, 300.0, forbidden_zones_deg=((65.0, 190.0),)),
          Thruster("T3", 29.0, -7.0, 2000.0, forbidden_zones_deg=((183.0, 207.0),)),
          Thruster("T4", 10.0, 13.0, 600.0)]
    a = allocate_thrust(ts, (-17.0, 6.0, 178.0), weights=(4412, 35931, 1, 10**6, 16327))
    assert a.feasible
    assert a.cost == pytest.approx(375167.747681, rel=1e-7)


# Sixth read of #7090: with weights (1, 1, 1, 1, 1e6) and a small demand, round 5's
# sqrt-weight scaling left SLSQP a cost near its absolute ftol (1e-14), and it stopped
# at the start, up to 34 % above the least cost. SLSQP now works in variables in which
# the cost is cost0 + |v|^2 exactly, divided by the square root of the start's cost,
# so the cost it sees is at most 1 and has no linear term to cancel (seventh read).

def _read6_one():
    return [Thruster("T0", -2.0, 6.0, 2000.0, forbidden_zones_deg=((207.0, 343.0),)),
            Thruster("T1", 30.0, 6.0, 1000.0, forbidden_zones_deg=((269.0, 24.0),)),
            Thruster("T2", -17.0, -1.0, 2000.0, forbidden_zones_deg=((61.0, 237.0),)),
            Thruster("T3", 12.0, 9.0, 1000.0, forbidden_zones_deg=((130.0, 307.0),)),
            Thruster("P", -24.0, 3.0, 100.0)]


def _read6_two():
    return [Thruster("T0", -26.0, -5.0, 1000.0, forbidden_zones_deg=((346.0, 137.0),)),
            Thruster("T1", 25.0, -10.0, 1000.0, forbidden_zones_deg=((161.0, 285.0),)),
            Thruster("T2", 17.0, -7.0, 2000.0, forbidden_zones_deg=((310.0, 77.0),)),
            Thruster("T3", -8.0, -6.0, 1000.0),
            Thruster("P", -3.0, 0.0, 100.0)]


_PENALISED = (1.0, 1.0, 1.0, 1.0, 1e6)


@pytest.mark.parametrize("layout, demand, cost, k", [
    # The allowed sectors are cones and no thrust limit binds (all thrusts under 31 kN),
    # so thrust scales with k and cost with k^2. Clarabel at the largest k: 1869.92241854
    # = 0.186992241854 x 100^2, and 213.796348152 = 2.13796348152 x 10^2.
    (_read6_one, (0.0, 0.0, 15.0), 0.186992241854, 1.0),
    (_read6_one, (0.0, 0.0, 15.0), 0.186992241854, 10.0),
    (_read6_one, (0.0, 0.0, 15.0), 0.186992241854, 100.0),
    (_read6_two, (1.0, 0.0, -31.0), 2.13796348152, 0.1),
    (_read6_two, (1.0, 0.0, -31.0), 2.13796348152, 1.0),
    (_read6_two, (1.0, 0.0, -31.0), 2.13796348152, 10.0),
])
def test_small_demand_penalised_thruster_least_cost(layout, demand, cost, k):
    # Round 5 gave 0.191170843 (2.2 % high) for the first, 2.15713178 (0.9 %) and
    # 0.0286603077 (34 %) for k = 1 and 0.1 of the second.
    a = allocate_thrust(layout(), [k * d for d in demand], weights=_PENALISED)
    assert a.feasible
    assert a.cost == pytest.approx(cost * k * k, rel=1e-8)


def test_small_demand_penalised_thruster_thrust():
    # Clarabel: T0 (-0.048978, -0.024955) kN; round 5 gave (0.021, -0.006).
    a = allocate_thrust(_read6_one(), (0.0, 0.0, 15.0), weights=_PENALISED)
    assert a.thrust_kN["T0"] == pytest.approx((-0.048978, -0.024955), abs=1e-5)
    assert a.thrust_kN["P"] == pytest.approx((0.0, 0.0), abs=1e-6)


@pytest.mark.parametrize("ts, demand, weights, cost", [
    # One cheap thruster (1e-6): Clarabel 9934.59213101.
    ([Thruster("T0", 23.0, 5.0, 300.0), Thruster("T1", -4.0, 10.0, 600.0, forbidden_zones_deg=((328.0, 458.0),)),
      Thruster("T2", 28.0, 0.0, 2000.0, forbidden_zones_deg=((85.0, 257.0),)),
      Thruster("T3", 29.0, 1.0, 300.0, forbidden_zones_deg=((240.0, 367.0),)), Thruster("P", 7.0, 1.0, 100.0)],
     (-270.0, 30.0, 930.0), (1.0, 1.0, 1.0, 1.0, 1e-6), 9934.59213101),
    # One penalised thruster, larger demand: Clarabel 39161.5037418. Round 5 raised here
    # (the linear program in sqrt-weight units returned an unknown status).
    ([Thruster("T0", -2.0, 1.0, 600.0, forbidden_zones_deg=((138.0, 256.0),)),
      Thruster("T1", 0.0, 10.0, 600.0, forbidden_zones_deg=((146.0, 317.0),)),
      Thruster("T2", 3.0, 0.0, 100.0, forbidden_zones_deg=((193.0, 326.0),)),
      Thruster("T3", -27.0, 12.0, 600.0, forbidden_zones_deg=((126.0, 168.0),)), Thruster("P", -16.0, 4.0, 100.0)],
     (90.0, -300.0, 840.0), _PENALISED, 39161.5037418),
    # Weights spread over 1e6: Clarabel 219941.04009 (weights divided by the largest;
    # with other scalings it stalled). On numpy 1.26.4 and scipy 1.15.3 main raises
    # here and round 5 returns 219941.039932; whether round 5 raises depends on the platform.
    ([Thruster("T0", -23.0, -5.0, 600.0, forbidden_zones_deg=((84.0, 138.0),)),
      Thruster("T1", -2.0, 2.0, 600.0, forbidden_zones_deg=((350.0, 479.0),)),
      Thruster("T2", 13.0, -1.0, 300.0, forbidden_zones_deg=((62.0, 146.0),)),
      Thruster("T3", -29.0, 11.0, 100.0, forbidden_zones_deg=((5.0, 121.0),)), Thruster("P", 8.0, 5.0, 100.0)],
     (-180.0, 300.0, 210.0), (1e6, 1.9524275244129958, 1.0, 5130.094671155351, 651778.5940240088),
     219941.04009),
])
def test_skewed_weights_both_directions_least_cost(ts, demand, weights, cost):
    a = allocate_thrust(ts, demand, weights=weights)
    assert a.feasible
    assert a.cost == pytest.approx(cost, rel=1e-8)


# Seventh read of #7090: one thruster penalised 1e6 and a demand under 1 kN. The
# whitened SLSQP of the sixth read left out the cost of the balance's least-norm point,
# so its objective started near -3.19e4 (A) and -11.7 (B) and the line search failed
# ("Positive directional derivative"): RuntimeError where main solved. Least cost from
# the second reader's exact solver, matched by a Lawson-Hanson least-distance solve.
@pytest.mark.parametrize("ts, demand, weights, cost", [
    ([Thruster("T0", 39.0, 9.0, 100.0),
      Thruster("T1", -49.0, 10.0, 2000.0, forbidden_zones_deg=((45.0, 116.0),)),
      Thruster("T2", 15.0, 6.0, 100.0, forbidden_zones_deg=((278.0, 54.0),)),
      Thruster("T3", -29.0, -6.0, 1000.0),
      Thruster("T4", 19.0, 11.0, 300.0, forbidden_zones_deg=((318.0, 16.0),))],
     (0.023749774130433745, -0.0033867206822264465, 0.4635669532874105),
     (1.0, 1.0, 1.0, 1.0, 1e6), 0.000226041981),
    ([Thruster("T0", 19.0, -3.0, 2000.0, forbidden_zones_deg=((165.0, 295.0),)),
      Thruster("T1", -24.0, -3.0, 1000.0, forbidden_zones_deg=((259.0, 15.0),)),
      Thruster("T2", 42.0, 8.0, 1000.0, forbidden_zones_deg=((276.0, 45.0),)),
      Thruster("T3", 29.0, 7.0, 300.0, forbidden_zones_deg=((3.0, 32.0),))],
     (0.0028162980162377937, -0.016045170152105565, 0.13084194895167187),
     (1.0, 1.0, 1e6, 1.0), 0.000148454481),
])
def test_small_demand_one_penalised_solves(ts, demand, weights, cost):
    a = allocate_thrust(ts, demand, weights=weights)
    assert a.feasible
    assert a.cost == pytest.approx(cost, rel=1e-8)


@pytest.mark.parametrize("w", [(1e-300, 1e-300), (5e-324, 5e-324), (1.7e308, 1.7e308)])
def test_least_cost_extreme_uniform_weights(w):
    # z1 + z2 = 1 with z >= 0 and equal weights: (0.5, 0.5) at any weight scale.
    z = _least_cost(-np.eye(2), np.zeros(2), _A, np.ones(1), np.array(w), 1e-6)
    assert z == pytest.approx((0.5, 0.5), abs=1e-9)


def test_least_cost_weight_underflow_refused():
    # 1e-300 / 1e300 underflows to 0 once divided by the largest weight.
    with pytest.raises(ValueError, match="weight"):
        _least_cost(-np.eye(2), np.zeros(2), _A, np.ones(1), np.array([1e300, 1e-300]), 1e-6)


@pytest.mark.parametrize("d", [1e-9, 1e-80, 1e-300])
def test_tiny_demand_split(d):
    # Equal arms, no moment: half of the surge on each thruster, at any demand size.
    a = allocate_thrust(_pair(), (d, 0.0, 0.0))
    assert a.thrust_kN["T1"][0] == pytest.approx(0.5 * d, rel=1e-9)
    assert a.thrust_kN["T2"][0] == pytest.approx(0.5 * d, rel=1e-9)


def _bow_stern_propeller(y_p):
    # A non-reversing propeller P and three tunnels on the centre line (#7090 read 8).
    tun = dict(azimuth=False, direction_deg=90.0)
    return [Thruster("P", -28.0, y_p, 100.0, azimuth=False, direction_deg=0.0, reverse_fraction=0.0),
            Thruster("T0", 30.0, 0.0, 100.0, **tun), Thruster("T1", -10.0, 0.0, 100.0, **tun),
            Thruster("T2", -20.0, 0.0, 100.0, **tun)]


# By hand, weights (1, 1, 1, 10): Fx = 0 gives P = 0 on its bound. For (0, Fy, Mz) the
# sway and yaw rows give T0 = (Mz + 10 Fy) / 40 + 0.25 T2 and T1 = (30 Fy - Mz) / 40 - 1.25 T2;
# the cost T0^2 + T1^2 + 10 T2^2 is least at T2 = -2 (0.25 a - 1.25 b) / 23.25,
# a and b the constant parts. (0, 1, 50): a = 1.5, b = -0.5, T2 = -2/23.25, cost 2.41398.
# (0, 0, 100): a = 2.5, b = -2.5, T2 = -7.5/23.25, cost 11.2903.
@pytest.mark.parametrize("y_p", [5.0, -5.0])
@pytest.mark.parametrize("demand, t2, cost", [
    ((0.0, 1.0, 50.0), -2.0 / 23.25, 2.413978494624),
    ((0.0, 0.0, 100.0), -7.5 / 23.25, 11.290322580645),
])
def test_limit_fixed_by_the_balance_keeps_the_least_cost(y_p, demand, t2, cost):
    a = allocate_thrust(_bow_stern_propeller(y_p), demand, weights=(1, 1, 1, 10))
    assert a.feasible and a.cost == pytest.approx(cost, rel=1e-9)
    assert a.thrust_kN["T2"][1] == pytest.approx(t2, rel=1e-7)
    assert abs(a.thrust_kN["P"][0]) <= 1e-9


def test_negative_surge_on_a_non_reversing_propeller_is_infeasible():
    # Only P gives surge and it cannot reverse: a surge of -1 kN cannot be met.
    a = allocate_thrust(_bow_stern_propeller(5.0), (-1.0, 1.0, 50.0), weights=(1, 1, 1, 10))
    assert not a.feasible and a.cost == math.inf


def _line_least_cost(ts, demand, w):
    # Exact least cost for fixed and tunnel thrusters: each thrust is free, at its upper
    # or at its lower bound; every combination's equality program is solved, the
    # cheapest one inside the bounds kept (convex, so it is the optimum).
    import itertools
    d = [math.radians(t.direction_deg) for t in ts]
    a = np.array([[math.cos(v) for v in d], [math.sin(v) for v in d],
                  [t.x_m * math.sin(v) - t.y_m * math.cos(v) for t, v in zip(ts, d)]])
    hi = np.array([t.max_thrust_kN for t in ts])
    lo = -np.array([t.reverse_fraction * t.max_thrust_kN for t in ts])
    root = 1.0 / np.sqrt(np.asarray(w, float))
    best = math.inf
    for state in itertools.product((0, 1, -1), repeat=len(ts)):
        rows, rhs = [a], [np.asarray(demand, float)]
        for i, s in enumerate(state):
            if s:
                e = np.zeros((1, len(ts)))
                e[0, i] = 1.0
                rows.append(e)
                rhs.append([hi[i] if s > 0 else lo[i]])
        m, r = np.vstack(rows), np.concatenate(rhs)
        x = root * np.linalg.lstsq(m * root, r, rcond=None)[0]
        if np.max(np.abs(m @ x - r)) <= 1e-9 * max(1.0, np.max(np.abs(r))) \
                and np.all(x <= hi + 1e-9) and np.all(x >= lo - 1e-9):
            best = min(best, float(np.sum(np.asarray(w) * x * x)))
    return best


def test_sweep_of_propeller_and_tunnel_layouts_matches_the_exact_least_cost():
    # 120 seeded layouts: one propeller (some non-reversing), one to three tunnels,
    # some with a fixed thruster at a random angle; weights up to a ratio of 100.
    rng = np.random.default_rng(8)
    tun = dict(azimuth=False, direction_deg=90.0)
    checked = 0
    for _ in range(120):
        ts = [Thruster("P", float(rng.integers(-40, -20)), float(rng.integers(-8, 9)), 100.0,
                       azimuth=False, direction_deg=float(rng.choice([0.0, 180.0])),
                       reverse_fraction=float(rng.choice([0.0, 0.5, 1.0])))]
        ts += [Thruster(f"T{i}", float(rng.integers(-40, 41)), 0.0, 100.0, **tun)
               for i in range(int(rng.integers(1, 4)))]
        if rng.random() < 0.3:
            ts.append(Thruster("F", float(rng.integers(-30, 31)), float(rng.integers(-8, 9)), 100.0,
                               azimuth=False, direction_deg=float(rng.integers(0, 360))))
        w = rng.choice([1.0, 10.0, 100.0], len(ts))
        demand = (float(rng.choice([0.0, rng.normal() * 30])), float(rng.normal() * 30),
                  float(rng.normal() * 900))
        exact = _line_least_cost(ts, demand, w)
        a = allocate_thrust(ts, demand, weights=w)
        if math.isfinite(exact):
            checked += 1
            assert a.feasible and a.cost <= exact * (1 + 1e-9) + 1e-12
    assert checked >= 40
