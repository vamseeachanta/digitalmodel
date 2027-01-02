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
    # Sharing the excess equally adds d/2 per thruster. For increments u + v = d
    # within 1e-4 kN each, the cost increase is 100d + 100u + u^2 + v^2 < 0.03.
    a = allocate_thrust(_pair(), (150.0 + d, 0.0, 0.0))
    assert a.feasible and _within_limits(a, {"T1": 100.0, "T2": 50.0})
    assert sum(f[0] for f in a.thrust_kN.values()) == pytest.approx(150.0 + d, abs=1e-9)
    assert 12500.0 < a.cost <= 12500.03


@pytest.mark.parametrize("surge", [400.000220, 400.000221, 400.000222, 400.000223,
                                   400.000224, 400.000225, 400.000226])
def test_four_thrusters_at_feasibility_boundary(surge):
    a = allocate_thrust(_four_azimuths(), (surge, 0, 0))
    assert a.feasible and _within_limits(a, dict.fromkeys(_NAMES, 100.0))
    # Equal sharing attains the minimum sum of squares for the required surge.
    assert a.cost == pytest.approx(surge**2 / 4, abs=1e-8)
    for fx, fy in a.thrust_kN.values():
        assert (fx, fy) == pytest.approx((surge / 4, 0), abs=1e-7)


def test_weighted_four_thrusters_at_feasibility_boundary():
    surge = 400.000211
    a = allocate_thrust(_four_azimuths(), (surge, 0, 0), weights=(1, 2, 3, 4))
    assert a.feasible and _within_limits(a, dict.fromkeys(_NAMES, 100.0))
    assert sum(fx for fx, _ in a.thrust_kN.values()) == pytest.approx(surge, abs=1e-9)
    # Equal sharing is feasible and gives an upper bound on minimum cost.
    assert a.cost <= 10 * (surge / 4)**2 * (1 + 1e-6)


def test_failed_gradient_lp_retries_and_checks_cost(monkeypatch):
    from scipy.optimize import OptimizeResult, linprog

    from digitalmodel.marine_ops import dp_thrust_allocation as solver

    def fail_first_lp(*args, **kwargs):
        monkeypatch.setattr(solver, "linprog", linprog)
        return OptimizeResult(status=2)

    monkeypatch.setattr(solver, "linprog", fail_first_lp)
    # Minimise (y - 1)^2 on [0, 2]. Returning the feasible start 2 costs 1.
    y = solver._frank_wolfe(np.array([2.]), np.array([np.nan]), np.array([[1.], [-1.]]),
                            np.array([2., 0.]), np.eye(1), np.array([-1.]), 1.)
    assert y == pytest.approx([1.0], abs=1e-10)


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
    # Each shortfall d is under 1e-4 kN even though their sum 2d exceeds it.
    # A 30 kN share per unit gives a cost of 1800.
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


# After-merge read of #8154.
def test_releasing_one_thruster_preserves_sway_and_yaw_feasibility():
    ts = [Thruster("A", 10, 0, 100), Thruster("B", -10, 0, 100)]
    previous = {"A": (0, 50.00008), "B": (0, 0)}
    # The previous sway misses by 0.00008 kN and 10 times that sway
    # gives 500.0008 kN m, only 0.0004 kN m below the demanded yaw.
    results = [allocate_thrust(ts, (0, 50, 500.0012), previous_kN=previous,
                               max_change_kN=(rate, 0)) for rate in (0, 1)]
    assert [a.feasible for a in results] == [True, True]
    for a in results:
        assert a.thrust_kN["B"] == (0, 0)
        fx, fy = a.thrust_kN["A"]
        assert abs(fx) <= 0.0001 and abs(fy - 50) <= 0.0001
        assert abs(10 * fy - 500.0012) <= 0.0005000012
    # Even 50.0001 kN gives only 500.001 kN m, short by 0.0006 kN m.
    assert not allocate_thrust(ts, (0, 50, 500.0016), previous_kN=previous,
                               max_change_kN=(1, 0)).feasible


def test_tiny_rate_preserves_a_held_solution_when_exact_balance_exceeds_rate():
    # Each component misses by 0.00009 kN. The exact vector would have to
    # move sqrt(2) times that far, beyond the rate even with 0.0001 kN slack.
    ts = [Thruster("A", 0, 0, 100)]
    results = [allocate_thrust(ts, (0.00009, 0.00009, 0), previous_kN={"A": (0, 0)},
                               max_change_kN=(rate,)) for rate in (0, 1e-9)]
    assert [a.feasible for a in results] == [True, True]
    assert math.hypot(*results[1].thrust_kN["A"]) <= 0.000100001


def test_row_tolerances_at_the_last_reachable_yaw():
    # At the largest permitted sway (50.0001 kN), yaw is 500.001 kN m.
    # The demand can reach 500.001 / (1 - 1e-6) = 500.0015000015... kN m.
    ts = [Thruster("A", 10, 0, 100)]
    for yaw in (500.0011, 500.0015):
        a = allocate_thrust(ts, (0, 50, yaw))
        assert a.feasible
        _, fy = a.thrust_kN["A"]
        assert abs(fy - 50) <= 0.0001
        assert abs(10 * fy - yaw) <= yaw * 1e-6
    assert not allocate_thrust(ts, (0, 50, 500.001500002)).feasible


def test_least_cost_uses_both_balance_rows_and_retains_the_weighted_minimum():
    from digitalmodel.marine_ops.dp_thrust_allocation import _least_cost

    # 1.0006 = (10.011 - 0.005) / 10 <= x + y <= 1.001.
    # Minimising x^2 + 3 y^2 splits the smallest sum in the ratio 3:1.
    matrix = np.array([[1, 1], [10, 10]], dtype=np.int64)
    z = _least_cost(np.empty((0, 2)), [], matrix, [1, 10.011], [1, 3], [0.001, 0.005])
    assert z == pytest.approx([0.75045, 0.25015], abs=1e-8)


@pytest.mark.parametrize("matrix", [
    [[1, np.nan], [10, np.nan]],
    np.ma.array([[1, 1], [10, 10]], mask=[[False, True], [False, True]]),
])
def test_least_cost_rejects_a_missing_balance_column(matrix):
    from digitalmodel.marine_ops.dp_thrust_allocation import _least_cost

    with pytest.raises(ValueError, match="^a_eq"):
        _least_cost(np.empty((0, 2)), [], matrix, [1, 10.011], [1, 3], [0.001, 0.005])


def test_zero_integer_tolerance_allows_an_exact_split_despite_svd_roundoff():
    from digitalmodel.marine_ops.dp_thrust_allocation import _least_cost

    # Both halves of one are exactly representable. The computed
    # pseudoinverse can still give a sum just below one.
    row = np.array([[1, 1]], dtype=np.uint64)
    z = _least_cost(row, [2], row, [1], [1, 1], np.int32(0))
    assert z is not None
    assert z.sum() == 1
    assert z == pytest.approx([0.5, 0.5], abs=1e-9)


@pytest.mark.parametrize("factor", [np.int64(200), 1e-12])
def test_scaling_all_weights_preserves_thrust_and_scales_cost(factor):
    weights = np.array([1, 2, 3, 4], dtype=np.int32)
    base = allocate_thrust(_four_azimuths(), (350, 0, 0), weights=weights)
    scaled = allocate_thrust(_four_azimuths(), (350, 0, 0), weights=factor * weights)
    assert base.feasible and scaled.feasible
    for name in _NAMES:
        assert scaled.thrust_kN[name] == pytest.approx(base.thrust_kN[name], abs=1e-6)
    # Independent weighted least norm with five tight rows: the three
    # balances and Fx + tan(2.5 deg) Fy = 100 for each of T1 and T2.
    # With those rows C and right-hand side d, J = d' (C W^-1 C')^-1 d.
    assert base.cost == pytest.approx(68631.589306, rel=1e-9)
    assert scaled.cost == pytest.approx(factor * base.cost, rel=1e-9, abs=0)


@pytest.mark.parametrize("rating_a", [100, 0.6])
def test_low_surge_with_unequal_weights(rating_a):
    ts = [Thruster("A", -10, 0, rating_a), Thruster("B", 10, 0, 100),
          Thruster("C", 20, 0, 100)]
    weights = np.array([1, 2, 100000], dtype=np.int32)
    a = allocate_thrust(ts, (1, 0, 0), weights=weights)
    # Free thrusters share surge in inverse proportion to weight. If A
    # saturates, only B and C share the balance. Sway is zero throughout.
    fx_a = min(rating_a, 1 / (1 + 1 / 2 + 1 / 100000))
    remainder_cost = (1 - fx_a) ** 2 / (1 / 2 + 1 / 100000)
    assert a.feasible
    assert a.cost == pytest.approx(fx_a**2 + remainder_cost, rel=1e-9)
    fx_c = (1 - fx_a) * 2 / (100000 + 2)
    for name, fx in zip("ABC", (fx_a, 1 - fx_a - fx_c, fx_c)):
        assert a.thrust_kN[name] == pytest.approx((fx, 0), abs=1e-7)


@pytest.mark.parametrize("weight", [0.02, 0.015])
def test_unequal_weights_near_saturation_preserve_the_unrelaxed_minimum(weight):
    # T1 and T3 saturate at the 100 kN vertices. T2 and T4 share the
    # remaining 180 kN and cancel 2 * 10 * (100 - 90) kN m of yaw
    # with opposite sway forces 60 m apart.
    a = allocate_thrust(_four_azimuths(), (380, 0, 0), weights=(weight, 1, weight, 1))
    assert a.feasible
    expected = ((100, 0), (90, 10 / 3), (100, 0), (90, -10 / 3))
    for name, force in zip(_NAMES, expected):
        assert a.thrust_kN[name] == pytest.approx(force, abs=1e-7)
    assert a.cost == pytest.approx(2 * (weight * 100**2 + 90**2 + (10 / 3)**2), rel=1e-9)


def test_fixed_thruster_uses_own_rating_for_feedback():
    ts = [Thruster("A", 10, -10, 20, azimuth=False), Thruster("B", 0, 0, 100)]
    previous = {"A": (10, 0), "B": (0, 50)}
    demand = (10, 50, 100.0012)
    for _ in range(2):
        a = allocate_thrust(ts, demand, previous_kN=previous, max_change_kN=(1, 0))
        assert a.feasible
        previous = a.thrust_kN
    assert abs(previous["A"][1]) <= 20 * 1e-6


def test_fixed_thruster_cannot_borrow_perpendicular_tolerance():
    ts = [Thruster("A", 10, -10, 20, azimuth=False), Thruster("B", 0, 0, 100)]
    # At most 10 * (10.0001 + 0.00002) = 100.0012 kN m, short of
    # 100.002 kN m even after allowing 100.002 * 1e-6 kN m yaw error.
    a = allocate_thrust(ts, (10, 50, 100.002), previous_kN={"A": (10, 0), "B": (0, 50)},
                        max_change_kN=(1, 0))
    assert not a.feasible
