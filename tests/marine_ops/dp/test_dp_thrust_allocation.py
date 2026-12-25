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


# After-merge read of #6954: the old solve started SLSQP at the LP vertex and checked
# feasibility only, so a non-optimal start passed as cheapest or SLSQP refused a feasible demand.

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


# Second read of #7090: max_change_kN = 0 puts every polygon row of a held thruster on
# one point, which stopped NNLS and raised before any limit widening was tried.
_HELD = [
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


@pytest.mark.parametrize("layout, demand, held, axis", _HELD)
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


@pytest.mark.parametrize("weights", [(1.0, 1e-24), (1.0, 1e-300), (1e-40, 1.0),
                                     (1e200, 1e-200), (1.0, 1e-12 / (1.0 + 1e-9))])
def test_weight_ratio_above_1e12_refused(weights):
    # Past a ratio of 1e24 the rank test dropped a balance row and a feasible demand
    # came back infeasible; the bound 1e12 keeps the thrust error near 2e-9 kN.
    with pytest.raises(ValueError, match="ratio"):
        allocate_thrust(_pair(), (120.0, 0.0, 0.0), weights=weights)


@pytest.mark.parametrize("weights, thrust", [
    # T2 cheap: T2 at its 50 kN limit, T1 = 120 - 50 = 70.
    ((1.0, 1e-12), {"T1": (70.0, 0.0), "T2": (50.0, 0.0)}),
    ((1e12, 1.0), {"T1": (70.0, 0.0), "T2": (50.0, 0.0)}),
    # T1 cheap: T1 at its 100 kN limit, T2 = 20.
    ((1e-12, 1.0), {"T1": (100.0, 0.0), "T2": (20.0, 0.0)}),
    (np.array([1, 10**12], dtype=np.int64), {"T1": (100.0, 0.0), "T2": (20.0, 0.0)}),
])
def test_weight_ratio_of_1e12_solved(weights, thrust):
    a = allocate_thrust(_pair(), (120.0, 0.0, 0.0), weights=weights)
    for name, f in thrust.items():
        assert a.thrust_kN[name] == pytest.approx(f, abs=1e-6)
