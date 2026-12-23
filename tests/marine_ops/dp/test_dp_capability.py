"""Hand checks for the DP capability linear program (#3929, first slice)."""

import math

import numpy as np
import pytest

from digitalmodel.marine_ops.dp_capability import (
    Thruster,
    capability_polar,
    worst_case_failure_polar,
)


def _four_azimuths(**kwargs):
    return [Thruster(name, x, y, 100.0, **kwargs)
            for name, x, y in (("T1", 30, 10), ("T2", 30, -10), ("T3", -30, 10), ("T4", -30, -10))]


def _directional():
    """Load per unit level acting toward the heading: (cos h, sin h) times the force."""
    return lambda h: (math.cos(math.radians(h)), math.sin(math.radians(h)), 0.0)


def test_four_azimuths_hold_400_in_every_vertex_direction():
    # Each azimuth gives 100 kN along the load line: q = 4 x 100 = 400 (kN per unit level).
    # 0, 45 and 90 deg are polygon vertices for 72 sides, so the result is exact.
    polar = capability_polar(_four_azimuths(), [0.0, 45.0, 90.0, 180.0], _directional())
    for p in polar:
        assert p.feasible
        assert p.level == pytest.approx(400.0, rel=1e-9)
        fx = sum(f[0] for f in p.thrust_kN.values())
        assert fx == pytest.approx(-400.0 * math.cos(math.radians(p.heading_deg)), abs=1e-6)


def test_polygon_bound_between_apothem_and_disc():
    # 2.5 deg lies mid-face: 400 cos(pi/72) = 399.619 <= q <= 400.
    (p,) = capability_polar(_four_azimuths(), [2.5], _directional())
    assert 400.0 * math.cos(math.pi / 72) - 1e-6 <= p.level <= 400.0 + 1e-9


def test_wind_speed_from_level():
    # Wind load 1 kN per (m/s)^2 in surge: q = 400 (m/s)^2 -> 20.000 m/s.
    (p,) = capability_polar(_four_azimuths(), [0.0], lambda h: (1.0, 0.0, 0.0))
    assert math.sqrt(p.level) == pytest.approx(20.0, rel=1e-9)


def test_fixed_load_reduces_the_level():
    # Current 100 kN in surge held first: q = 400 - 100 = 300.
    (p,) = capability_polar(_four_azimuths(), [0.0], lambda h: (1.0, 0.0, 0.0),
                            lambda h: (100.0, 0.0, 0.0))
    assert p.level == pytest.approx(300.0, rel=1e-9)


def test_fixed_load_beyond_capacity_is_not_feasible():
    (p,) = capability_polar(_four_azimuths(), [0.0], lambda h: (1.0, 0.0, 0.0),
                            lambda h: (500.0, 0.0, 0.0))
    assert not p.feasible and p.level == 0.0 and p.thrust_kN == {}


def test_tunnel_pair_yaw_capacity():
    # Tunnels at x = +50 and -50 m, 100 kN each both ways. Pure yaw:
    # fy2 = -fy1, Mz = 50 fy1 - 50 fy2 = 100 fy1 <= 10,000 kN m.
    tunnels = [Thruster("bow", 50.0, 0.0, 100.0, azimuth=False, direction_deg=90.0),
               Thruster("stern", -50.0, 0.0, 100.0, azimuth=False, direction_deg=90.0)]
    (yaw,) = capability_polar(tunnels, [0.0], lambda h: (0.0, 0.0, 1.0))
    assert yaw.level == pytest.approx(10_000.0, rel=1e-9)
    # Tunnels give no surge thrust: surge capability is zero.
    (surge,) = capability_polar(tunnels, [0.0], lambda h: (1.0, 0.0, 0.0))
    assert surge.level == pytest.approx(0.0, abs=1e-9)


def test_reverse_fraction_limits_the_reverse_direction():
    # Fixed main propeller at the centre line, 200 kN ahead, 50 % astern.
    prop = [Thruster("main", -40.0, 0.0, 200.0, azimuth=False, reverse_fraction=0.5)]
    ahead, astern = capability_polar(prop, [180.0, 0.0], lambda h: (math.cos(math.radians(h)), 0.0, 0.0))
    assert ahead.level == pytest.approx(200.0, rel=1e-9)   # load astern, thrust ahead
    assert astern.level == pytest.approx(100.0, rel=1e-9)  # load ahead, thrust astern


def test_forbidden_zone_by_sector_splitting():
    # Thrust direction -30..30 deg forbidden on both azimuths at (0, +10) and (0, -10).
    # A load toward -x needs thrust toward +x: best is 30 and -30 deg,
    # q = 2 x 100 cos 30 = 173.205; moments -10 x 86.6 + 10 x 86.6 = 0.
    pair = [Thruster(n, 0.0, y, 100.0, forbidden_zones_deg=((-30.0, 30.0),)) for n, y in (("P", 10.0), ("S", -10.0))]
    (p,) = capability_polar(pair, [180.0], _directional())
    assert p.level == pytest.approx(200.0 * math.cos(math.radians(30.0)), rel=1e-9)
    for fx, fy in p.thrust_kN.values():
        assert abs(math.degrees(math.atan2(fy, fx))) >= 30.0 - 1e-6
    # A single azimuth cannot balance it at all.
    (single,) = capability_polar(pair[:1], [180.0], _directional())
    assert single.level == pytest.approx(0.0, abs=1e-9)
    # Without the zone the pair gives 200.
    free = [Thruster(n, 0.0, y, 100.0) for n, y in (("P", 10.0), ("S", -10.0))]
    assert capability_polar(free, [180.0], _directional())[0].level == pytest.approx(200.0, rel=1e-9)


@pytest.mark.parametrize("zones, expected", [
    (((-30.0, 30.0),), [(30.0, 180.0), (180.0, 330.0)]),
    (((350.0, 10.0), (170.0, 190.0)), [(10.0, 170.0), (190.0, 350.0)]),
    (((90.0, 100.0),), [(100.0, 275.0), (275.0, 450.0)]),
])
def test_allowed_wedges(zones, expected):
    wedges = Thruster("A", 0.0, 0.0, 1.0, forbidden_zones_deg=zones).allowed_wedges()
    assert wedges == [pytest.approx(w) for w in expected]


def test_worst_case_failure_group():
    # Diagonal loss (T1, T4): T2 and T3 push in surge with opposite lever arms, q = 200.
    # Port loss (T1, T3): the load points along +x, so T2 (30, -10) and T4 (-30, -10)
    # each give Fx = -q/2. Mz = x Fy - y Fx: the surge thrust gives -10 q in total,
    # cancelled by sway Fy2 = +q/6, Fy4 = -q/6 (30 q/6 + 30 q/6 = 10 q, sum Fy = 0).
    # Each unit: (q/2)^2 + (q/6)^2 <= 100^2, q = 600 / sqrt(10) = 189.737 on the
    # disc, at least 189.737 cos(pi/72) on the polygon (no fixed load).
    thrusters = _four_azimuths()
    (diag,) = capability_polar([t for t in thrusters if t.name in ("T2", "T3")], [0.0], _directional())
    assert diag.level == pytest.approx(200.0, rel=1e-9)
    worst = worst_case_failure_polar(
        thrusters, {"diagonal": ["T1", "T4"], "port": ["T1", "T3"]}, [0.0], _directional())
    (point, group), = worst
    assert group == "port"
    disc = 600.0 / math.sqrt(10.0)
    assert disc * math.cos(math.pi / 72) - 1e-6 <= point.level <= disc + 1e-9
    q = point.level
    (fx2, fy2), (fx4, fy4) = point.thrust_kN["T2"], point.thrust_kN["T4"]
    assert fx2 == pytest.approx(-q / 2, abs=1e-6) and fx4 == pytest.approx(-q / 2, abs=1e-6)
    assert fy2 == pytest.approx(q / 6, abs=1e-6) and fy4 == pytest.approx(-q / 6, abs=1e-6)


@pytest.mark.parametrize("bad", [
    dict(max_thrust_kN=0.0),
    dict(reverse_fraction=1.5),
    dict(azimuth=False, forbidden_zones_deg=((0.0, 10.0),)),
    dict(forbidden_zones_deg=((10.0, 10.0),)),
    dict(x_m=float("nan")),
])
def test_invalid_thruster(bad):
    base = dict(name="A", x_m=0.0, y_m=0.0, max_thrust_kN=100.0)
    with pytest.raises(ValueError):
        Thruster(**{**base, **bad})


def test_invalid_calls():
    with pytest.raises(ValueError):
        capability_polar([], [0.0], _directional())
    with pytest.raises(ValueError):
        capability_polar(_four_azimuths(), [0.0], _directional(), n_sides=30)
    with pytest.raises(ValueError):
        worst_case_failure_polar(_four_azimuths(), {"x": ["T9"]}, [0.0], _directional())


# --- Second-reader repros (#3929 / #3832 review on PR #5786) -----------------

def _surge(value):
    return lambda h: (value, 0.0, 0.0)


@pytest.mark.parametrize("fixed_kN, feasible", [(99.0, True), (101.0, False)])
def test_zero_scaled_load_checks_the_fixed_load_first(fixed_kN, feasible):
    # One centred 100 kN azimuth, zero scaled load. 0 deg is a polygon vertex,
    # so 100 kN surge is held exactly. 99 kN: held, level unlimited.
    # 101 kN: not held, so not feasible and level 0 (was feasible, level inf).
    (p,) = capability_polar([Thruster("A", 0.0, 0.0, 100.0)], [0.0], _surge(0.0), _surge(fixed_kN))
    assert p.feasible is feasible
    if feasible:
        assert p.level == math.inf
        assert p.thrust_kN["A"][0] == pytest.approx(-fixed_kN, abs=1e-6)
    else:
        assert p.level == 0.0 and p.thrust_kN == {}


def test_zero_scaled_and_zero_fixed_load_is_unlimited():
    (p,) = capability_polar(_four_azimuths(), [0.0], _surge(0.0))
    assert p.feasible and p.level == math.inf


@pytest.mark.parametrize("order", [("lose50", "lose100"), ("lose100", "lose50")])
def test_infeasible_failure_governs_a_zero_headroom_tie(order):
    # Centred 100 and 50 kN units, 100 kN fixed surge, unit scaled surge.
    # Losing the 50: the 100 holds the fixed load exactly, level 0, feasible.
    # Losing the 100: the 50 cannot hold the fixed load, level 0, infeasible.
    # The infeasible case governs in either group order.
    thrusters = [Thruster("B100", 0.0, 0.0, 100.0), Thruster("B50", 0.0, 0.0, 50.0)]
    lost = {"lose50": ["B50"], "lose100": ["B100"]}
    groups = {name: lost[name] for name in order}
    (point, group), = worst_case_failure_polar(thrusters, groups, [0.0], _surge(1.0), _surge(100.0))
    assert group == "lose100"
    assert not point.feasible and point.level == 0.0


@pytest.mark.parametrize("scaled_kN, fixed_kN, feasible, level", [
    (-1.0, 101.0, False, 0.0),   # opposing: |101 - q| <= 100 holds only for q in [1, 201]
    (-1.0, 99.0, True, 199.0),   # opposing, held at zero: |99 - q| <= 100 for q in [0, 199]
    (1.0, 101.0, False, 0.0),    # same direction: 101 + q > 100 for every q >= 0
], ids=["opposing-not-held", "opposing-held", "same-direction"])
def test_fixed_load_must_be_held_at_zero_level(scaled_kN, fixed_kN, feasible, level):
    """Round 3 review: an opposing scaled load gave feasible=True, level 201."""
    (p,) = capability_polar([Thruster("A", 0.0, 0.0, 100.0)], [0.0], _surge(scaled_kN),
                            _surge(fixed_kN))
    assert p.feasible is feasible
    assert p.level == pytest.approx(level, abs=1e-6)
    if not feasible:
        assert p.thrust_kN == {}


def test_fixed_load_must_be_held_at_zero_level_across_sectors():
    # Forbidden 90-270 deg leaves forward thrust only (fx >= 0). A 50 kN fixed
    # surge needs fx = -50 at q = 0, which is forbidden; the opposing unit scaled
    # load needs fx = q - 50, held for q in [50, 150]. Not held at zero: infeasible.
    thruster = Thruster("A", 0.0, 0.0, 100.0, forbidden_zones_deg=((90.0, 270.0),))
    (p,) = capability_polar([thruster], [0.0], _surge(-1.0), _surge(50.0))
    assert not p.feasible and p.level == 0.0
    # Fixed load aft instead (fx = +50 at q = 0, allowed): held, q up to 50.
    (q,) = capability_polar([thruster], [0.0], _surge(1.0), _surge(-50.0))
    assert q.feasible and q.level == pytest.approx(50.0, abs=1e-6)


@pytest.mark.parametrize("scaled_kN, fixed, feasible, level", [
    (0.0, None, True, math.inf),          # both loads vanish: held at every level
    (1.0, None, True, 0.0),               # unit scaled surge, no fixed load: held at 0 only
    (0.0, _surge(10.0), False, 0.0),      # a fixed load with no thrust: not held
], ids=["no-load", "scaled-only", "fixed-load"])
def test_total_thruster_loss_evaluates_the_loads(scaled_kN, fixed, feasible, level):
    """Round 3 review: losing every unit always gave (False, 0)."""
    (point, group), = worst_case_failure_polar(
        [Thruster("A", 0.0, 0.0, 100.0)], {"all": ["A"]}, [0.0], _surge(scaled_kN), fixed)
    assert group == "all"
    assert point.feasible is feasible
    assert point.level == level
    assert point.thrust_kN == {}


def test_polygon_bound_with_a_fixed_load():
    # One centred 100 kN azimuth, load at 2.5 deg (mid-face), c = cos(pi/72).
    # Fixed 50 kN: disc q = 50; polygon q = 100 c - 50 = 49.9048, which is the
    # disc result with the limit scaled by c and is below c x 50 = 49.9524.
    c = math.cos(math.pi / 72)
    along = lambda k: (lambda h: (k * math.cos(math.radians(2.5)), k * math.sin(math.radians(2.5)), 0.0))
    (p,) = capability_polar([Thruster("A", 0.0, 0.0, 100.0)], [2.5], along(1.0), along(50.0))
    assert p.level == pytest.approx(100.0 * c - 50.0, abs=1e-6)
    assert p.level < c * 50.0
    # Fixed 99.95 kN: the disc holds it (q = 0.05), the polygon does not.
    (q,) = capability_polar([Thruster("A", 0.0, 0.0, 100.0)], [2.5], along(1.0), along(99.95))
    assert not q.feasible and q.level == 0.0


@pytest.mark.parametrize("k", [1.0, 1e-8, 1e8])
def test_level_is_invariant_to_the_unit_of_the_scaled_load(k):
    """#3929 r4: a forward-only propeller cannot oppose the 0.09 k sway load,
    so q = 0 at every load scale. Unscaled, HiGHS drops 9e-10 below its 1e-9
    matrix cutoff at k = 1e-8 and returned q = 1e10."""
    t = [Thruster("A", 0.0, 0.0, 100.0, azimuth=False)]
    p = capability_polar(t, [0.0], lambda h: (k, 0.09 * k, 0.0))[0]
    assert p.feasible
    assert p.level == 0.0


@pytest.mark.parametrize("k", [1.0, 1e-8, 1e8])
def test_level_rescales_with_the_unit_of_the_scaled_load(k):
    """One 100 kN azimuth against (-k, 0, 0) per unit level: q = 100 / k."""
    t = [Thruster("A", 0.0, 0.0, 100.0)]
    p = capability_polar(t, [0.0], lambda h: (-k, 0.0, 0.0))[0]
    assert p.level == pytest.approx(100.0 / k, rel=1e-9)


@pytest.mark.parametrize("k", [1e155, 1e-165])
def test_level_at_extreme_units_of_the_scaled_load(k):
    """#3929 r5: one 100 kN azimuth against (-k, 0, 0), vertex on +x, holds
    0 <= k q <= 100, so q = 100 / k (1e-153 and 1e167). Normalising by the
    Euclidean norm overflowed at 1e155 (k**2 = inf: True, inf) and underflowed
    at 1e-165 (norm 0: False, 0)."""
    t = [Thruster("A", 0.0, 0.0, 100.0)]
    p = capability_polar(t, [0.0], lambda h: (-k, 0.0, 0.0))[0]
    assert p.feasible
    assert p.level == pytest.approx(100.0 / k, rel=1e-9, abs=0.0)


def _shared_buffer_loads():
    """#3929/#3832 r6: both load callbacks write one caller buffer and return it."""
    from array import array

    buf = array("d", [0.0, 0.0, 0.0])

    def load(x):
        buf[0] = x
        return buf

    return load


def test_load_from_a_reused_buffer_is_copied_when_received():
    # One 100 kN azimuth. Fixed 101 kN surge with zero scaled load: 101 > 100,
    # not held (False, 0). Before the copy the scaled call overwrote the fixed
    # load with 0, giving (True, inf).
    load = _shared_buffer_loads()
    t = [Thruster("A", 0.0, 0.0, 100.0)]
    p = capability_polar(t, [0.0], lambda h: load(0.0), lambda h: load(101.0))[0]
    assert (p.feasible, p.level) == (False, 0.0)
    # Fixed 50, scaled 1 in the same direction: 50 + q <= 100, so q = 50
    # (the overwrite made the fixed load 1, giving 99).
    p = capability_polar(t, [0.0], lambda h: load(1.0), lambda h: load(50.0))[0]
    assert p.feasible
    assert p.level == pytest.approx(50.0, rel=1e-9)


def test_reused_buffer_with_every_thruster_lost():
    # No thrust survives: a 101 kN fixed load is not held (False, 0); it was (True, inf).
    load = _shared_buffer_loads()
    t = [Thruster("A", 0.0, 0.0, 100.0)]
    (p, group), = worst_case_failure_polar(t, {"all": ["A"]}, [0.0],
                                            lambda h: load(0.0), lambda h: load(101.0))
    assert group == "all"
    assert (p.feasible, p.level) == (False, 0.0)


def test_level_beyond_float_range_raises():
    """#3929 r6: (-1e-307, 0, 0) per level against 100 kN gives q = 100 / 1e-307
    = 1e309, above the largest float (1.797e308); it returned (True, inf), which
    is reserved for a zero scaled load."""
    t = [Thruster("A", 0.0, 0.0, 100.0)]
    with pytest.raises(OverflowError):
        capability_polar(t, [0.0], lambda h: (-1e-307, 0.0, 0.0))


def test_balance_check_rejects_a_nonfinite_residual():
    """#3929 r6: inf * 0 = nan and inf > inf is False, so a nonfinite residual
    passed the magnitude test. An infinite level on a unit surge load gives an
    infinite residual; the check now raises."""
    from digitalmodel.marine_ops.dp_capability import _check_balance

    t = [Thruster("A", 0.0, 0.0, 100.0)]
    with pytest.raises(RuntimeError, match="nonfinite"):
        _check_balance(t, {"A": (0.0, 0.0)}, np.zeros(3), np.array([1.0, 0.0, 0.0]), math.inf)
