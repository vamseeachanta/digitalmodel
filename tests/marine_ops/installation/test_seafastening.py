"""Seafastening support forces (#6734 step 1).

Expected values are worked by hand from static equilibrium (no standard
clause): N = m a_z; R_i = N/n + b u_i + c v_i with the 2x2 support inertia.
"""

from __future__ import annotations

import numpy as np
import pytest

from digitalmodel.marine_ops.installation.seafastening import support_forces

RECT = [(5.0, 3.0), (-5.0, 3.0), (-5.0, -3.0), (5.0, -3.0)]


def test_rectangle_hand_values():
    # m = 100 t, a = (2, 3, 10) m/s2, CoG 4 m above deck at the centroid.
    # N = 1.0e6, Fx = 2e5, Fy = 3e5; I_uu = 100, I_vv = 36, I_uv = 0.
    # b = 2e5*4/100 = 8000; c = 3e5*4/36 = 33333.3; a = 2.5e5.
    r = support_forces(100_000.0, (0.0, 0.0, 4.0), RECT, (2.0, 3.0, 10.0))
    np.testing.assert_allclose(r.reactions_n, [390_000.0, 310_000.0, 110_000.0, 190_000.0], rtol=1e-12)
    assert (r.horizontal_x_n, r.horizontal_y_n, r.vertical_n) == (2e5, 3e5, 1e6)
    assert r.sliding_demand_n == pytest.approx(np.hypot(2e5, 3e5))
    assert not r.has_uplift
    assert "equal vertical stiffness" in r.assumption


def test_uplift_hand_value():
    # a_y = 8: c = 8e5*4/36 = 88888.9; R(-5,-3) = 250000 - 40000 - 266666.7.
    r = support_forces(100_000.0, (0.0, 0.0, 4.0), RECT, (2.0, 8.0, 10.0))
    assert r.uplift_n[2] == pytest.approx(56_666.667, rel=1e-6)
    assert r.has_uplift and r.uplift_n[[0, 1, 3]].tolist() == [0.0, 0.0, 0.0]


def test_triangle_centroid_load_shares_equally():
    # Right triangle, CoG over its centroid (2, 2): I_uv != 0 but R = N/3 each.
    r = support_forces(30_000.0, (2.0, 2.0, 0.0), [(0, 0), (6, 0), (0, 6)], (0.0, 0.0, 9.80665))
    np.testing.assert_allclose(r.reactions_n, [98_066.5] * 3, rtol=1e-12)


def test_equilibrium_skewed_layout():
    xy = np.array([(0.0, 0.0), (7.0, 1.0), (8.0, 5.0), (1.0, 6.0), (3.0, 2.5)])
    cog, acc, m = np.array([3.5, 2.0, 6.0]), np.array([-1.5, 4.0, 11.2]), 250_000.0
    r = support_forces(m, cog, xy, acc)
    assert r.reactions_n.sum() == pytest.approx(m * acc[2], rel=1e-3)
    # Moments about the deck origin: sum R x = N x_g + F_x z_g, same for y.
    assert r.reactions_n @ xy[:, 0] == pytest.approx(m * (acc[2] * cog[0] + acc[0] * cog[2]), rel=1e-3)
    assert r.reactions_n @ xy[:, 1] == pytest.approx(m * (acc[2] * cog[1] + acc[1] * cog[2]), rel=1e-3)


def test_friction_only_when_stated():
    base = support_forces(1000.0, (0, 0, 1), RECT, (3.0, 4.0, 10.0))
    assert base.sliding_demand_n == pytest.approx(5000.0)
    assert support_forces(1000.0, (0, 0, 1), RECT, (3.0, 4.0, 10.0), 0.2).sliding_demand_n == pytest.approx(3000.0)
    assert support_forces(1000.0, (0, 0, 1), RECT, (3.0, 4.0, 10.0), 0.6).sliding_demand_n == 0.0


def test_numpy_integer_inputs():
    r = support_forces(np.int32(1000), np.array([0, 0, 1], dtype=np.int32),
                       np.array(RECT, dtype=np.int32), np.array([0, 0, 10], dtype=np.int64))
    np.testing.assert_allclose(r.reactions_n, [2500.0] * 4)


@pytest.mark.parametrize("mass", [np.nan, np.inf, 0.0, -1.0, True, np.bool_(True), None, "1000",
                                  1 + 0j, np.timedelta64(1, "s"), np.datetime64("2026-01-01")])
def test_bad_mass_refused(mass):
    with pytest.raises((TypeError, ValueError)):
        support_forces(mass, (0, 0, 1), RECT, (0, 0, 10))


@pytest.mark.parametrize("cog", [(0, 0, np.nan), (0, 0, -1.0), (0, 0), (0, True, 1), (0, None, 1),
                                 (0, 0, 1j), "0,0,1", np.ma.masked_array([0, 0, 1], mask=[0, 1, 0])])
def test_bad_cog_refused(cog):
    with pytest.raises((TypeError, ValueError)):
        support_forces(1000.0, cog, RECT, (0, 0, 10))


@pytest.mark.parametrize("acc", [(0, 0, np.nan), (0, 0), (False, 0, 10), (0, None, 10),
                                 np.array([0, 0, 10], dtype="timedelta64[s]")])
def test_bad_accelerations_refused(acc):
    with pytest.raises((TypeError, ValueError)):
        support_forces(1000.0, (0, 0, 1), RECT, acc)


@pytest.mark.parametrize("xy", [[(0, 0), (1, 1), (2, 2)], [(0, 0), (1, 0)], [(0,), (1,), (2,)],
                                [(0, 0), (1, 0), (0, np.nan)], [(0, 0), (1, 0), (0, None)]])
def test_bad_supports_refused(xy):
    # Collinear, too few, a missing column, NaN and None.
    with pytest.raises((TypeError, ValueError)):
        support_forces(1000.0, (0, 0, 1), xy, (0, 0, 10))


@pytest.mark.parametrize("mu", [np.nan, -0.1, True, None])
def test_bad_friction_refused(mu):
    with pytest.raises((TypeError, ValueError)):
        support_forces(1000.0, (0, 0, 1), RECT, (0, 0, 10), mu)


# Step 2: stopper load sharing. Stoppers (x, y, n_x, n_y), n the unit
# direction each pushes on the cargo; hand values from plan statics.
from digitalmodel.marine_ops.installation.seafastening import stopper_loads  # noqa: E402

STOPS = [(5, 2, -1, 0), (5, -2, -1, 0), (-5, 2, 1, 0), (-5, -2, 1, 0),
         (3, 3, 0, -1), (-3, 3, 0, -1), (3, -3, 0, 1), (-3, -3, 0, 1)]


def test_stoppers_facing_the_load_share_it_equally():
    # CoG at the centre, no yaw: the four stoppers facing away from the load
    # go slack; the two facing +x take 2e5/2, the two facing +y take 3e5/2.
    r = stopper_loads(2e5, 3e5, (0.0, 0.0), STOPS)
    np.testing.assert_allclose(r.loads_n, [1e5, 1e5, 0, 0, 1.5e5, 1.5e5, 0, 0], atol=1e-6)
    assert "compression only" in r.assumption


def test_statically_determinate_set_is_lever_rule():
    # F_x = 2e5 at y = 1 between stoppers at y = 2 and y = -2:
    # f_A = 2e5 * 3/4 = 1.5e5, f_B = 2e5 * 1/4 = 0.5e5; the y stopper carries 0.
    r = stopper_loads(2e5, 0.0, (0.0, 1.0), [(5, 2, -1, 0), (5, -2, -1, 0), (0, 3, 0, -1)])
    np.testing.assert_allclose(r.loads_n, [1.5e5, 0.5e5, 0.0], atol=1e-6)


def test_stopper_equilibrium_skewed_and_stiffness():
    s = np.array([(4, 1, -0.6, -0.8), (4, -2, -1, 0), (-3, 2, 0.8, -0.6), (-4, -1, 1, 0),
                  (1, 3, 0, -1), (-1, -3, 0, 1), (2, -3, 0, 1)], dtype=float)
    fx, fy, g = -1.2e5, 0.7e5, np.array([0.4, -0.3])
    r = stopper_loads(fx, fy, g, s, stiffness_n_m=[1e8, 2e8, 1e8, 3e8, 1e8, 1e8, 2e8])
    assert (r.loads_n >= 0).all()
    f = r.loads_n[:, None] * s[:, 2:]
    np.testing.assert_allclose(f.sum(axis=0), [-fx, -fy], atol=1e-3)
    m = np.cross(s[:, :2], f).sum()
    assert m == pytest.approx(-(g[0] * fy - g[1] * fx), abs=1e-3)


def test_stoppers_that_cannot_hold_the_load_refused():
    # Only the stopper at y = 3 resists y, and it pushes -y; a -y load is free.
    with pytest.raises(ValueError, match="cannot hold"):
        stopper_loads(0.0, -1e5, (0.0, 1.0), [(5, 2, -1, 0), (5, -2, -1, 0), (0, 3, 0, -1)])


def test_stopper_numpy_integer_inputs():
    r = stopper_loads(np.int32(200), np.int64(0), np.array([0, 0], dtype=np.int32),
                      np.array(STOPS, dtype=np.int32))
    np.testing.assert_allclose(r.loads_n[:2], [100.0, 100.0])


@pytest.mark.parametrize("bad", [
    {"horizontal_x_n": np.nan}, {"horizontal_y_n": True}, {"horizontal_x_n": None},
    {"horizontal_y_n": 1j}, {"horizontal_x_n": "1"}, {"horizontal_x_n": np.timedelta64(1, "s")},
    {"cog_xy_m": (0.0, np.nan)}, {"cog_xy_m": (0.0,)}, {"cog_xy_m": (0, None)},
    {"stoppers_m": [(5, 2, -1), (5, -2, -1)]}, {"stoppers_m": [(5, 2, 0, 0)] + STOPS},
    {"stoppers_m": [(5, 2, True, 0)] + STOPS}, {"stoppers_m": []},
    {"stiffness_n_m": [1.0] * 7}, {"stiffness_n_m": [0.0] + [1.0] * 7},
    {"stiffness_n_m": [np.nan] + [1.0] * 7},
    {"cog_xy_m": np.ma.masked_array([0, 0], mask=[0, 1])},
])
def test_bad_stopper_inputs_refused(bad):
    kw = {"horizontal_x_n": 1.0, "horizontal_y_n": 1.0, "cog_xy_m": (0, 0), "stoppers_m": STOPS}
    with pytest.raises((TypeError, ValueError)):
        stopper_loads(**{**kw, **bad})


# Step 3: lashing load sharing. Lashings (x_a, y_a, z_a, x_d, y_d, z_d) run
# from the cargo point a to the deck point d; hand values from plan statics,
# tension T_i along the unit vector e_i, vertical press -T_i e_z.
from digitalmodel.marine_ops.installation.seafastening import lashing_loads  # noqa: E402

LASH = [(5, 2, 3, 2, 2, 0), (5, -2, 3, 2, -2, 0), (-5, 2, 3, -2, 2, 0), (-5, -2, 3, -2, -2, 0),
        (2, 3, 3, 2, 0, 0), (-2, -3, 3, -2, 0, 0)]


def test_lashings_at_45_degrees_hand_values():
    # F_x = 2e5 at the centre: the two lashings pulling -x take 1e5 each in
    # plan, so T = 1e5 * sqrt(2) and each presses the cargo down by 1e5.
    r = lashing_loads(2e5, 0.0, (0.0, 0.0), LASH)
    t = 1e5 * np.sqrt(2.0)
    np.testing.assert_allclose(r.tensions_n, [t, t, 0, 0, 0, 0], atol=1e-6)
    np.testing.assert_allclose(r.vertical_down_n, [1e5, 1e5, 0, 0, 0, 0], atol=1e-6)
    assert r.total_vertical_down_n == pytest.approx(2e5)
    np.testing.assert_allclose(r.forces_on_cargo_n[0], [-1e5, 0.0, -1e5], atol=1e-6)
    assert "tension only" in r.assumption


def test_lashings_of_different_slope_statically_determinate():
    # F_x = -1e5 at the origin; A at y = 2 with e = (0.8, 0, -0.6), B at y = -2
    # with e = (0.6, 0, -0.8). Plan: 0.8 T_A + 0.6 T_B = 1e5 and moments
    # -1.6 T_A + 1.2 T_B = 0, so T_A = 62500, T_B = 83333.3; press
    # 0.6 * 62500 + 0.8 * 83333.3 = 104166.7.
    lash = [(-5, 2, 3, -1, 2, 0), (-5, -2, 4, -2, -2, 0)]
    r = lashing_loads(-1e5, 0.0, (0.0, 0.0), lash, stiffness_n_m=[3e7, 1e7])
    np.testing.assert_allclose(r.tensions_n, [62_500.0, 250_000.0 / 3.0], rtol=1e-9)
    assert r.total_vertical_down_n == pytest.approx(312_500.0 / 3.0, rel=1e-9)


def test_lashing_equilibrium_redundant_set():
    lash = np.array(LASH, dtype=float)
    fx, fy, g = 0.9e5, -1.3e5, np.array([0.5, -0.4])
    r = lashing_loads(fx, fy, g, lash, stiffness_n_m=[1e7, 2e7, 1e7, 3e7, 1e7, 2e7])
    assert (r.tensions_n >= 0).all()
    f = r.forces_on_cargo_n
    np.testing.assert_allclose(f[:, :2].sum(axis=0), [-fx, -fy], atol=1e-3)
    assert np.cross(lash[:, :2], f[:, :2]).sum() == pytest.approx(-(g[0] * fy - g[1] * fx), abs=1e-3)
    assert r.total_vertical_down_n == pytest.approx(-f[:, 2].sum())


def test_vertical_lashings_cannot_hold_horizontal_load():
    with pytest.raises(ValueError, match="cannot hold"):
        lashing_loads(1e5, 0.0, (0.0, 0.0), [(1, 1, 3, 1, 1, 0), (-1, -1, 3, -1, -1, 0)])


def test_lashing_numpy_integer_inputs():
    r = lashing_loads(np.int32(200), np.int64(0), np.array([0, 0], dtype=np.int32),
                      np.array(LASH, dtype=np.int32), np.ones(6, dtype=np.int32))
    np.testing.assert_allclose(r.tensions_n[:2], [100.0 * np.sqrt(2.0)] * 2)


@pytest.mark.parametrize("bad", [
    {"horizontal_x_n": np.nan}, {"horizontal_y_n": True}, {"horizontal_x_n": None},
    {"horizontal_y_n": 1j}, {"horizontal_x_n": "1"}, {"horizontal_x_n": np.datetime64("2026-01-01")},
    {"cog_xy_m": (0.0, np.nan)}, {"cog_xy_m": (0.0,)}, {"cog_xy_m": (0, None)},
    {"cog_xy_m": np.ma.masked_array([0, 0], mask=[0, 1])},
    {"lashings_m": [r[:5] for r in LASH]}, {"lashings_m": [(1, 1, 1, 1, 1, 1)] + LASH},
    {"lashings_m": [(5, 2, np.bool_(True), 2, 2, 0)] + LASH}, {"lashings_m": []},
    {"lashings_m": [(5, 2, 3, 2, 2, np.nan)] + LASH},
    {"stiffness_n_m": [1.0] * 5}, {"stiffness_n_m": [0.0] + [1.0] * 5},
    {"stiffness_n_m": [np.inf] + [1.0] * 5}, {"stiffness_n_m": [None] + [1.0] * 5},
])
def test_bad_lashing_inputs_refused(bad):
    kw = {"horizontal_x_n": 1.0, "horizontal_y_n": 1.0, "cog_xy_m": (0, 0), "lashings_m": LASH}
    with pytest.raises((TypeError, ValueError)):
        lashing_loads(**{**kw, **bad})
