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


# Follow-up to #6900: an active set that leaves a mechanism must not refuse a
# load the stoppers can hold. BOX has one stopper per face of a box.
BOX = [(6, 1, -1, 0), (-6, -1, 1, 0), (1, 3, 0, -1), (-1, -3, 0, 1)]


def test_box_load_held_by_three_stoppers():
    # Fx = 1e5 at CoG (-3, 0.5). Stoppers 0, 2, 3 carry (1e5, 2.5e4, 2.5e4):
    # Fx: -1e5 + 1e5 = 0; Fy: -2.5e4 + 2.5e4 = 0; Mz about the origin:
    # +1e5 (stopper 0) - 2.5e4 (stopper 2) - 2.5e4 (stopper 3) - 0.5 * 1e5
    # (load, x_g F_y - y_g F_x) = 0. det(g) of the three = 1, so it is unique.
    r = stopper_loads(1e5, 0.0, (-3.0, 0.5), BOX)
    np.testing.assert_allclose(r.loads_n, [1e5, 0.0, 2.5e4, 2.5e4], rtol=1e-9, atol=1e-6)


def test_box_lashing_mechanism_case_held():
    # The same plan problem with lashings: lashing i pulls the cargo along the
    # direction stopper i pushes, so the tensions equal the stopper loads.
    lash = [(x, y, 0.0, x + nx, y + ny, 0.0) for x, y, nx, ny in BOX]
    r = lashing_loads(1e5, 0.0, (-3.0, 0.5), lash)
    np.testing.assert_allclose(r.tensions_n, [1e5, 0.0, 2.5e4, 2.5e4], rtol=1e-9, atol=1e-6)


def _plan_g(stops):
    s = np.asarray(stops, dtype=float)
    n = s[:, 2:] / np.hypot(s[:, 2], s[:, 3])[:, None]
    return np.column_stack([n, s[:, 0] * n[:, 1] - s[:, 1] * n[:, 0]])


def _holdable(g, p):
    # Farkas feasibility of G^T f = -P, f >= 0 by linear programming. (scipy
    # 1.15 nnls reported a zero residual for an infeasible case, so it is not
    # used as the oracle here.)
    from scipy.optimize import linprog
    lp = linprog(np.zeros(len(g)), A_eq=g.T, b_eq=-p, bounds=[(0, None)] * len(g))
    return lp.status == 0 and np.abs(lp.x @ g + p).max() <= 1e-6 * max(np.abs(p).max(), 1.0)


def _kkt_reference(g, k, p):
    """Brute force: a set S whose equality QP gives f_S >= 0 and dual-feasible rest."""
    from itertools import combinations

    from scipy.optimize import linprog
    n = len(g)
    for size in range(n + 1):
        for subset in combinations(range(n), size):
            s = list(subset)
            gs, ks = g[s], k[s]
            kmat = (ks[:, None] * gs).T @ gs
            mu = np.linalg.lstsq(kmat, -p, rcond=None)[0]
            # Backward-error test: scale by the terms of K mu as well as P, so an
            # ill-conditioned set (cond ~ 5e6) is not refused for rounding (#6955).
            scale = max(np.abs(p).max(), np.abs(kmat).max() * np.abs(mu).max(), 1.0)
            if np.abs(kmat @ mu + p).max() > 1e-9 * scale:
                continue
            f_s = ks * (gs @ mu)
            if (f_s < -1e-9 * max(np.abs(p).max(), 1.0)).any():
                continue
            rest = [i for i in range(n) if i not in subset]
            if rest:
                # mu + N z must keep g_i . mu <= 0 off the set (N: null space of g_S).
                null = np.linalg.svd(gs, full_matrices=True)[2][np.linalg.matrix_rank(gs) if s else 0:].T \
                    if s else np.eye(3)
                a_ub, b_ub = g[rest] @ null, -(g[rest] @ mu)
                if null.shape[1] == 0:
                    if (b_ub < -1e-9 * max(np.abs(p).max(), 1.0)).any():
                        continue
                elif linprog(np.zeros(null.shape[1]), A_ub=a_ub, b_ub=b_ub + 1e-12,
                             bounds=[(None, None)] * null.shape[1]).status != 0:
                    continue
            f = np.zeros(n)
            f[s] = np.maximum(f_s, 0.0)
            return f
    return None


def test_box_sweep_every_holdable_load_is_held():
    # 36 load directions x 81 CoG points over the box. A returned share must
    # be compressive and in equilibrium; a refusal must be truly infeasible.
    g = _plan_g(BOX)
    refused_but_holdable, held = 0, 0
    for ang in np.radians(np.arange(0, 360, 10)):
        fx, fy = 1e5 * np.cos(ang), 1e5 * np.sin(ang)
        for xg in np.linspace(-6, 6, 9):
            for yg in np.linspace(-3, 3, 9):
                p = np.array([fx, fy, xg * fy - yg * fx])
                try:
                    f = stopper_loads(fx, fy, (xg, yg), BOX).loads_n
                except ValueError as exc:
                    assert "cannot hold" in str(exc)
                    refused_but_holdable += _holdable(g, p)
                    continue
                held += 1
                assert (f >= 0).all()
                np.testing.assert_allclose(f @ g, -p, atol=1e-3)
    assert refused_but_holdable == 0
    assert held > 1000


def test_random_layouts_match_kkt_reference():
    rng = np.random.default_rng(6900)
    checked = 0
    for _ in range(400):
        n = int(rng.integers(1, 8))
        xy = rng.uniform(-5, 5, (n, 2))
        ang = rng.uniform(0, 2 * np.pi, n)
        stops = np.column_stack([xy, np.cos(ang), np.sin(ang)])
        k = rng.choice([1.0, 2.0, 5.0], n)
        fx, fy = rng.uniform(-1e5, 1e5, 2)
        cog = rng.uniform(-3, 3, 2)
        g = _plan_g(stops)
        p = np.array([fx, fy, cog[0] * fy - cog[1] * fx])
        ref = _kkt_reference(g, k, p)
        assert (ref is not None) == _holdable(g, p)
        if ref is None:
            with pytest.raises(ValueError, match="cannot hold"):
                stopper_loads(fx, fy, cog, stops, k)
            continue
        checked += 1
        np.testing.assert_allclose(stopper_loads(fx, fy, cog, stops, k).loads_n, ref,
                                   rtol=1e-6, atol=1e-6 * max(abs(fx), abs(fy), 1.0))
    assert checked > 100


def test_kkt_reference_is_stable_to_rounding():
    # Layout 46 of the random sweep: its KKT set {1, 4, 5} has cond(K) ~ 5e6 and
    # a lstsq residual ~ 5e-10 |P|. A 1e-15 relative change to G (rounding, as on
    # another BLAS) must not turn a holdable load into "no reference" (#6955).
    stops = np.array([
        [-2.433336445428824, -2.245674024363665, 0.9810339597665493, -0.19383593522555242],
        [-4.733816426827479, 2.983619419804622, 0.7631430771002776, 0.6462295597339383],
        [-3.5018108524886538, -1.5040445301030858, 0.894729324076296, -0.44660881836118554],
        [4.536986969696017, 2.5852395693054238, 0.5668079723080766, 0.8238499393263355],
        [-1.5742279302066753, 2.294148674420607, -0.43585548597200224, 0.9000166639280129],
        [-4.070459199690553, 2.74768746626836, -0.5803928191012352, -0.8143366475455472],
        [-4.945628821014026, -1.4872909335528437, -0.11059931475379317, -0.9938650771488006]])
    k = np.array([1.0, 1.0, 5.0, 1.0, 2.0, 5.0, 5.0])
    fx, fy, cog = 43155.260047053715, -11265.120739794394, (-1.233649753796959, -0.8242266780513834)
    g = _plan_g(stops)
    p = np.array([fx, fy, cog[0] * fy - cog[1] * fx])
    assert _holdable(g, p)
    want = stopper_loads(fx, fy, cog, stops, k).loads_n
    for seed in range(200):
        gp = g * (1 + 1e-15 * np.random.default_rng(seed).standard_normal(g.shape))
        ref = _kkt_reference(gp, k, p)
        assert ref is not None, seed
        np.testing.assert_allclose(ref, want, rtol=1e-6, atol=1e-6 * max(abs(fx), abs(fy)))


def test_box_numpy_integer_and_extreme_loads():
    # NumPy integer types, Fx = 100 at CoG (-3, 0): the load has no moment, so
    # f0 = 100, f2 = f3 and Mz: 100 * 1 - f2 - f3 = 0 gives f2 = f3 = 50.
    r = stopper_loads(np.int16(100), np.uint8(0), np.array([-3, 0], dtype=np.int64),
                      np.array(BOX, dtype=np.int8))
    np.testing.assert_allclose(r.loads_n, [100.0, 0.0, 50.0, 50.0], atol=1e-9)
    # Zero load carries nothing; 1e300 N does not overflow: (1e300, 1e300) at
    # the centre splits as 1e300 / 2 = 5e299 on each facing stopper.
    assert stopper_loads(0.0, 0.0, (0, 0), STOPS).loads_n.tolist() == [0.0] * 8
    big = stopper_loads(1e300, 1e300, (0, 0), STOPS).loads_n
    np.testing.assert_allclose(big, [5e299, 5e299, 0, 0, 5e299, 5e299, 0, 0], rtol=1e-9)


@pytest.mark.parametrize(("bad", "message"), [
    ({"stoppers_m": [(*row[:3], np.nan) for row in BOX]}, "must be finite"),  # column all NaN
    ({"stoppers_m": [row[:3] for row in BOX]}, "shape"),  # the column absent
    ({"cog_xy_m": (np.nan, np.nan)}, "must be finite"), ({"horizontal_y_n": np.inf}, "must be finite"),
])
def test_box_missing_values_refused(bad, message):
    kw = {"horizontal_x_n": 1e5, "horizontal_y_n": 0.0, "cog_xy_m": (-3.0, 0.5), "stoppers_m": BOX}
    with pytest.raises(ValueError, match=message):
        stopper_loads(**{**kw, **bad})


# --- Capacity checks by value (#6734 step 4) --------------------------------
# Expected values are worked by hand: u_i = D_i / C_i, margin_i = C_i - D_i.
# The criterion text is the caller's (code, clause, edition); none is assumed.

from digitalmodel.marine_ops.installation.seafastening import capacity_check  # noqa: E402

CRIT = "deck allowable stated by the user, edition A"


def test_capacity_check_hand_values_from_support_reactions():
    # Rectangle reactions of test_rectangle_hand_values against 300 kN each:
    # u = 390/300 = 1.3, 310/300, 110/300, 190/300; support 0 governs and fails.
    r = support_forces(100_000.0, (0.0, 0.0, 4.0), RECT, (2.0, 3.0, 10.0))
    c = capacity_check(np.maximum(r.reactions_n, 0.0), 300_000.0, CRIT)
    np.testing.assert_allclose(c.utilisation, [1.3, 310 / 300, 110 / 300, 190 / 300], rtol=1e-12)
    np.testing.assert_allclose(c.margin_n, [-90_000.0, -10_000.0, 190_000.0, 110_000.0], rtol=1e-12)
    assert (c.governing_index, c.max_utilisation, c.passes) == (0, pytest.approx(1.3), False)
    assert c.criterion == CRIT


def test_capacity_check_per_element_capacity_and_limit():
    # 50/100 = 0.5, 80/80 = 1.0 (at the limit passes), 0/10 = 0.
    c = capacity_check([50.0, 80.0, 0.0], [100.0, 80.0, 10.0], CRIT)
    assert c.utilisation.tolist() == [0.5, 1.0, 0.0]
    assert (c.governing_index, c.passes) == (1, True)
    assert not capacity_check([50.0, 80.000001], [100.0, 80.0], CRIT).passes


def test_capacity_check_numpy_integer_types():
    c = capacity_check(np.array([30, 60], dtype=np.int32), np.int64(120), "  rule X  ")
    assert c.utilisation.tolist() == [0.25, 0.5]
    assert c.criterion == "rule X"


@pytest.mark.parametrize(("demand", "capacity", "criterion", "message"), [
    ([1.0, np.nan], 10.0, CRIT, "finite"),
    ([np.nan, np.nan], 10.0, CRIT, "finite"),  # demand column fully missing
    ([1.0, None], 10.0, CRIT, ""),
    ([1.0, -1.0], 10.0, CRIT, "non-negative"),
    ([1.0, True], 10.0, CRIT, ""),
    (np.ma.array([1.0, 2.0], mask=[0, 1]), 10.0, CRIT, ""),
    ([1.0 + 1j], 10.0, CRIT, ""),
    ([np.timedelta64(1, "s")], 10.0, CRIT, ""),
    ([[1.0, 2.0]], 10.0, CRIT, "shape"),
    ([], 10.0, CRIT, "shape"),
    ([1.0, 2.0], 0.0, CRIT, "> 0"),
    ([1.0, 2.0], [1.0, 2.0, 3.0], CRIT, "shape"),
    ([1.0, 2.0], np.nan, CRIT, "finite"),
    ([1.0, 2.0], np.bool_(True), CRIT, ""),
    ([1.0, 2.0], np.datetime64("2026-01-01"), CRIT, ""),
    ([1.0], 10.0, "", "criterion"),
    ([1.0], 10.0, "   ", "criterion"),
    ([1.0], 10.0, b"DNV", "criterion"),
    ([1.0], 10.0, None, "criterion"),
    ([1.0], 10.0, "rule\nX", "criterion"),
])
def test_capacity_check_refuses_bad_inputs(demand, capacity, criterion, message):
    with pytest.raises((ValueError, TypeError), match=message):
        capacity_check(demand, capacity, criterion)


# Step 5: stoppers and lashings together. One plan move d of the rigid cargo
# compresses stoppers by -g.d and stretches lashings by -g.d; each element
# takes k times its own shortening, so the stiffness ratio sets the share.
from digitalmodel.marine_ops.installation.seafastening import restraint_loads  # noqa: E402


def test_stopper_and_lashing_share_by_stiffness_hand_values():
    # F_x = 2e5 at the origin; stopper g = (-1, 0, 0), k = 2e8; 45 degree
    # lashing e = (-1, 0, -1)/sqrt(2), k = 1e8. Move dx: stopper 2e8 dx,
    # lashing T = 1e8 dx/sqrt(2) with plan part 0.5e8 dx; 2.5e8 dx = 2e5.
    # Stopper 1.6e5, lashing plan 0.4e5, T = 0.4e5 * sqrt(2), press 0.4e5.
    r = restraint_loads(2e5, 0.0, (0.0, 0.0), [(5, 0, -1, 0)], [(5, 0, 3, 2, 0, 0)], [2e8], [1e8])
    np.testing.assert_allclose(r.stopper_loads_n, [1.6e5], rtol=1e-9)
    np.testing.assert_allclose(r.lashing_tensions_n, [0.4e5 * np.sqrt(2.0)], rtol=1e-9)
    np.testing.assert_allclose(r.lashing_vertical_down_n, [0.4e5], rtol=1e-9)
    np.testing.assert_allclose(r.lashing_forces_on_cargo_n[0], [-0.4e5, 0.0, -0.4e5], rtol=1e-9, atol=1e-6)
    assert "compression only" in r.assumption and "tension only" in r.assumption


def test_lashing_holds_the_load_stoppers_alone_cannot():
    # The stoppers leave -y free (test_stoppers_that_cannot_hold_the_load_refused);
    # a lashing pulling +y at (0, -3) takes the whole F_y = -1e5 (lever rule:
    # it acts on the line x = 0 through the CoG, so the stoppers carry nothing).
    stops = [(5, 2, -1, 0), (5, -2, -1, 0), (0, 3, 0, -1)]
    lash = [(0, -3, 4, 0, 0, 0)]  # e = (0, 0.6, -0.8)
    r = restraint_loads(0.0, -1e5, (0.0, 1.0), stops, lash, [1e8] * 3, [1e7])
    np.testing.assert_allclose(r.stopper_loads_n, [0.0, 0.0, 0.0], atol=1e-6)
    np.testing.assert_allclose(r.lashing_tensions_n, [1e5 / 0.6], rtol=1e-9)
    assert r.total_lashing_vertical_down_n == pytest.approx(0.8e5 / 0.6, rel=1e-9)


def test_restraint_equilibrium_redundant_mix():
    s, lash = np.array(STOPS, dtype=float), np.array(LASH, dtype=float)
    fx, fy, g = -1.1e5, 1.6e5, np.array([0.3, -0.7])
    r = restraint_loads(fx, fy, g, s, lash, np.full(8, 2e8), [1e7, 2e7, 1e7, 3e7, 1e7, 2e7])
    assert (r.stopper_loads_n >= 0).all() and (r.lashing_tensions_n >= 0).all()
    assert r.lashing_tensions_n.max() > 0 and r.stopper_loads_n.max() > 0
    f = np.vstack([r.stopper_loads_n[:, None] * s[:, 2:], r.lashing_forces_on_cargo_n[:, :2]])
    pts = np.vstack([s[:, :2], lash[:, :2]])
    np.testing.assert_allclose(f.sum(axis=0), [-fx, -fy], atol=1e-3)
    assert np.cross(pts, f).sum() == pytest.approx(-(g[0] * fy - g[1] * fx), abs=1e-3)


def test_restraint_numpy_integer_inputs():
    r = restraint_loads(np.int32(300), np.int64(0), np.array([0, 0], dtype=np.int32),
                        np.array([(5, 0, -1, 0)], dtype=np.int32), np.array([(5, 0, 3, 2, 0, 0)], dtype=np.int32),
                        np.array([2], dtype=np.int32), np.array([2], dtype=np.int64))
    np.testing.assert_allclose(r.stopper_loads_n, [200.0])


def test_restraint_that_cannot_hold_the_load_refused():
    with pytest.raises(ValueError, match="stoppers and lashings cannot hold"):
        restraint_loads(0.0, 1e5, (0.0, 0.0), [(5, 0, -1, 0)], [(5, 0, 3, 2, 0, 0)], [1.0], [1.0])


@pytest.mark.parametrize("bad", [
    {"horizontal_x_n": np.nan}, {"horizontal_y_n": np.bool_(True)}, {"horizontal_x_n": None},
    {"horizontal_y_n": 1j}, {"horizontal_x_n": "1"}, {"horizontal_x_n": np.timedelta64(1, "s")},
    {"horizontal_x_n": np.datetime64("2026-01-01")},
    {"cog_xy_m": (0.0, np.nan)}, {"cog_xy_m": (0.0,)}, {"cog_xy_m": np.ma.masked_array([0, 0], mask=[0, 1])},
    {"stoppers_m": []}, {"stoppers_m": [(5, 0, 0, 0)]}, {"stoppers_m": [(5, 0, True, 0)]},
    {"lashings_m": []}, {"lashings_m": [(1, 1, 1, 1, 1, 1)]}, {"lashings_m": [(5, 0, 3, 2, 0, None)]},
    {"stopper_stiffness_n_m": None}, {"lashing_stiffness_n_m": None},
    {"stopper_stiffness_n_m": [1.0, 1.0]}, {"lashing_stiffness_n_m": [0.0]},
    {"lashing_stiffness_n_m": [np.nan]}, {"stopper_stiffness_n_m": [True]},
])
def test_bad_restraint_inputs_refused(bad):
    kw = {"horizontal_x_n": 1.0, "horizontal_y_n": 0.0, "cog_xy_m": (0, 0), "stoppers_m": [(5, 0, -1, 0)],
          "lashings_m": [(5, 0, 3, 2, 0, 0)], "stopper_stiffness_n_m": [1.0], "lashing_stiffness_n_m": [1.0]}
    with pytest.raises((TypeError, ValueError)):
        restraint_loads(**{**kw, **bad})
