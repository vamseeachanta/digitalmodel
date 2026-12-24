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
