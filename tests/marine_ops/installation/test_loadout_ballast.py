"""Loadout ballast compensation by stage (#6735 step 1).

Expected values are worked by hand from vertical force and longitudinal
moment equilibrium (no standard clause): with cargo W at x on the barge,
B_a + B_f = B0 - W and B_a x_a + B_f x_f = M0 - W x.
"""

from __future__ import annotations

import numpy as np
import pytest

from digitalmodel.marine_ops.installation.loadout_ballast import loadout_ballast

TANKS_X = (10.0, 90.0)
INITIAL = (2000.0, 2000.0)
CAPACITY = (3000.0, 3000.0)


def test_hand_values_three_stages():
    # B0 = 4000 t, M0 = 2000*10 + 2000*90 = 200000 t m.
    # Stage 1, W = 500 t at x = 95: sum 3500, moment 200000 - 47500 = 152500
    #   B_f = (152500 - 10*3500)/80 = 1468.75, B_a = 2031.25.
    # Stage 2, W = 1000 t at x = 70: sum 3000, moment 130000
    #   B_f = (130000 - 30000)/80 = 1250, B_a = 1750.
    # Stage 3, W = 1000 t at x = 50: sum 3000, moment 150000
    #   B_f = (150000 - 30000)/80 = 1500, B_a = 1500.
    r = loadout_ballast([500.0, 1000.0, 1000.0], [95.0, 70.0, 50.0], TANKS_X, INITIAL, CAPACITY)
    np.testing.assert_allclose(
        r.ballast_t, [[2031.25, 1468.75], [1750.0, 1250.0], [1500.0, 1500.0]], rtol=1e-12
    )
    np.testing.assert_allclose(
        r.transfer_t, [[31.25, -531.25], [-281.25, -218.75], [-250.0, 250.0]], rtol=1e-12
    )
    assert r.feasible.tolist() == [True, True, True] and r.all_feasible
    assert "constant displacement" in r.assumption


def test_equilibrium_held_at_every_stage():
    w, x = np.array([120.0, 800.0, 1500.0]), np.array([99.0, 75.0, 52.5])
    r = loadout_ballast(w, x, (5.0, 95.0), (2500.0, 2500.0), (4000.0, 4000.0))
    np.testing.assert_allclose(r.ballast_t.sum(axis=1) + w, 5000.0, rtol=1e-12)
    np.testing.assert_allclose(r.ballast_t @ np.array([5.0, 95.0]) + w * x, 250_000.0, rtol=1e-12)


def test_infeasible_stage_flagged():
    # W = 3000 t at x = 95: sum 1000, moment -85000 -> B_f = -1187.5 (tank empty).
    r = loadout_ballast([3000.0], [95.0], TANKS_X, INITIAL, CAPACITY)
    assert r.ballast_t[0, 1] == pytest.approx(-1187.5)
    assert not r.feasible[0] and not r.all_feasible


def test_over_capacity_flagged():
    # W = 400 at x = 0: sum 3600, moment 200000 -> B_f = (200000 - 36000)/80 = 2050,
    # B_a = 1550; with fore capacity 2040 the stage is infeasible.
    r = loadout_ballast([400.0], [0.0], TANKS_X, INITIAL, (3000.0, 2040.0))
    assert r.ballast_t[0].tolist() == pytest.approx([1550.0, 2050.0])
    assert not r.all_feasible


def test_numpy_integer_inputs():
    r = loadout_ballast(np.array([500], dtype=np.int32), np.array([50], dtype=np.int64),
                        np.array(TANKS_X, dtype=np.int32), np.array(INITIAL, dtype=np.int32),
                        np.array(CAPACITY, dtype=np.int32))
    np.testing.assert_allclose(r.ballast_t, [[1750.0, 1750.0]])


@pytest.mark.parametrize("mass", [[np.nan], [-1.0], [True], [None], [1j], "500",
                                  np.ma.masked_array([500.0], mask=[1]),
                                  np.array([1], dtype="timedelta64[s]"), [], [[500.0]]])
def test_bad_cargo_mass_refused(mass):
    with pytest.raises((TypeError, ValueError)):
        loadout_ballast(mass, [50.0], TANKS_X, INITIAL, CAPACITY)


@pytest.mark.parametrize("lcg", [[np.nan], [np.inf], [False], [None], [1j], [50.0, 60.0],
                                 np.array(["2026-01-01"], dtype="datetime64[D]")])
def test_bad_cargo_lcg_refused(lcg):
    with pytest.raises((TypeError, ValueError)):
        loadout_ballast([500.0], lcg, TANKS_X, INITIAL, CAPACITY)


@pytest.mark.parametrize("tanks", [(10.0,), (10.0, 10.0), (10.0, np.nan), (True, 90.0),
                                   (10.0, None), (10.0, 90.0, 50.0)])
def test_bad_tank_positions_refused(tanks):
    with pytest.raises((TypeError, ValueError)):
        loadout_ballast([500.0], [50.0], tanks, INITIAL, CAPACITY)


@pytest.mark.parametrize("initial, capacity", [((-1.0, 2000.0), CAPACITY), ((np.nan, 2000.0), CAPACITY),
                                               ((2000.0,), CAPACITY), (INITIAL, (3000.0, 1000.0)),
                                               (INITIAL, (3000.0, None)), ((False, 2000.0), CAPACITY)])
def test_bad_tank_contents_refused(initial, capacity):
    with pytest.raises((TypeError, ValueError)):
        loadout_ballast([500.0], [50.0], TANKS_X, initial, capacity)
