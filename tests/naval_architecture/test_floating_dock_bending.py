"""Floating-dock still-water bending against hand-worked beam statics (#5868).

Comparator class: closed-form. Each expected value is integrated by hand in
the comment beside it, not read back from the module.
"""

import math

import numpy as np
import pytest

from digitalmodel.naval_architecture.floating_dock_bending import (
    G,
    dock_still_water_bending,
    still_water_moment,
)


def test_ship_on_level_dock_sags_by_p_times_l_minus_l_over_8():
    # Uniform buoyancy W/L; ship block load P over the middle l = 150 m:
    # M_mid = P L / 8 - P l / 8 = 12000 * 50 / 8 = 75000 t.m sagging.
    loads = [(0.0, 200.0, 8000.0), (0.0, 200.0, 14440.0), (25.0, 175.0, 12000.0)]
    r = dock_still_water_bending(200.0, loads)
    assert r.max_sagging_kn_m == pytest.approx(75000.0 * G, rel=1e-12)
    assert r.x_sagging_m == pytest.approx(100.0)
    assert r.max_hogging_kn_m == pytest.approx(0.0, abs=1e-6)
    assert r.buoyancy_aft_t_per_m == pytest.approx(172.2)
    assert r.buoyancy_fwd_t_per_m == pytest.approx(172.2)


def test_end_ballast_hogs():
    # W = 20000 t, b = 100 t/m; end tanks net -90 t/m, middle +60 t/m.
    # M(100) = -90*40^2/2 + (-3600*60 + 60*60^2/2) = -180000 t.m (hogging).
    loads = [(0.0, 200.0, 8000.0), (0.0, 40.0, 6000.0), (160.0, 200.0, 6000.0)]
    r = dock_still_water_bending(200.0, loads)
    assert r.max_hogging_kn_m == pytest.approx(180000.0 * G, rel=1e-12)
    assert r.x_hogging_m == pytest.approx(100.0)
    assert r.max_sagging_kn_m == pytest.approx(0.0, abs=1e-6)


def test_trimmed_dock_peak_between_breakpoints():
    # L = 90, 900 t over 0..60: LCG = 30 = L/3, so b(x) = 20 - 2x/9 and b(L) = 0.
    # V = 5x - x^2/9 is zero at x = 45; M(45) = 5*45^2/2 - 45^3/27 = 1687.5 t.m sag.
    r = dock_still_water_bending(90.0, [(0.0, 60.0, 900.0)])
    assert r.lcg_m == pytest.approx(30.0)
    assert r.buoyancy_aft_t_per_m == pytest.approx(20.0)
    assert r.buoyancy_fwd_t_per_m == 0.0
    assert r.x_sagging_m == pytest.approx(45.0)
    assert r.max_sagging_kn_m == pytest.approx(1687.5 * G, rel=1e-12)
    # M(60) = 9000 - 8000 = 1000 t.m sag, read directly.
    assert still_water_moment(90.0, [(0.0, 60.0, 900.0)], 60.0) == pytest.approx(-1000.0 * G)
    # Shear and moment close to zero at the fwd end.
    assert still_water_moment(90.0, [(0.0, 60.0, 900.0)], 90.0) == pytest.approx(0.0, abs=1e-9)


def test_lcg_outside_middle_third_is_refused():
    with pytest.raises(ValueError, match="middle third"):
        dock_still_water_bending(100.0, [(0.0, 50.0, 1000.0)])


def test_edges_built_from_decimal_steps_count_as_on_the_edge():
    # 0.1 * 3 = 0.30000000000000004 ends a load on the dock's fwd end L = 0.3.
    r = dock_still_water_bending(0.3, [(0.0, 0.1 * 3, 3.0)])
    assert r.max_sagging_kn_m == pytest.approx(0.0, abs=1e-12)
    # LCG = L/3 from decimal inputs: 0.3 m dock, load over 0..0.2.
    r = dock_still_water_bending(0.3, [(0.0, 0.1 + 0.1, 1.0)])
    assert r.buoyancy_fwd_t_per_m == 0.0


def test_numpy_integer_inputs_match_floats():
    loads = [(np.int32(0), np.int32(200), np.int32(8000)), (np.int64(0), np.int64(40), 6000),
             (160, 200, np.float32(6000.0))]
    r = dock_still_water_bending(np.int32(200), loads)
    assert r.max_hogging_kn_m == pytest.approx(180000.0 * G, rel=1e-6)


@pytest.mark.parametrize("bad", [math.nan, math.inf, None, True, np.bool_(True), "200",
                                 1 + 0j, np.ma.masked, np.timedelta64(1, "s"), np.datetime64("2026-01-01")])
def test_every_input_refuses_non_real_values(bad):
    good = [0.0, 200.0, 1000.0]
    with pytest.raises((TypeError, ValueError)):
        dock_still_water_bending(bad, [tuple(good)])
    for i in range(3):
        load = list(good)
        load[i] = bad
        with pytest.raises((TypeError, ValueError)):
            dock_still_water_bending(200.0, [tuple(load)])
    with pytest.raises((TypeError, ValueError)):
        still_water_moment(200.0, [tuple(good)], bad)


@pytest.mark.parametrize("loads", [
    [],                               # no load
    [(0.0, 200.0, 0.0)],              # zero total mass
    [(50.0, 50.0, 10.0)],             # zero-length segment
    [(60.0, 50.0, 10.0)],             # reversed segment
    [(-1.0, 200.0, 10.0)],            # off the aft end
    [(0.0, 201.0, 10.0)],             # off the fwd end
    [(0.0, 200.0, -10.0)],            # negative mass
    [(0.0, 200.0)],                   # malformed triple
    "0,200,10",                       # text
])
def test_malformed_loads_are_refused(loads):
    with pytest.raises((TypeError, ValueError)):
        dock_still_water_bending(200.0, loads)


def test_moment_position_outside_dock_is_refused():
    with pytest.raises(ValueError):
        still_water_moment(200.0, [(0.0, 200.0, 10.0)], 200.5)
