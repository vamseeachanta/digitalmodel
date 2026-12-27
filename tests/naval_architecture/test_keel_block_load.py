"""Keel-block load distribution against hand-worked statics (#5868).

Comparator class: closed-form. Each expected value is worked by hand in the
comment beside it, not read back from the module.
"""

import datetime as dt
import math

import numpy as np
import pytest

from digitalmodel.naval_architecture.floating_dock_bending import G, dock_still_water_bending
from digitalmodel.naval_architecture.keel_block_load import keel_block_load, uniform_strips


def test_centred_reaction_is_uniform_and_matches_the_bending_screen():
    # 12000 t over 25..175 m (l = 150), LCG at the centre: q = 12000/150 = 80 t/m.
    r = keel_block_load(25.0, 175.0, 12000.0, 100.0)
    assert r.full_contact and r.eccentricity_m == 0.0
    assert (r.q_aft_t_per_m, r.q_fwd_t_per_m, r.peak_t_per_m) == (80.0, 80.0, 80.0)
    strips = uniform_strips(r, 1)
    assert strips == [(25.0, 175.0, 12000.0)]
    # Same load case as test_floating_dock_bending: P L/8 - P l/8 = 75000 t.m sag.
    dock = [(0.0, 200.0, 8000.0), (0.0, 200.0, 14440.0)]
    b = dock_still_water_bending(200.0, dock + strips)
    assert b.max_sagging_kn_m == pytest.approx(75000.0 * G, rel=1e-12)


def test_eccentric_reaction_in_middle_third_is_trapezoidal():
    # l = 150, P = 15000, e = 87.5 - 75 = 12.5: q = 100 (1 -/+ 6*12.5/150) = 50 and 150.
    # Check: area (50 + 150)/2 * 150 = 15000; moment 50*150^2/2 + 100*150^2/3
    # = 1312500, / 15000 = 87.5.
    r = keel_block_load(0.0, 150.0, 15000.0, 87.5)
    assert r.full_contact
    assert r.eccentricity_m == 12.5
    assert r.q_aft_t_per_m == pytest.approx(50.0, rel=1e-12)
    assert r.q_fwd_t_per_m == pytest.approx(150.0, rel=1e-12)
    assert r.q_at(75.0) == pytest.approx(100.0, rel=1e-12)
    assert r.q_at(-1.0) == 0.0 and r.q_at(151.0) == 0.0


def test_lcg_on_the_kern_edge_built_from_decimal_steps():
    # LCG = 1000 steps of 0.1 m (99.9999999999986), l/6 = 25: on the edge,
    # so q_aft = 0 and q_fwd = 2P/l = 2*9000/150 = 120.
    lcg = 0.0
    for _ in range(1000):
        lcg += 0.1
    assert lcg != 100.0
    r = keel_block_load(0.0, 150.0, 9000.0, lcg)
    assert r.full_contact
    assert r.q_aft_t_per_m == 0.0
    assert r.q_fwd_t_per_m == pytest.approx(120.0, rel=1e-12)
    assert (r.contact_aft_m, r.contact_fwd_m) == (0.0, 150.0)


@pytest.mark.parametrize("lcg, aft, fwd, q_aft, q_fwd", [
    # e = 45 > 25: a = 150 - 120 = 30, bearing 3a = 90 from 60, peak 2*9000/90 = 200.
    # Check: area 200*90/2 = 9000, centroid 60 + 2/3*90 = 120.
    (120.0, 60.0, 150.0, 0.0, 200.0),
    # Mirror: a = 30 from the aft end, bearing 0..90, peak at the aft end.
    (30.0, 0.0, 90.0, 200.0, 0.0),
])
def test_lcg_outside_middle_third_lifts_the_far_end(lcg, aft, fwd, q_aft, q_fwd):
    r = keel_block_load(0.0, 150.0, 9000.0, lcg)
    assert not r.full_contact
    assert (r.contact_aft_m, r.contact_fwd_m) == pytest.approx((aft, fwd), rel=1e-12)
    assert (r.q_aft_t_per_m, r.q_fwd_t_per_m) == pytest.approx((q_aft, q_fwd), rel=1e-12)
    assert r.peak_t_per_m == pytest.approx(200.0, rel=1e-12)


def test_strips_sum_to_p_and_lcg_bias_is_as_stated():
    # Trapezoid 50..150 t/m over 0..150, n = 10, h = 15, s = 100/150:
    # bias = s l h^2 / (12 P) = (2/3)(150)(225) / 180000 = 0.125 m aft of 87.5.
    r = keel_block_load(0.0, 150.0, 15000.0, 87.5)
    strips = uniform_strips(r, np.int32(10))
    assert len(strips) == 10
    assert strips[0][0] == 0.0 and strips[-1][1] == 150.0
    # First strip 0..15: (50 + 60)/2 * 15 = 825 t; last 135..150: (140 + 150)/2 * 15 = 2175 t.
    assert strips[0][2] == pytest.approx(825.0, rel=1e-12)
    assert strips[-1][2] == pytest.approx(2175.0, rel=1e-12)
    total = math.fsum(m for _, _, m in strips)
    assert total == pytest.approx(15000.0, rel=1e-12)
    lcg = math.fsum(m * (a + b) / 2.0 for a, b, m in strips) / total
    assert lcg == pytest.approx(87.375, rel=1e-12)


def test_numpy_scalars_are_accepted():
    r = keel_block_load(np.int32(0), np.float32(150.0), np.int64(15000), np.float64(87.5))
    assert r.q_fwd_t_per_m == pytest.approx(150.0, rel=1e-12)


BAD = [True, np.bool_(True), None, math.nan, math.inf, "100", 1 + 0j,
       dt.timedelta(1), dt.datetime(2026, 1, 1), np.ma.masked]


@pytest.mark.parametrize("bad", BAD)
@pytest.mark.parametrize("pos", range(4))
def test_each_input_refuses_non_real_values(bad, pos):
    args = [0.0, 150.0, 9000.0, 75.0]
    args[pos] = bad
    with pytest.raises((TypeError, ValueError)):
        keel_block_load(*args)


@pytest.mark.parametrize("args", [
    (150.0, 0.0, 9000.0, 75.0),   # ends reversed
    (0.0, 0.0, 9000.0, 0.0),      # zero length
    (0.0, 150.0, 0.0, 75.0),      # zero reaction
    (0.0, 150.0, 9000.0, 0.0),    # LCG on the aft end
    (0.0, 150.0, 9000.0, 150.0),  # LCG on the forward end
    (0.0, 150.0, 9000.0, 160.0),  # LCG off the blocks
])
def test_out_of_domain_is_refused(args):
    with pytest.raises(ValueError):
        keel_block_load(*args)


@pytest.mark.parametrize("n", [0, -1, 2.5, True, math.nan, None, "4"])
def test_strip_count_must_be_whole_and_positive(n):
    r = keel_block_load(0.0, 150.0, 9000.0, 75.0)
    with pytest.raises((TypeError, ValueError)):
        uniform_strips(r, n)


def test_strips_need_a_load():
    with pytest.raises(TypeError):
        uniform_strips([(0.0, 1.0, 1.0)], 2)
