"""Cargo share on the barge at each skid position (#6735 step 3).

Expected values are worked by hand from statics (no standard clause): a
cargo of 1000 t, 20 m long, bearing uniformly (50 t/m) on the skid track,
skidded over the barge stern (quay edge at barge x = 0) towards the bow.
"""

from __future__ import annotations

import numpy as np
import pytest

from digitalmodel.marine_ops.installation.loadout_ballast import loadout_ballast
from digitalmodel.marine_ops.installation.loadout_girder import loadout_girder
from digitalmodel.marine_ops.installation.loadout_stages import loadout_stages


def test_partial_and_full_stages_hand_values():
    # Front at 5 m: [0, 5] on the barge, 5/20 * 1000 = 250 t at 2.5 m.
    # Front at 10 m: [0, 10], 500 t at 5 m. Front at 30 m: all aboard,
    # [10, 30], 1000 t at 20 m.
    s = loadout_stages(1000.0, 20.0, [5.0, 10.0, 30.0])
    np.testing.assert_allclose(s.cargo_mass_t, [250.0, 500.0, 1000.0], rtol=1e-12)
    np.testing.assert_allclose(s.cargo_lcg_m, [2.5, 5.0, 20.0], rtol=1e-12)
    np.testing.assert_allclose(s.footprint_m, [5.0, 10.0, 20.0], rtol=1e-12)
    np.testing.assert_allclose(s.quay_mass_t, [750.0, 500.0, 0.0], atol=1e-9)
    assert "uniform" in s.assumption


def test_quay_edge_offset():
    # Edge at 2 m, front at 12 m: [2, 12] on the barge, 500 t at 7 m.
    s = loadout_stages(1000.0, 20.0, [12.0], edge_m=2.0)
    assert s.cargo_mass_t[0] == pytest.approx(500.0)
    assert s.cargo_lcg_m[0] == pytest.approx(7.0)


def test_numpy_integer_inputs():
    s = loadout_stages(np.int32(1000), np.int64(20), np.array([10, 30], dtype=np.int32),
                       edge_m=np.int32(0))
    np.testing.assert_allclose(s.cargo_mass_t, [500.0, 1000.0])


def test_chain_ballast_then_girder():
    # Barge of step 2 tests: L = 100 m, lightship 1000 t, tanks at 10/90 m,
    # 20 m long, 2000 t each before loadout. Cargo front at 10 m: 500 t at
    # 5 m. Ballast: total 3500, moment 2000*100 - 500*5 = 197500, so fore
    # = (197500 - 10*3500) / 80 = 2031.25, aft 1468.75. Loads on [0, 10]:
    # lightship 10 + ballast 73.4375 + cargo 50 = 133.4375 t/m, on [10, 20]
    # 83.4375; buoyancy 50 t/m. Shear at 20 m = 834.375 + 334.375 = 1168.75,
    # then falls 40 t/m on [20, 80] to zero at 49.21875 m.
    # M = 0.5*83.4375*100 + 834.375*10 + 0.5*33.4375*100 + 0.5*1168.75*29.21875
    #   = 4171.875 + 8343.75 + 1671.875 + 17074.70703125 = 31262.20703125 t m.
    # Check from the bow: fore net 61.5625 t/m on [80, 100], shear 1231.25 at
    # 80, M = 0.5*61.5625*400 + 0.5*1231.25*30.78125 = 31262.20703125 t m.
    s = loadout_stages(1000.0, 20.0, [10.0])
    b = loadout_ballast(s.cargo_mass_t, s.cargo_lcg_m, (10.0, 90.0), (2000.0, 2000.0),
                        (3000.0, 3000.0))
    np.testing.assert_allclose(b.ballast_t, [[1468.75, 2031.25]], rtol=1e-12)
    g = loadout_girder(100.0, 1000.0, (10.0, 90.0), (20.0, 20.0), b.ballast_t,
                       s.cargo_mass_t, s.cargo_lcg_m, s.footprint_m)
    assert g.max_hogging_t_m[0] == pytest.approx(31262.20703125, rel=1e-12)


def test_girder_per_stage_footprint_length_checked():
    with pytest.raises(ValueError, match="cargo_length_m"):
        loadout_girder(100.0, 1000.0, (10.0, 90.0), (20.0, 20.0), [[2000.0, 2000.0]],
                       [0.0], [50.0], [20.0, 20.0])


def test_front_not_past_edge_refused():
    with pytest.raises(ValueError, match="edge"):
        loadout_stages(1000.0, 20.0, [5.0, 0.0])


@pytest.mark.parametrize("kw", [
    {"cargo_mass_t": np.nan}, {"cargo_mass_t": -1.0}, {"cargo_mass_t": True},
    {"cargo_mass_t": None}, {"cargo_mass_t": 1j}, {"cargo_mass_t": "1000"},
    {"cargo_length_m": 0.0}, {"cargo_length_m": np.inf}, {"cargo_length_m": np.bool_(True)},
    {"front_m": [np.nan]}, {"front_m": []}, {"front_m": [[5.0]]}, {"front_m": [None]},
    {"front_m": [True]}, {"front_m": [1j]}, {"front_m": ["5"]},
    {"front_m": np.ma.masked_array([5.0, 10.0], mask=[0, 1])},
    {"front_m": np.array([1], dtype="timedelta64[s]")},
    {"front_m": np.array(["2026-01-01"], dtype="datetime64[D]")},
    {"edge_m": np.nan}, {"edge_m": False}, {"edge_m": np.timedelta64(1, "s")},
])
def test_bad_inputs_refused(kw):
    args = dict(cargo_mass_t=1000.0, cargo_length_m=20.0, front_m=[10.0], edge_m=0.0)
    args.update(kw)
    with pytest.raises((TypeError, ValueError)):
        loadout_stages(**args)


# Follow-up to #6935 (after-merge read).


def test_front_flush_with_bow_on_odd_hull_feeds_girder():
    # Hull 120.3 m, cargo 1000 t, 30.86 m, front at the bow end (120.3 m):
    # all aboard on [89.44, 120.3], centre 104.87 m. lcg + L/2 rounds to
    # 120.30000000000001, 1 ulp past the hull, which main refused.
    # Ballast (tanks at 12.03 and 108.27 m, 24.06 m long, 4500 t each):
    # total 9000 - 1000 = 8000 t; moment 4500 * 120.3 - 1000 * 104.87
    # = 541350 - 104870 = 436480 t m; fore = (436480 - 12.03 * 8000) / 96.24
    # = 340240 / 96.24 = 3535.3283... and aft = 4464.6716... t.
    s = loadout_stages(1000.0, 30.86, [120.3])
    assert s.cargo_lcg_m[0] + s.footprint_m[0] / 2 > 120.3  # the rounding case
    b = loadout_ballast(s.cargo_mass_t, s.cargo_lcg_m, (12.03, 108.27), (4500.0, 4500.0),
                        (6000.0, 6000.0))
    assert b.ballast_t[0, 1] == pytest.approx(340240.0 / 96.24, rel=1e-12)
    g = loadout_girder(120.3, 1000.0, (12.03, 108.27), (24.06, 24.06), b.ballast_t,
                       s.cargo_mass_t, s.cargo_lcg_m, s.footprint_m)
    assert g.strips[0][-1].x_end_m == 120.3


def test_fully_aboard_share_is_exact():
    # Front 10.1 m, cargo 0.3 m long: all aboard, so the barge carries the
    # whole 1000 t and the quay exactly 0 (main gave -2.27e-12 t).
    s = loadout_stages(1000.0, 0.3, [10.1])
    assert s.footprint_m[0] == 0.3
    assert s.cargo_mass_t[0] == 1000.0
    assert s.quay_mass_t[0] == 0.0


def test_fully_aboard_quay_never_negative_random():
    rng = np.random.default_rng(6935)
    length = rng.uniform(0.1, 50.0, 2000)
    front = length + rng.uniform(0.0, 100.0, 2000)
    for L, f in zip(length, front):
        s = loadout_stages(1000.0, L, [f])
        assert s.quay_mass_t[0] >= 0.0
        assert s.cargo_mass_t[0] <= 1000.0


def test_negative_quay_edge_refused():
    # The quay edge is on the barge (x >= 0); edge -5 m would put cargo aft
    # of the stern. Main accepted it (750 t over [-5, 10]).
    with pytest.raises(ValueError, match="edge_m"):
        loadout_stages(1000.0, 20.0, [10.0], edge_m=-5.0)


def test_huge_mass_does_not_overflow():
    # 1e308 t over half the cargo length: 5e307 t, not inf.
    with np.errstate(over="raise"):
        s = loadout_stages(1e308, 20.0, [10.0])
    assert s.cargo_mass_t[0] == 5e307


def test_numpy_integer_front_flush_with_bow():
    s = loadout_stages(np.int64(1000), np.int32(20), np.array([100], dtype=np.int64))
    assert s.footprint_m[0] == 20.0 and s.quay_mass_t[0] == 0.0
