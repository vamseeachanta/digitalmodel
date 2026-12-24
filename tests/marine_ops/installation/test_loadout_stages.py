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
