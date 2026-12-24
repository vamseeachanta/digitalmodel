"""Still-water bending of the barge at each loadout stage (#6735 step 2).

Expected values are worked by hand from statics (no standard clause): box
barge L = 100 m, lightship 1000 t uniform (10 t/m), ballast groups centred
at 10 m and 90 m, each 20 m long, displacement 5000 t so buoyancy 50 t/m.
Bending moment is the moment of the loads on one side, hogging positive.
Stage ballast comes from step 1 (test_loadout_ballast.py hand values).
"""

from __future__ import annotations

import numpy as np
import pytest

from digitalmodel.marine_ops.installation.loadout_girder import loadout_girder
from digitalmodel.naval_architecture.barge_longitudinal_strength import (
    BargeDimensions,
    check_barge_strength,
)
from digitalmodel.naval_architecture.hull_girder_screening import G_M_S2, SectionElement

L, LIGHT, TANK_X, TANK_LEN, CARGO_LEN = 100.0, 1000.0, (10.0, 90.0), (20.0, 20.0), 20.0
BALLAST = [[1750.0, 1250.0], [1500.0, 1500.0]]
MASS, LCG = [1000.0, 1000.0], [70.0, 50.0]


def _run(ballast=BALLAST, mass=MASS, lcg=LCG, **kw):
    args = dict(hull_length_m=L, lightship_t=LIGHT, tank_lcg_m=TANK_X,
                tank_length_m=TANK_LEN, cargo_length_m=CARGO_LEN)
    args.update(kw)
    return loadout_girder(ballast_t=ballast, cargo_mass_t=mass, cargo_lcg_m=lcg, **args)


def test_before_loadout_hand_value():
    # Ballast 2000 t each end, no cargo. Left half about midship:
    # 2000*40 + 500*25 - 2500*25 = 30000 t m hogging.
    r = _run([[2000.0, 2000.0]], [0.0], [50.0])
    assert r.max_hogging_t_m[0] == pytest.approx(30000.0, rel=1e-12)
    assert r.max_sagging_t_m[0] == pytest.approx(0.0, abs=1e-9)


def test_stage_hand_values():
    # Stage A: cargo 1000 t on [60, 80], ballast 1750/1250. Net load
    # 47.5 t/m on [0, 20], -40 on [20, 60]; shear 950 at 20, zero at 43.75;
    # M = 0.5*47.5*20^2 + 0.5*950*23.75 = 9500 + 11281.25 = 20781.25 t m.
    # Stage B: cargo 1000 t on [40, 60], ballast 1500/1500. Net 35 t/m on
    # [0, 20], -40 after; shear 700 at 20, zero at 37.5;
    # M = 0.5*35*400 + 0.5*700*17.5 = 7000 + 6125 = 13125 t m.
    # Stage A at x = 60 (a strip boundary): 20781.25 - 0.5*40*16.25^2 = 15500.
    r = _run()
    np.testing.assert_allclose(r.max_hogging_t_m, [20781.25, 13125.0], rtol=1e-12)
    np.testing.assert_allclose(r.max_sagging_t_m, [0.0, 0.0], atol=1e-9)
    assert r.governing_stage == 0 and r.peak_t_m == pytest.approx(20781.25)
    sw = r.results[0]
    assert sw.x_max_hogging_m == pytest.approx(43.75)
    assert sw.bending_moment_t_m[sw.x_m.index(60.0)] == pytest.approx(15500.0, rel=1e-12)
    assert "uniform buoyancy" in r.assumption


def test_feeds_barge_strength_check():
    # Reuse of #4668: the stage strips go straight into check_barge_strength,
    # which takes the governing stage moment 20781.25 t m * 9.81 kN/t.
    elements = [SectionElement("deck", 6.0, 0.6), SectionElement("bottom", 0.0, 0.6),
                SectionElement("sides", 3.0, 0.24, 0.72)]
    check = check_barge_strength(BargeDimensions(96.0, 30.0, 6.0, 0.95), elements,
                                 _run().conditions)
    assert check.governing_condition == "stage 1"
    assert check.rule.ms_kn_m == pytest.approx(20781.25 * G_M_S2, rel=1e-12)


def test_numpy_integer_inputs():
    r = _run(np.array([[2000, 2000]], dtype=np.int32), np.array([0], dtype=np.int64),
             np.array([50], dtype=np.int32), hull_length_m=np.int32(100),
             lightship_t=np.int64(1000), tank_lcg_m=np.array([10, 90], dtype=np.int32))
    assert r.max_hogging_t_m[0] == pytest.approx(30000.0)


def test_unbalanced_barge_refused():
    # Ballast moment off midship: the barge would trim, uniform buoyancy fails.
    with pytest.raises(ValueError, match="midship"):
        _run([[2000.0, 1000.0]], [0.0], [50.0])


def test_cargo_off_hull_refused():
    with pytest.raises(ValueError, match="hull"):
        _run([[2031.25, 1468.75]], [500.0], [95.0])


@pytest.mark.parametrize("bad", [[[np.nan, 2000.0]], [[-1.0, 2000.0]], [[True, 2000.0]],
                                 [[None, 2000.0]], [[1j, 2000.0]], "2000", [2000.0, 2000.0],
                                 np.ma.masked_array([[2000.0, 2000.0]], mask=[[1, 0]]),
                                 np.array([[1, 1]], dtype="timedelta64[s]")])
def test_bad_ballast_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        _run(bad, [0.0], [50.0])


@pytest.mark.parametrize("kw", [
    {"mass": [np.nan, 1000.0]}, {"mass": [-1.0, 1000.0]}, {"mass": [1000.0]},
    {"lcg": [np.inf, 50.0]}, {"lcg": [None, 50.0]},
    {"lcg": np.array(["2026-01-01", "2026-01-02"], dtype="datetime64[D]")},
    {"hull_length_m": 0.0}, {"hull_length_m": np.nan}, {"hull_length_m": True},
    {"lightship_t": -1.0}, {"lightship_t": None}, {"lightship_t": 1j},
    {"tank_lcg_m": (10.0,)}, {"tank_lcg_m": (10.0, np.nan)}, {"tank_lcg_m": (5.0, 90.0)},
    {"tank_length_m": (0.0, 20.0)}, {"tank_length_m": (20.0, np.bool_(True))},
    {"cargo_length_m": 0.0}, {"cargo_length_m": "20"}, {"cargo_length_m": np.timedelta64(1, "s")},
])
def test_bad_inputs_refused(kw):
    with pytest.raises((TypeError, ValueError)):
        _run(**kw)
