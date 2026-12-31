"""Hand-worked checks of the pedestal flange bolt group check (#6733, W2 step 2).

Worked case: Db = 2.2 m, n = 24 bolts, N = -1.0e6 N (compression), M = 5.0e6 N m,
V = 4.0e5 N, T = 1.0e6 N m, bolt tension capacity 500 kN, shear capacity 300 kN.
  moment tension  4 M / (n Db) = 2.0e7 / 52.8       = 378787.88 N
  axial share     N / n        = -1.0e6 / 24        = -41666.67 N
  Ft = 378787.88 - 41666.67                         = 337121.21 N
  Fv = V / n + 2 T / (n Db) = 16666.67 + 37878.79   = 54545.45 N (= 6.0e5 / 11)
  tension UC = 337121.21 / 5.0e5 = 0.674242, shear UC = 54545.45 / 3.0e5 = 0.181818
  interaction = 0.674242^2 + 0.181818^2             = 0.487661
"""
import datetime

import numpy as np
import pytest

from digitalmodel.structural import crane_pedestal_bolts as CB

CASE = dict(
    bolt_circle_diameter=2.2, bolt_count=24, axial_force=-1.0e6,
    bending_moment=5.0e6, shear_force=4.0e5, torque=1.0e6,
    tension_capacity=500.0e3, shear_capacity=300.0e3,
)


def test_worked_case():
    r = CB.bolt_group_check(**CASE)
    assert r.bolt_tension == pytest.approx(337121.2121, rel=1e-9)
    assert r.bolt_shear == pytest.approx(6.0e5 / 11.0, rel=1e-12)
    assert r.tension_utilisation == pytest.approx(0.6742424242, rel=1e-9)
    assert r.shear_utilisation == pytest.approx(2.0 / 11.0, rel=1e-12)
    assert r.interaction == pytest.approx(0.4876606979, rel=1e-9)


def test_uplift_adds_and_moment_sign_does_not_matter():
    # N = +1.0e6 (uplift): Ft = 378787.88 + 41666.67 = 420454.55 N.
    r = CB.bolt_group_check(**{**CASE, "axial_force": 1.0e6, "bending_moment": np.int32(-5_000_000),
                               "shear_force": -4.0e5, "torque": -1.0e6, "bolt_count": np.int32(24)})
    assert r.bolt_tension == pytest.approx(420454.5455, rel=1e-9)
    assert r.bolt_shear == pytest.approx(6.0e5 / 11.0, rel=1e-12)


def test_compression_larger_than_moment_gives_no_tension():
    r = CB.bolt_group_check(**{**CASE, "axial_force": -1.0e7})
    assert r.bolt_tension == 0.0
    assert r.tension_utilisation == 0.0


@pytest.mark.parametrize("name", list(CASE))
@pytest.mark.parametrize("bad", [
    float("nan"), float("inf"), None, True, np.bool_(False), "1.0", 1 + 0j,
    datetime.timedelta(1), datetime.datetime(2026, 1, 1), np.ma.masked,
])
def test_refuses_bad_inputs(name, bad):
    with pytest.raises((TypeError, ValueError)):
        CB.bolt_group_check(**{**CASE, name: bad})


@pytest.mark.parametrize("override", [
    {"bolt_count": 2}, {"bolt_count": 24.5}, {"bolt_count": 0},
    {"bolt_circle_diameter": 0.0}, {"tension_capacity": -1.0}, {"shear_capacity": 0.0},
])
def test_refuses_bad_geometry(override):
    with pytest.raises(ValueError):
        CB.bolt_group_check(**{**CASE, **override})
