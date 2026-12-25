"""Hand-worked checks of the crane pedestal shell section check (#6733, W2 step 1).

Worked case: Do = 2.0 m, t = 0.05 m (Ro = 1.0 m, Ri = 0.95 m), N = 1.0e6 N,
M = 5.0e6 N m, V = 4.0e5 N, T = 1.0e6 N m, allowable 200 MPa.
  A  = pi (Ro^2 - Ri^2) = pi * 0.0975              = 0.306305 m^2
  I  = pi/4 (Ro^4 - Ri^4) = pi/4 * 0.18549375      = 0.145686 m^4, J = 2 I
  sa = N / A = 3.26472 MPa,  sb = M Ro / I = 34.3203 MPa
  k  = 4/3 (Ro^2 + Ro Ri + Ri^2)/(Ro^2 + Ri^2) = 4/3 * 2.8525/1.9025 = 1.999124
  tv = k V / A = 2.61063 MPa, tt = T Ro / J = 3.43203 MPa
  svm = sqrt((sa + sb)^2 + 3 (tv + tt)^2) = 39.0150 MPa, UC = 0.195075
"""
import datetime
import math

import numpy as np
import pytest

from digitalmodel.structural import crane_pedestal as CP

CASE = dict(
    outer_diameter=2.0, wall_thickness=0.05, axial_force=1.0e6,
    bending_moment=5.0e6, shear_force=4.0e5, torque=1.0e6,
    allowable_stress=200.0e6,
)


def test_worked_case():
    r = CP.pedestal_shell_check(**CASE)
    assert r.area == pytest.approx(0.3063052837, rel=1e-9)
    assert r.second_moment == pytest.approx(0.1456864506, rel=1e-9)
    assert r.axial_stress == pytest.approx(3.264717e6, rel=1e-6)
    assert r.bending_stress == pytest.approx(34.320282e6, rel=1e-6)
    assert r.shear_stress == pytest.approx(2.610629e6, rel=1e-6)
    assert r.torsion_stress == pytest.approx(3.432028e6, rel=1e-6)
    assert r.von_mises_stress == pytest.approx(39.015039e6, rel=1e-6)
    assert r.utilisation == pytest.approx(0.1950752, rel=1e-6)


def test_signs_do_not_reduce_stress_and_int32_accepted():
    flipped = {**CASE, "axial_force": -1.0e6, "bending_moment": np.int32(-5_000_000),
               "shear_force": -4.0e5, "torque": -1.0e6}
    assert CP.pedestal_shell_check(**flipped).utilisation == pytest.approx(0.1950752, rel=1e-6)


def test_shear_factor_limits():
    # Thin tube -> 2 (V / (pi R t)); near-solid section -> 4/3 (solid circle).
    assert CP.shear_stress_factor(1.0, 0.999999) == pytest.approx(2.0, rel=1e-6)
    assert CP.shear_stress_factor(1.0, 1e-9) == pytest.approx(4.0 / 3.0, rel=1e-6)


@pytest.mark.parametrize("name", list(CASE))
@pytest.mark.parametrize("bad", [
    float("nan"), float("inf"), None, True, np.bool_(False), "1.0", 1 + 0j,
    datetime.timedelta(1), datetime.datetime(2026, 1, 1), np.ma.masked,
])
def test_refuses_bad_inputs(name, bad):
    with pytest.raises((TypeError, ValueError)):
        CP.pedestal_shell_check(**{**CASE, name: bad})


@pytest.mark.parametrize("override", [
    {"wall_thickness": 1.0}, {"wall_thickness": 1.5}, {"wall_thickness": 0.0},
    {"outer_diameter": -2.0}, {"allowable_stress": 0.0},
])
def test_refuses_bad_geometry(override):
    with pytest.raises(ValueError):
        CP.pedestal_shell_check(**{**CASE, **override})
