"""Plane stress state at a point: transformation, principal stresses, Mohr's circle.

Golden values are hand evaluations of the closed forms, taken from the check
cases of the tool specification (aceengineer-website#649), not tool output:
- sigma_x = 100, sigma_y = 50, tau_xy = 0 MPa: the element turned 45 degrees
  carries a shear of magnitude (100 - 50) / 2 = 25; the largest shear overall,
  with the zero through-wall stress as the third principal, is (100 - 0) / 2 = 50;
  von Mises sqrt(100^2 - 100 x 50 + 50^2) = 86.603; Tresca 100 - 0 = 100.
- sigma_x = 80, sigma_y = 20, tau_xy = 40 MPa: centre 50, radius
  sqrt(30^2 + 40^2) = 50, principals 100 and 0, direction
  0.5 atan(80 / 60) = 26.565 degrees, largest in-plane shear 50, von Mises 100.
"""

import math

import pytest

from digitalmodel.structural.stress.plane_stress_state import (
    plane_stress_state,
    transform_plane_stress,
)


def test_uniaxial_biaxial_case_one():
    r = plane_stress_state(100.0, 50.0, 0.0, angle_deg=45.0)
    assert r.sigma_1_mpa == pytest.approx(100.0, rel=1e-12)
    assert r.sigma_2_mpa == pytest.approx(50.0, rel=1e-12)
    assert abs(r.tau_turned_mpa) == pytest.approx(25.0, rel=1e-12)
    assert r.sigma_x_turned_mpa == pytest.approx(75.0, rel=1e-12)
    assert r.sigma_y_turned_mpa == pytest.approx(75.0, rel=1e-12)
    assert r.max_in_plane_shear_mpa == pytest.approx(25.0, rel=1e-12)
    assert r.max_shear_overall_mpa == pytest.approx(50.0, rel=1e-12)
    assert r.von_mises_mpa == pytest.approx(math.sqrt(7500.0), rel=1e-12)
    assert round(r.von_mises_mpa, 2) == 86.60
    assert r.tresca_mpa == pytest.approx(100.0, rel=1e-12)
    # Both principals tensile: in-plane and overall maximum shear differ.
    assert any("same sign" in w for w in r.warnings)


def test_principal_case_two():
    r = plane_stress_state(80.0, 20.0, 40.0)
    assert r.sigma_1_mpa == pytest.approx(100.0, rel=1e-12)
    assert r.sigma_2_mpa == pytest.approx(0.0, abs=1e-12)
    assert r.principal_angle_deg == pytest.approx(math.degrees(0.5 * math.atan2(80.0, 60.0)), rel=1e-12)
    assert round(r.principal_angle_deg, 2) == 26.57
    assert r.max_in_plane_shear_mpa == pytest.approx(50.0, rel=1e-12)
    assert r.max_shear_overall_mpa == pytest.approx(50.0, rel=1e-12)
    assert r.von_mises_mpa == pytest.approx(100.0, rel=1e-12)
    assert r.tresca_mpa == pytest.approx(100.0, rel=1e-12)
    assert r.mohr_centre_mpa == pytest.approx(50.0, rel=1e-12)
    assert r.mohr_radius_mpa == pytest.approx(50.0, rel=1e-12)


def test_turning_to_principal_angle_removes_shear():
    r = plane_stress_state(80.0, 20.0, 40.0)
    sx, sy, txy = transform_plane_stress(80.0, 20.0, 40.0, r.principal_angle_deg)
    assert sx == pytest.approx(100.0, rel=1e-12)
    assert sy == pytest.approx(0.0, abs=1e-12)
    assert txy == pytest.approx(0.0, abs=1e-12)
    # The shear plane is 45 degrees from the principal plane.
    _, _, tmax = transform_plane_stress(80.0, 20.0, 40.0, r.max_shear_angle_deg)
    assert abs(tmax) == pytest.approx(50.0, rel=1e-12)


def test_turned_element_invariants():
    sx, sy, txy = transform_plane_stress(-30.0, 70.0, 25.0, 33.0)
    assert sx + sy == pytest.approx(40.0, rel=1e-12)
    assert sx * sy - txy**2 == pytest.approx(-30.0 * 70.0 - 25.0**2, rel=1e-12)


def test_opposite_signs_overall_equals_in_plane():
    r = plane_stress_state(60.0, -60.0, 0.0)
    assert r.max_in_plane_shear_mpa == pytest.approx(60.0, rel=1e-12)
    assert r.max_shear_overall_mpa == pytest.approx(60.0, rel=1e-12)
    assert r.tresca_mpa == pytest.approx(120.0, rel=1e-12)
    assert r.von_mises_mpa == pytest.approx(60.0 * math.sqrt(3.0), rel=1e-12)
    assert not any("same sign" in w for w in r.warnings)


def test_utilisation_with_user_allowable():
    r = plane_stress_state(80.0, 20.0, 40.0, allowable_mpa=200.0)
    assert r.utilisation_von_mises == pytest.approx(0.5, rel=1e-12)
    assert r.utilisation_tresca == pytest.approx(0.5, rel=1e-12)
    assert plane_stress_state(80.0, 20.0, 40.0).utilisation_von_mises is None


def test_thin_wall_warning_always_given():
    r = plane_stress_state(10.0, 5.0, 1.0)
    assert any("thick" in w for w in r.warnings)


@pytest.mark.parametrize(
    "kwargs",
    [
        {"sigma_x_mpa": float("nan"), "sigma_y_mpa": 0.0, "tau_xy_mpa": 0.0},
        {"sigma_x_mpa": 0.0, "sigma_y_mpa": float("inf"), "tau_xy_mpa": 0.0},
        {"sigma_x_mpa": 0.0, "sigma_y_mpa": 0.0, "tau_xy_mpa": 0.0, "allowable_mpa": 0.0},
        {"sigma_x_mpa": 0.0, "sigma_y_mpa": 0.0, "tau_xy_mpa": 0.0, "angle_deg": float("nan")},
    ],
)
def test_rejects_bad_input(kwargs):
    with pytest.raises(ValueError):
        plane_stress_state(**kwargs)
