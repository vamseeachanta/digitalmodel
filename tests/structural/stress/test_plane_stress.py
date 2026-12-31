"""Plane stress state at a point: transformation, principal stresses, Mohr's circle.

Golden values are hand evaluations of the closed forms (Lord et al.,
Strength of Materials, Engineering LibreTexts, Sec. 12.2-12.5), taken from
the check cases of vamseeachanta/aceengineer-website#649, not tool output:

- sigma_x 100, sigma_y 50, tau_xy 0: shear on the 45 deg element 25 in
  magnitude; largest shear overall 50 (third principal 0); von Mises
  sqrt(100^2 - 100*50 + 50^2) = 86.603; Tresca 100.
- sigma_x 80, sigma_y 20, tau_xy 40: centre 50, radius sqrt(30^2 + 40^2) = 50,
  so principals 100 and 0; direction 0.5 atan(80/60) = 26.565 deg; largest
  in-plane shear 50; von Mises 100.
"""

import math

import pytest

from digitalmodel.structural.stress.plane_stress import plane_stress_state


def test_uniaxial_plus_biaxial_check_case_one():
    r = plane_stress_state(100.0, 50.0, 0.0, angle_deg=45.0)
    assert abs(r.tau_turned_mpa) == pytest.approx(25.0, rel=1e-12)
    assert r.sigma_x_turned_mpa == pytest.approx(75.0, rel=1e-12)
    assert r.sigma_y_turned_mpa == pytest.approx(75.0, rel=1e-12)
    assert r.sigma_1_mpa == pytest.approx(100.0, rel=1e-12)
    assert r.sigma_2_mpa == pytest.approx(50.0, rel=1e-12)
    assert r.max_in_plane_shear_mpa == pytest.approx(25.0, rel=1e-12)
    assert r.max_shear_overall_mpa == pytest.approx(50.0, rel=1e-12)
    assert r.von_mises_mpa == pytest.approx(math.sqrt(7500.0), rel=1e-12)
    assert r.von_mises_mpa == pytest.approx(86.603, abs=5e-4)
    assert r.tresca_mpa == pytest.approx(100.0, rel=1e-12)
    # Same-sign principals: the overall shear exceeds the in-plane shear.
    assert any("same sign" in w for w in r.warnings)


def test_check_case_two_principals_and_direction():
    r = plane_stress_state(80.0, 20.0, 40.0)
    assert r.sigma_1_mpa == pytest.approx(100.0, rel=1e-12)
    assert r.sigma_2_mpa == pytest.approx(0.0, abs=1e-12)
    assert r.principal_angle_deg == pytest.approx(26.565, abs=5e-4)
    assert r.max_in_plane_shear_mpa == pytest.approx(50.0, rel=1e-12)
    assert r.max_shear_overall_mpa == pytest.approx(50.0, rel=1e-12)
    assert r.von_mises_mpa == pytest.approx(100.0, rel=1e-12)
    assert r.tresca_mpa == pytest.approx(100.0, rel=1e-12)
    assert r.mohr_centre_mpa == pytest.approx(50.0, rel=1e-12)
    assert r.mohr_radius_mpa == pytest.approx(50.0, rel=1e-12)


def test_turning_to_principal_angle_gives_principals_and_zero_shear():
    r0 = plane_stress_state(80.0, 20.0, 40.0)
    r = plane_stress_state(80.0, 20.0, 40.0, angle_deg=r0.principal_angle_deg)
    assert r.sigma_x_turned_mpa == pytest.approx(100.0, rel=1e-12)
    assert r.sigma_y_turned_mpa == pytest.approx(0.0, abs=1e-12)
    assert r.tau_turned_mpa == pytest.approx(0.0, abs=1e-12)


@pytest.mark.parametrize("angle", [0.0, 17.0, 90.0, -33.0, 180.0])
def test_invariants_kept_on_turning(angle):
    r = plane_stress_state(-60.0, 35.0, -25.0, angle_deg=angle)
    assert r.sigma_x_turned_mpa + r.sigma_y_turned_mpa == pytest.approx(-25.0, rel=1e-12)
    det = r.sigma_x_turned_mpa * r.sigma_y_turned_mpa - r.tau_turned_mpa**2
    assert det == pytest.approx(-60.0 * 35.0 - 25.0**2, rel=1e-12)


def test_opposite_sign_principals_shear_is_in_plane():
    r = plane_stress_state(0.0, 0.0, 30.0)  # pure shear
    assert r.sigma_1_mpa == pytest.approx(30.0, rel=1e-12)
    assert r.sigma_2_mpa == pytest.approx(-30.0, rel=1e-12)
    assert r.principal_angle_deg == pytest.approx(45.0, rel=1e-12)
    assert r.max_in_plane_shear_mpa == pytest.approx(r.max_shear_overall_mpa, rel=1e-12)
    assert r.von_mises_mpa == pytest.approx(30.0 * math.sqrt(3.0), rel=1e-12)
    assert not any("same sign" in w for w in r.warnings)


def test_utilisation_against_user_allowable():
    r = plane_stress_state(80.0, 20.0, 40.0, allowable_mpa=200.0)
    assert r.von_mises_utilisation == pytest.approx(0.5, rel=1e-12)
    assert r.tresca_utilisation == pytest.approx(0.5, rel=1e-12)
    assert plane_stress_state(80.0, 20.0, 40.0).von_mises_utilisation is None


def test_equal_biaxial_direction_is_undefined_warning():
    r = plane_stress_state(50.0, 50.0, 0.0)
    assert r.principal_angle_deg == 0.0
    assert any("every direction" in w for w in r.warnings)


def test_thick_wall_assumption_always_stated():
    r = plane_stress_state(10.0, 0.0, 0.0)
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
def test_refuses_bad_input(kwargs):
    with pytest.raises(ValueError):
        plane_stress_state(**kwargs)


@pytest.mark.parametrize("shear", [1e-10, math.nextafter(1e-10, 0.0)])
@pytest.mark.parametrize("sign", [-1, 1])
def test_nonzero_shear_fixes_direction_at_and_below_old_cutoff(shear, sign):
    # Equal normal stresses give 2 theta = +/-90 degrees (Lord et al. 12.3).
    r = plane_stress_state(100, 100, sign * shear)
    assert r.principal_angle_deg == sign * 45
    assert not any("every direction" in w for w in r.warnings)


@pytest.mark.parametrize("sign", [-1, 1])
def test_zero_determinant_has_no_same_sign_warning(sign):
    # 1.6 * 25.6 = 6.4**2, so one principal is zero and the other is the trace.
    r = plane_stress_state(sign * 1.6, sign * 25.6, sign * 6.4)
    assert (r.sigma_2_mpa if sign > 0 else r.sigma_1_mpa) == 0
    assert r.max_shear_overall_mpa == r.max_in_plane_shear_mpa == pytest.approx(13.6)
    assert not any("same sign" in w for w in r.warnings)


def test_shear_either_side_of_zero_determinant_keeps_principal_sign():
    below = plane_stress_state(1.6, 25.6, math.nextafter(6.4, 0))
    above = plane_stress_state(1.6, 25.6, math.nextafter(6.4, math.inf))
    assert below.sigma_2_mpa > 0 > above.sigma_2_mpa
    assert any("same sign" in w for w in below.warnings)
    assert not any("same sign" in w for w in above.warnings)
