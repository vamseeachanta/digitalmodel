"""#7292: hoop, radial and von Mises stress in the tapered TTR stress joint.

Hoop and radial stress follow the Lame thick-wall solution for a cylinder under
internal and external pressure (Timoshenko and Goodier, Theory of Elasticity,
3rd ed., McGraw-Hill, 1970, thick-walled cylinder). The comparators below use
the surface forms of that solution, written independently of the module:

* ``sigma_theta(r_i) = (p_i (r_o^2 + r_i^2) - 2 p_e r_o^2) / (r_o^2 - r_i^2)``
* ``sigma_theta(r_o) = (2 p_i r_i^2 - p_e (r_o^2 + r_i^2)) / (r_o^2 - r_i^2)``
* ``sigma_r(r_i) = -p_i`` and ``sigma_r(r_o) = -p_e`` (boundary conditions).

The von Mises stress of three principal stresses (no shear, no torsion) is
checked against the deviatoric form ``sqrt(3 J2)``. All inputs are synthetic
screening values (assumed), SI units; single casing.
"""
from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.subsea.riser.ttr_screening import STANDARD_GRAVITY as G
from digitalmodel.subsea.riser.ttr_stress_joint import screen_ttr_tapered_stress_joint

OD, WT = 0.27305, 0.020244
BORE = OD - 2.0 * WT
RHO_C, RHO_W = 800.0, 1025.0
L, P_TOP = 1500.0, 5.0e6
LJ, TJ = 15.0, 0.050
CASE = dict(
    length_m=L, outer_diameter_m=OD, wall_thickness_m=WT, inner_strings=(),
    steel_density_kg_m3=7850.0, youngs_modulus_pa=207.0e9,
    contents_density_kg_m3=RHO_C, seawater_density_kg_m3=RHO_W,
    top_offset_m=45.0, current_load_n_per_m=40.0, minimum_tension_factor=1.3,
    stroke_capacity_m=7.5, tension_factor=1.4,
    stress_joint_length_m=LJ, stress_joint_base_wall_thickness_m=TJ,
    top_internal_pressure_pa=P_TOP,
)


def _von_mises_j2(s1, s2, s3):
    mean = (s1 + s2 + s3) / 3.0
    dev = np.array([s1 - mean, s2 - mean, s3 - mean])
    return np.sqrt(1.5 * np.sum(dev**2, axis=0))


def test_hoop_and_radial_stress_match_the_lame_surface_forms():
    r = screen_ttr_tapered_stress_joint(**CASE)
    ri, ro = BORE / 2.0, r.joint_outer_diameter_m / 2.0
    p_i = P_TOP + RHO_C * G * (L - r.joint_z_m)
    p_e = RHO_W * G * (L - r.joint_z_m)
    hoop_in = (p_i * (ro**2 + ri**2) - 2.0 * p_e * ro**2) / (ro**2 - ri**2)
    hoop_out = (2.0 * p_i * ri**2 - p_e * (ro**2 + ri**2)) / (ro**2 - ri**2)
    np.testing.assert_allclose(r.joint_hoop_stress_inner_pa, hoop_in, rtol=1e-12)
    np.testing.assert_allclose(r.joint_hoop_stress_outer_pa, hoop_out, rtol=1e-12)
    np.testing.assert_allclose(r.joint_radial_stress_inner_pa, -p_i, rtol=1e-12)
    np.testing.assert_allclose(r.joint_radial_stress_outer_pa, -p_e, rtol=1e-12)
    # Spot value at the wellhead section (z = 0): p_i = 5 MPa + 800 g 1500 m.
    assert p_i[0] == pytest.approx(16.76799e6, rel=1e-6)


def test_von_mises_is_the_worst_of_the_four_wall_points():
    r = screen_ttr_tapered_stress_joint(**CASE)
    ri, ro = BORE / 2.0, r.joint_outer_diameter_m / 2.0
    inertia = math.pi / 64.0 * (r.joint_outer_diameter_m**4 - BORE**4)
    bend_in = np.abs(r.joint_bending_moment_nm) * ri / inertia
    bend_out = np.abs(r.joint_bending_moment_nm) * ro / inertia
    np.testing.assert_allclose(bend_out, np.abs(r.joint_bending_stress_pa), rtol=1e-12)
    points = []
    for bend, hoop, radial in (
        (bend_in, r.joint_hoop_stress_inner_pa, r.joint_radial_stress_inner_pa),
        (bend_out, r.joint_hoop_stress_outer_pa, r.joint_radial_stress_outer_pa),
    ):
        for sign in (1.0, -1.0):
            points.append(_von_mises_j2(r.joint_axial_stress_pa + sign * bend, hoop, radial))
    expected = np.max(points, axis=0)
    np.testing.assert_allclose(r.joint_von_mises_stress_pa, expected, rtol=1e-12)
    k = int(np.argmax(expected))
    assert r.peak_joint_von_mises_stress_pa == pytest.approx(expected[k])
    assert r.peak_joint_von_mises_stress_location_m == pytest.approx(r.joint_z_m[k])


def test_utilisation_and_allowable_stay_not_established():
    r = screen_ttr_tapered_stress_joint(**CASE)
    assert not any("hoop stress" in s for s in r.not_established)
    assert any("allowable stress" in s and "utilisation" in s for s in r.not_established)


def test_without_pressures_hoop_and_von_mises_are_absent():
    case = {k: v for k, v in CASE.items() if k != "top_internal_pressure_pa"}
    r = screen_ttr_tapered_stress_joint(**case)
    assert r.joint_hoop_stress_inner_pa is None and r.joint_von_mises_stress_pa is None
    assert r.peak_joint_von_mises_stress_pa is None
