"""#7292: axial stress from true wall tension in the tapered TTR stress joint.

True wall tension follows from the effective tension by the Sparks relation
``T_tw = T_eff + p_i A_i - p_e A_e`` (C. P. Sparks, "The influence of tension,
pressure and weight on pipe and riser deformations and stresses", ASME J.
Energy Resour. Technol. 106(1), 1984). Comparators below avoid that relation:

* at the joint top (uniform riser above, top at the surface) the wall tension is the
  top tension plus the internal pressure on the bore minus the in-air steel
  weight of the riser above: a free-body cut, no external pressure term;
* at the clamped wellhead the free body is the joint itself, with the axial
  component of external pressure on the tapered outer surface.

All inputs are synthetic screening values (assumed), SI units; single casing.
"""
from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.subsea.riser.ttr_screening import STANDARD_GRAVITY as G
from digitalmodel.subsea.riser.ttr_stress_joint import screen_ttr_tapered_stress_joint

OD, WT = 0.27305, 0.020244
BORE = OD - 2.0 * WT
RHO_S, RHO_C, RHO_W = 7850.0, 800.0, 1025.0
L, P_TOP = 1500.0, 5.0e6
DEPTH = L  # the screen's submerged weight applies to the whole length
LJ, TJ = 15.0, 0.050
CASE = dict(
    length_m=L, outer_diameter_m=OD, wall_thickness_m=WT, inner_strings=(),
    steel_density_kg_m3=RHO_S, youngs_modulus_pa=207.0e9,
    contents_density_kg_m3=RHO_C, seawater_density_kg_m3=RHO_W,
    top_offset_m=45.0, current_load_n_per_m=40.0, minimum_tension_factor=1.3,
    stroke_capacity_m=7.5, tension_factor=1.4,
    stress_joint_length_m=LJ, stress_joint_base_wall_thickness_m=TJ,
)
PRESS = dict(top_internal_pressure_pa=P_TOP)
A_I = math.pi / 4.0 * BORE**2


def _a_steel(od):
    return math.pi / 4.0 * (od**2 - BORE**2)


def test_wall_tension_at_joint_top_is_the_free_body_above():
    r = screen_ttr_tapered_stress_joint(**CASE, **PRESS)
    expected = r.top_tension_n + P_TOP * A_I - RHO_S * G * _a_steel(OD) * (L - LJ)
    assert r.joint_true_wall_tension_n[-1] == pytest.approx(expected, rel=1e-9)
    assert r.joint_axial_stress_pa[-1] == pytest.approx(expected / _a_steel(OD), rel=1e-9)


def test_wall_tension_at_wellhead_is_the_free_body_of_the_joint():
    r = screen_ttr_tapered_stress_joint(**CASE, **PRESS)
    od0 = BORE + 2.0 * TJ
    # joint steel in air: wall linear in z, steel area quadratic -> Simpson exact
    a = [_a_steel(BORE + 2.0 * (TJ + (WT - TJ) * s)) for s in (0.0, 0.5, 1.0)]
    joint_steel = RHO_S * G * LJ * (a[0] + 4 * a[1] + a[2]) / 6.0
    # axial resultant of external pressure on the taper: integral p_e dA_e
    from scipy.integrate import quad

    def dae_dz(z):  # d/dz of the outer area pi/4 OD(z)^2, OD linear in z
        od = BORE + 2.0 * (TJ + (WT - TJ) * z / LJ)
        return math.pi / 2.0 * od * 2.0 * (WT - TJ) / LJ

    # outer area shrinks upward, so pressure on the taper pushes the joint down
    taper_push_down = -quad(lambda z: RHO_W * G * (DEPTH - z) * dae_dz(z), 0.0, LJ)[0]
    pi0 = P_TOP + RHO_C * G * L
    pe0 = RHO_W * G * DEPTH
    # joint equilibrium: T_tw(0) = T_tw(top of joint) - steel weight - downward
    # pressure resultant on the taper; checked against the Sparks form at the base
    top = r.joint_true_wall_tension_n[-1]
    free_body = top - joint_steel - taper_push_down
    sparks = r.base_tension_n + pi0 * A_I - pe0 * math.pi / 4.0 * od0**2
    assert free_body == pytest.approx(sparks, rel=1e-9)
    assert r.joint_true_wall_tension_n[0] == pytest.approx(sparks, rel=1e-9)
    assert r.joint_axial_stress_pa[0] == pytest.approx(sparks / _a_steel(od0), rel=1e-9)


def test_combined_stress_is_axial_plus_bending_magnitude():
    r = screen_ttr_tapered_stress_joint(**CASE, **PRESS)
    combined = r.joint_axial_stress_pa + np.abs(r.joint_bending_stress_pa)
    np.testing.assert_allclose(r.joint_combined_axial_stress_pa, combined, rtol=1e-12)
    # the peak is the largest magnitude over both fibres (#7619 follow-up)
    both = np.maximum(np.abs(combined), np.abs(r.joint_axial_stress_pa - np.abs(r.joint_bending_stress_pa)))
    k = int(np.argmax(both))
    assert r.peak_joint_combined_axial_stress_pa == pytest.approx(both[k])
    assert r.peak_joint_combined_axial_stress_location_m == pytest.approx(r.joint_z_m[k])
    assert not any("axial stress from true wall tension" in s for s in r.not_established)


def test_without_pressures_axial_stress_stays_not_established():
    r = screen_ttr_tapered_stress_joint(**CASE)
    assert r.joint_axial_stress_pa is None and r.joint_true_wall_tension_n is None
    assert any("axial stress from true wall tension" in s for s in r.not_established)


@pytest.mark.parametrize("bad", [
    dict(top_internal_pressure_pa=-1.0),
    dict(top_internal_pressure_pa=math.nan),
    dict(top_internal_pressure_pa=True),
])
def test_bad_pressure_inputs_are_refused(bad):
    with pytest.raises((TypeError, ValueError), match="top_internal_pressure_pa"):
        screen_ttr_tapered_stress_joint(**CASE, **bad)


def test_inner_strings_refuse_axial_stress():
    case = dict(CASE, inner_strings=((0.1143, 0.00688),))
    with pytest.raises(ValueError, match="tension sharing"):
        screen_ttr_tapered_stress_joint(**case, **PRESS)
