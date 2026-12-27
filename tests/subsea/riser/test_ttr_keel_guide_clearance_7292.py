"""#7292: radial guide clearance and keel-joint rotational stiffness in the spring keel guide.

The guide pushes on the riser only once the riser has moved more than the
radial clearance ``c`` from the guide centre at the host offset ``X``; the
guide force is then ``K (|X - y_k| - c)`` towards the centre. A hinged keel
joint may carry a linear rotational spring ``k_r`` between the slopes below
and above the keel: ``k_r = 0`` is the free joint and a large ``k_r`` tends to
the continuous line.

Comparators, written here without importing the code under test:

* the guideless riser from a two-span ``scipy.integrate.solve_bvp`` of
  ``EI y'''' - (T y')' = w`` (deflection, slope, moment and shear continuous
  at the keel) for a clearance wider than the free gap;
* linear superposition: in contact, the guide force falls linearly with the
  clearance and reaches zero at the free gap;
* the zero-clearance, free-joint and continuous results of the same solve.

Inputs are the synthetic screening values (assumed) of the other #7292 keel
tests, SI units. Clearance and rotational stiffness values are test inputs,
not design values. No OrcaFlex licence is used.
"""
from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.subsea.riser import ttr_keel_spring
from digitalmodel.subsea.riser.ttr_keel import screen_ttr_keel_guide
from digitalmodel.subsea.riser.ttr_keel_spring import solve_ttr_keel_spring

OD, WT, E = 0.27305, 0.020244, 207.0e9
L, ZK, X, W = 1500.0, 1350.0, 45.0, 40.0
CASE = dict(
    length_m=L, keel_elevation_m=ZK, outer_diameter_m=OD, wall_thickness_m=WT,
    inner_strings=((0.1143, 0.00688),), steel_density_kg_m3=7850.0, youngs_modulus_pa=E,
    contents_density_kg_m3=800.0, seawater_density_kg_m3=1025.0, top_offset_m=X,
    current_load_n_per_m=W, minimum_tension_factor=1.3, stroke_capacity_m=7.5,
    tension_factor=1.4,
)
EI = E * math.pi / 64.0 * (OD**4 - (OD - 2.0 * WT) ** 4)
K = 1.0e6


def _span():
    return screen_ttr_keel_guide(**CASE).span


def _spring(joint="hinge", h=1.0, **kw):
    s = _span()
    return solve_ttr_keel_spring(
        length_m=L, keel_elevation_m=ZK, ei_nm2=EI, base_tension_n=s.base_tension_n,
        submerged_weight_n_per_m=s.submerged_weight_n_per_m, top_offset_m=X,
        current_load_n_per_m=W, keel_stiffness_n_per_m=kw.pop("k", K), keel_joint=joint,
        element_length_m=h, **kw)


def _bvp_guideless_keel_deflection():
    """Deflection at the keel of the continuous riser with no guide."""
    from scipy.integrate import solve_bvp

    s = _span()
    tb, q = s.base_tension_n, s.submerged_weight_n_per_m
    spans = ((0.0, ZK, W), (ZK, L - ZK, 0.0))

    def rhs(t, y):
        out = []
        for i, (z0, ln, w) in enumerate(spans):
            yi = y[4 * i:4 * i + 4]
            tz = tb + q * (z0 + ln * t)
            out += [ln * yi[1], ln * yi[2], ln * yi[3], ln * (w + tz * yi[2] + q * yi[1]) / EI]
        return np.vstack(out)

    def bc(a, b):
        return np.array([a[0], a[2], b[0] - a[4], b[1] - a[5], b[2] - a[6], b[3] - a[7],
                         b[4] - X, b[6]])

    t = np.unique(np.concatenate([np.linspace(0, 0.05, 2000), np.linspace(0.05, 0.95, 400),
                                  np.linspace(0.95, 1.0, 2000)]))
    guess = np.zeros((8, t.size))
    guess[0], guess[1] = X * ZK / L * t, X / L
    guess[4], guess[5] = X * (ZK + (L - ZK) * t) / L, X / L
    sol = solve_bvp(rhs, bc, t, guess, tol=1e-8, max_nodes=600000)
    assert sol.success, sol.message
    return float(sol.sol(1.0)[0])


def test_zero_clearance_and_zero_rotational_stiffness_give_the_earlier_result():
    for joint in ("hinge", "continuous"):
        old, new = _spring(joint), _spring(joint, guide_clearance_m=0.0)
        assert new == old
    assert _spring("hinge", keel_joint_rotational_stiffness_nm_per_rad=0.0) == _spring("hinge")


def test_clearance_wider_than_the_free_gap_leaves_the_riser_unguided():
    y_free = _bvp_guideless_keel_deflection()
    gap_free = X - y_free
    a = _spring("continuous", h=0.5, guide_clearance_m=abs(gap_free) * 1.5)
    b = _spring("continuous", h=0.5, guide_clearance_m=abs(gap_free) * 1.5, k=1.0e9)
    assert a.keel_force_n == 0.0 and b.keel_force_n == 0.0
    assert a.keel_in_contact is False
    assert a.keel_deflection_m == pytest.approx(y_free, rel=1e-6)
    assert b.keel_deflection_m == a.keel_deflection_m


@pytest.mark.parametrize("joint", ["hinge", "continuous"])
def test_contact_force_falls_linearly_with_clearance_to_zero_at_the_free_gap(joint):
    wide = _spring(joint, guide_clearance_m=1.0e3)
    gap_free = abs(wide.keel_gap_m)
    cs = (0.0, 0.25 * gap_free, 0.5 * gap_free)
    forces = [_spring(joint, guide_clearance_m=c).keel_force_n for c in cs]
    for c, f in zip(cs, forces):
        r = _spring(joint, guide_clearance_m=c)
        assert r.keel_in_contact is True
        assert abs(f) == pytest.approx(K * (abs(r.keel_gap_m) - c), rel=1e-9)
        assert math.copysign(1.0, f) == math.copysign(1.0, r.keel_gap_m)
    slope = (forces[1] - forces[0]) / (cs[1] - cs[0])
    assert (forces[2] - forces[1]) / (cs[2] - cs[1]) == pytest.approx(slope, rel=1e-9)
    # extrapolated to zero at the free gap
    assert forces[0] + slope * gap_free == pytest.approx(0.0, abs=1e-6 * abs(forces[0]))


def test_soft_joint_transmits_the_signed_spring_moment():
    kr = 1e-3
    s = _spring(h=0.5, keel_joint_rotational_stiffness_nm_per_rad=kr)
    expected = kr * (s.keel_angle_upper_rad - s.keel_angle_lower_rad)
    assert expected == pytest.approx(-5.127625e-6, rel=1e-5)
    assert s.keel_moment_nm == pytest.approx(expected, rel=1e-8, abs=0.0)


def test_documented_rigid_limit_accounts_for_clearance():
    bearing = _spring(guide_clearance_m=0.5)
    assert bearing.keel_force_n == pytest.approx(3204.103, rel=1e-6)
    assert bearing.keel_force_n == pytest.approx(K * (bearing.keel_gap_m - 0.5))
    s = _spring(k=1e12, guide_clearance_m=0.5)
    assert s.keel_gap_m == pytest.approx(0.5, abs=1e-8)
    assert s.keel_force_n == pytest.approx(3256.625, rel=1e-5)
    assert "zero clearance" in ttr_keel_spring.__doc__
    assert "free hinge" in ttr_keel_spring.__doc__


def test_rotational_stiffness_spans_free_joint_to_continuous_line():
    hinge, cont = _spring("hinge"), _spring("continuous")
    soft = _spring("hinge", keel_joint_rotational_stiffness_nm_per_rad=1.0e-3)
    stiff = _spring("hinge", keel_joint_rotational_stiffness_nm_per_rad=1.0e14)
    assert soft.keel_force_n == pytest.approx(hinge.keel_force_n, rel=1e-7)
    assert stiff.keel_force_n == pytest.approx(cont.keel_force_n, rel=1e-6)
    assert stiff.keel_moment_nm == pytest.approx(cont.keel_moment_nm, rel=1e-4)
    mid = _spring("hinge", keel_joint_rotational_stiffness_nm_per_rad=1.0e7)
    lo, hi = sorted((hinge.keel_force_n, cont.keel_force_n))
    assert lo < mid.keel_force_n < hi
    # the joint moment is the spring moment on the relative rotation
    rel = mid.keel_angle_upper_rad - mid.keel_angle_lower_rad
    assert mid.keel_moment_nm == pytest.approx(1.0e7 * rel, rel=1e-6)
    assert mid.keel_moment_nm == pytest.approx(-14413.608, rel=1e-5)  # finite-difference check


@pytest.mark.parametrize("kw, err", [
    ({"guide_clearance_m": -0.1}, ValueError),
    ({"guide_clearance_m": float("nan")}, ValueError),
    ({"keel_joint_rotational_stiffness_nm_per_rad": -1.0}, ValueError),
    ({"keel_joint_rotational_stiffness_nm_per_rad": True}, TypeError),
])
def test_new_inputs_are_checked(kw, err):
    with pytest.raises(err):
        _spring("hinge", **kw)


def test_rotational_stiffness_is_refused_on_a_continuous_line():
    with pytest.raises(ValueError, match="hinge"):
        _spring("continuous", keel_joint_rotational_stiffness_nm_per_rad=1.0e7)
