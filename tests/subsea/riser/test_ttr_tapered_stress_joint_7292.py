"""#7292: tapered stress joint at the wellhead in the TTR static screen.

The stress joint keeps the riser bore and tapers its wall linearly from a
thicker base at the wellhead (clamped) to the riser wall at the top of the
joint, so ``EI(z)`` and the submerged weight vary along it. Bending stress in
the joint is ``M(z) (OD(z) / 2) / I(z)``.

Comparators:
* uniform limit: a joint with the riser wall is the clamped screen of
  :func:`screen_ttr` (``base_rotational_stiffness_nm_per_rad=inf``);
* an independent ``scipy.integrate.solve_bvp`` solution of
  ``(EI(z) y'')'' - (T y')' = w`` with ``T' = w_s(z)``, written here without
  importing the code under test (only the published submerged-weight helper).

All inputs are synthetic screening values (assumed), SI units.
"""
from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.subsea.riser.ttr_screening import screen_ttr, submerged_weight_n_per_m
from digitalmodel.subsea.riser.ttr_stress_joint import screen_ttr_tapered_stress_joint

OD, WT = 0.27305, 0.020244  # generic 10.75 in x 0.797 in casing class, assumed
BORE = OD - 2.0 * WT
TUBING = ((0.1143, 0.00688),)
E = 207.0e9
CASE = dict(
    length_m=1500.0,
    outer_diameter_m=OD,
    wall_thickness_m=WT,
    inner_strings=TUBING,
    steel_density_kg_m3=7850.0,
    youngs_modulus_pa=E,
    contents_density_kg_m3=800.0,
    seawater_density_kg_m3=1025.0,
    top_offset_m=45.0,
    current_load_n_per_m=40.0,
    minimum_tension_factor=1.3,
    stroke_capacity_m=7.5,
    tension_factor=1.4,
)
JOINT = dict(stress_joint_length_m=15.0, stress_joint_base_wall_thickness_m=0.050)


def _wall(z, length, t_base):
    return t_base + (WT - t_base) * min(z, length) / length


def _ws(z, length, t_base):
    t = _wall(z, length, t_base)
    return submerged_weight_n_per_m(
        outer_diameter_m=BORE + 2.0 * t, wall_thickness_m=t, inner_strings=TUBING,
        steel_density_kg_m3=CASE["steel_density_kg_m3"],
        contents_density_kg_m3=CASE["contents_density_kg_m3"],
        seawater_density_kg_m3=CASE["seawater_density_kg_m3"])


def _ei(z, length, t_base):
    od = BORE + 2.0 * _wall(z, length, t_base)
    return E * math.pi / 64.0 * (od**4 - BORE**4)


def _bvp(tb, length, t_base):
    """Base moment and the bending stress at the base and mid-joint from solve_bvp."""
    from scipy.integrate import solve_bvp

    L, X, w = CASE["length_m"], CASE["top_offset_m"], CASE["current_load_n_per_m"]
    g, rs, rc, rw = 9.80665, CASE["steel_density_kg_m3"], CASE["contents_density_kg_m3"], 1025.0
    a_tub = math.pi / 4.0 * (TUBING[0][0] ** 2 - (TUBING[0][0] - 2 * TUBING[0][1]) ** 2)

    def od(z):
        return BORE + 2.0 * (t_base + (WT - t_base) * np.minimum(z, length) / length)

    def ei(z):
        return E * math.pi / 64.0 * (od(z) ** 4 - BORE**4)

    def ws(z):  # Archimedes: steel and contents in air less the displaced seawater
        steel = math.pi / 4.0 * (od(z) ** 2 - BORE**2) + a_tub
        contents = math.pi / 4.0 * BORE**2 - a_tub
        return g * (rs * steel + rc * contents - rw * math.pi / 4.0 * od(z) ** 2)

    def rhs(z, s):  # s = y, y', M, M', T ; M = EI y''
        y1, m, t = s[1], s[2], s[4]
        return np.vstack([y1, m / ei(z), s[3], w + ws(z) * y1 + t * m / ei(z), ws(z)])

    def bc(a, b):
        return np.array([a[0], a[1], a[4] - tb, b[0] - X, b[2]])

    z = np.unique(np.concatenate([np.linspace(0, 60, 1200), np.linspace(60, L - 60, 600),
                                  np.linspace(L - 60, L, 1200)]))
    guess = np.zeros((5, z.size))
    guess[0], guess[1], guess[4] = X * z / L, X / L, tb + ws(z) * z
    sol = solve_bvp(rhs, bc, z, guess, tol=1e-8, max_nodes=400000)
    assert sol.success, sol.message

    def stress(zz):
        od = BORE + 2.0 * _wall(zz, length, t_base)
        return float(sol.sol(zz)[2]) * (od / 2.0) / (_ei(zz, length, t_base) / E)

    return float(sol.sol(0.0)[2]), stress(0.0), stress(length / 2.0)


def test_uniform_joint_is_the_clamped_screen():
    clamped = screen_ttr(**CASE, base_rotational_stiffness_nm_per_rad=math.inf)
    r = screen_ttr_tapered_stress_joint(
        **CASE, stress_joint_length_m=15.0, stress_joint_base_wall_thickness_m=WT)
    assert r.base_tension_n == pytest.approx(clamped.base_tension_n, rel=1e-12)
    assert r.base_moment_nm == pytest.approx(clamped.base_moment_nm, rel=1e-4)


def test_tapered_joint_matches_independent_bvp():
    r = screen_ttr_tapered_stress_joint(**CASE, **JOINT)
    m0, s0, s_mid = _bvp(r.base_tension_n, JOINT["stress_joint_length_m"],
                         JOINT["stress_joint_base_wall_thickness_m"])
    assert r.base_moment_nm == pytest.approx(m0, rel=1e-4)
    assert r.joint_bending_stress_pa[0] == pytest.approx(s0, rel=1e-3)
    mid = int(np.argmin(np.abs(r.joint_z_m - JOINT["stress_joint_length_m"] / 2.0)))
    assert r.joint_z_m[mid] == pytest.approx(JOINT["stress_joint_length_m"] / 2.0)
    assert r.joint_bending_stress_pa[mid] == pytest.approx(s_mid, rel=1e-3)


def test_weight_and_tension_include_the_joint_steel():
    from scipy.integrate import quad

    r = screen_ttr_tapered_stress_joint(**CASE, **JOINT)
    lj, tj = JOINT["stress_joint_length_m"], JOINT["stress_joint_base_wall_thickness_m"]
    joint_w = quad(lambda z: _ws(z, lj, tj), 0.0, lj)[0]
    total = joint_w + _ws(lj, lj, tj) * (CASE["length_m"] - lj)
    assert r.total_submerged_weight_n == pytest.approx(total, rel=1e-12)
    assert r.top_tension_n == pytest.approx(1.4 * total, rel=1e-12)
    assert r.base_tension_n == pytest.approx(0.4 * total, rel=1e-12)
    assert r.tension_factor == pytest.approx(1.4, rel=1e-12)


def test_section_stress_is_moment_over_section_modulus():
    r = screen_ttr_tapered_stress_joint(**CASE, **JOINT)
    od = r.joint_outer_diameter_m
    i = math.pi / 64.0 * (od**4 - BORE**4)
    np.testing.assert_allclose(r.joint_bending_stress_pa, r.joint_bending_moment_nm * (od / 2.0) / i,
                               rtol=1e-12)
    assert od[0] == pytest.approx(BORE + 2 * 0.050)
    assert od[-1] == pytest.approx(OD)
    k = int(np.argmax(np.abs(r.joint_bending_stress_pa)))
    assert r.peak_joint_bending_stress_pa == pytest.approx(abs(r.joint_bending_stress_pa[k]))
    assert r.peak_joint_bending_stress_location_m == pytest.approx(r.joint_z_m[k])


def test_thicker_base_carries_more_moment():
    moments = [abs(screen_ttr_tapered_stress_joint(
        **CASE, stress_joint_length_m=15.0, stress_joint_base_wall_thickness_m=t).base_moment_nm)
        for t in (WT, 0.035, 0.050, 0.065)]
    assert moments == sorted(moments)


def test_gaps_name_axial_and_pressure_stresses():
    r = screen_ttr_tapered_stress_joint(**CASE, **JOINT)
    text = " ".join(r.not_established)
    assert "Pressure" in text and "axial" in text
    assert not any("both ends are pinned" in s for s in r.not_established)


@pytest.mark.parametrize("bad", [
    dict(stress_joint_length_m=0.0, stress_joint_base_wall_thickness_m=0.05),
    dict(stress_joint_length_m=1500.0, stress_joint_base_wall_thickness_m=0.05),
    dict(stress_joint_length_m=15.0, stress_joint_base_wall_thickness_m=0.01),
    dict(stress_joint_length_m=math.nan, stress_joint_base_wall_thickness_m=0.05),
])
def test_bad_joint_is_refused(bad):
    with pytest.raises(ValueError):
        screen_ttr_tapered_stress_joint(**CASE, **bad)
