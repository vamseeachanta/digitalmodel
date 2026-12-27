"""#7292: the spring keel guide of the bridge converges to the rigid keel-guide screen.

The bridge writes the spar keel guide as linear links of lateral stiffness K
on a riser line that runs on to the tensioner. The screen holds the riser
rigidly at the host offset at the keel, with the lower span pinned there.

Comparators, written here without importing the code under test:

* :func:`digitalmodel.subsea.riser.ttr_keel.screen_ttr_keel_guide` (the rigid
  screen) for the hinged keel joint as K grows;
* an independent two-span ``scipy.integrate.solve_bvp`` solution of
  ``EI y'''' - (T y')' = w`` for the continuous line over a rigid keel support;
* horizontal equilibrium of the whole riser.

Inputs are the synthetic screening values (assumed) of the other #7292 keel
tests, SI units. No OrcaFlex licence is used.
"""
from __future__ import annotations

import math

import numpy as np
import pytest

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


def _rigid():
    return screen_ttr_keel_guide(**CASE)


def _spring(k, joint, h=1.0):
    r = _rigid()
    return solve_ttr_keel_spring(
        length_m=L, keel_elevation_m=ZK, ei_nm2=EI, base_tension_n=r.span.base_tension_n,
        submerged_weight_n_per_m=r.span.submerged_weight_n_per_m, top_offset_m=X,
        current_load_n_per_m=W, keel_stiffness_n_per_m=k, keel_joint=joint,
        element_length_m=h)


def _bvp_continuous_rigid():
    """Keel force and keel moment of the continuous line over a rigid keel support."""
    from scipy.integrate import solve_bvp

    r = _rigid()
    tb, q = r.span.base_tension_n, r.span.submerged_weight_n_per_m
    spans = ((0.0, ZK, W), (ZK, L - ZK, 0.0))

    def rhs(s, y):
        out = []
        for i, (z0, ln, w) in enumerate(spans):
            yi = y[4 * i:4 * i + 4]
            t = tb + q * (z0 + ln * s)
            # derivatives in s: d/ds = ln d/dz; states are y, y', y'', y''' in z
            out += [ln * yi[1], ln * yi[2], ln * yi[3], ln * (w + t * yi[2] + q * yi[1]) / EI]
        return np.vstack(out)

    def bc(a, b):
        return np.array([a[0], a[2], b[0] - X, a[4] - X, a[5] - b[1], a[6] - b[2],
                         b[4] - X, b[6]])

    s = np.unique(np.concatenate([np.linspace(0, 0.05, 2000), np.linspace(0.05, 0.95, 400),
                                  np.linspace(0.95, 1.0, 2000)]))
    guess = np.zeros((8, s.size))
    guess[0], guess[1], guess[4] = X * s, X / ZK, X
    sol = solve_bvp(rhs, bc, s, guess, tol=1e-8, max_nodes=600000)
    assert sol.success, sol.message
    lo, up = sol.sol(1.0)[:4], sol.sol(0.0)[4:]
    tk = tb + q * ZK
    # guide force = jump in the lateral force T y' - EI y''' across the keel
    force = (tk * lo[1] - EI * lo[3]) - (tk * up[1] - EI * up[3])
    return float(force), float(EI * lo[2])


def test_hinged_spring_guide_converges_to_the_rigid_screen():
    rigid = _rigid().keel_contact_force_n
    errors = []
    for k in (1.0e6, 1.0e7, 1.0e8, 1.0e12):
        s = _spring(k, "hinge")
        assert s.keel_moment_nm == 0.0
        assert s.keel_gap_m == pytest.approx(s.keel_force_n / k, rel=1e-12)
        errors.append(abs(s.keel_force_n - rigid) / abs(rigid))
    # error falls about tenfold per decade of stiffness (first order in 1/K)
    assert errors[1] < errors[0] and errors[2] < errors[1]
    assert errors[1] / errors[2] == pytest.approx(10.0, rel=0.2)
    assert errors[3] < 1e-5


@pytest.mark.parametrize("h", [0.1, 0.05])
def test_finite_hinged_guide_preserves_upper_span_response_on_refinement(h):
    # Independent two-span BVP for these assumed inputs (#8250 review).
    # Zero keel moments, continuous displacement, shear jump K (X - y_k).
    s = _spring(1e8, "hinge", h=h)
    assert s.tensioner_reaction_n == pytest.approx(1.765946, rel=1e-5)
    assert s.keel_angle_upper_rad == pytest.approx(7.909771e-7, rel=1e-5)


def test_hinged_keel_angle_matches_the_rigid_screen():
    s = _spring(1.0e12, "hinge")
    assert s.keel_angle_lower_rad == pytest.approx(_rigid().keel_angle_rad, rel=1e-5)
    # above a free joint the riser rides vertical at the host offset
    assert abs(s.keel_angle_upper_rad) < 1e-9


def test_continuous_line_over_rigid_support_matches_two_span_bvp():
    force, moment = _bvp_continuous_rigid()
    s = _spring(1.0e12, "continuous", h=0.5)
    assert s.keel_force_n == pytest.approx(force, rel=1e-4)
    assert s.keel_moment_nm == pytest.approx(moment, rel=1e-3)
    assert s.keel_angle_lower_rad == pytest.approx(s.keel_angle_upper_rad, rel=1e-12)


def test_continuous_line_carries_a_keel_moment_the_rigid_screen_leaves_out():
    s = _spring(1.0e12, "continuous")
    rigid = _rigid()
    assert abs(s.keel_moment_nm) > 0.0
    # the continuous line takes more guide force than the free joint
    assert abs(s.keel_force_n) > abs(rigid.keel_contact_force_n)


def test_mesh_convergence_of_the_continuous_keel_moment():
    coarse, fine = _spring(1.0e9, "continuous", h=1.0), _spring(1.0e9, "continuous", h=0.5)
    assert fine.keel_moment_nm == pytest.approx(coarse.keel_moment_nm, rel=1e-3)
    assert fine.keel_force_n == pytest.approx(coarse.keel_force_n, rel=1e-6)


@pytest.mark.parametrize("joint", ["hinge", "continuous"])
def test_horizontal_equilibrium_of_the_whole_riser(joint):
    s = _spring(1.0e7, joint)
    total = s.wellhead_reaction_n + s.tensioner_reaction_n + s.keel_force_n + W * ZK
    assert abs(total) < 1e-6 * W * ZK


@pytest.mark.parametrize("kw, err", [
    ({"keel_joint": "pinned"}, ValueError),
    ({"keel_elevation_m": L}, ValueError),
    ({"keel_stiffness_n_per_m": 0.0}, ValueError),
    ({"element_length_m": True}, TypeError),
])
def test_inputs_are_checked(kw, err):
    r = _rigid()
    args = dict(length_m=L, keel_elevation_m=ZK, ei_nm2=EI, base_tension_n=r.span.base_tension_n,
                submerged_weight_n_per_m=r.span.submerged_weight_n_per_m, top_offset_m=X,
                current_load_n_per_m=W, keel_stiffness_n_per_m=1e7, keel_joint="hinge",
                element_length_m=1.0)
    with pytest.raises(err):
        solve_ttr_keel_spring(**{**args, **kw})
