"""#7292: stress joint at the wellhead as a rotational spring in the TTR screen.

The lower boundary condition ``EI y''(0) = k_theta y'(0)`` replaces the pinned
end (``k_theta = 0``); ``k_theta = inf`` clamps the base (``y'(0) = 0``).

Comparator: an independent ``scipy.integrate.solve_bvp`` solution of
``EI y'''' - (T y')' = w`` with ``T(z) = Tb + q z``, written here without
importing the code under test. All inputs are synthetic screening values
(assumed), SI units.
"""
from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.subsea.riser.ttr_screening import screen_ttr

G = 9.80665
OD, WT = 0.27305, 0.020244  # generic 10.75 in x 0.797 in casing class, assumed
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


def _ei() -> float:
    bore = OD - 2.0 * WT
    return E * math.pi / 64.0 * (OD**4 - bore**4)


def _bvp(k_theta: float, tt: float, tb: float):
    """Lower angle and base moment from solve_bvp; k_theta = inf clamps the base."""
    from scipy.integrate import solve_bvp

    L, X, w, ei = CASE["length_m"], CASE["top_offset_m"], CASE["current_load_n_per_m"], _ei()
    q = (tt - tb) / L

    def rhs(z, y):  # EI y'''' = w + T y'' + q y'
        return np.vstack([y[1], y[2], y[3], (w + (tb + q * z) * y[2] + q * y[1]) / ei])

    def bc(a, b):
        lower = a[1] if math.isinf(k_theta) else ei * a[2] - k_theta * a[1]
        return np.array([a[0], lower, b[0] - X, b[2]])

    z = np.concatenate([np.linspace(0, 60, 1200), np.linspace(60, L - 60, 600)[1:-1],
                        np.linspace(L - 60, L, 1200)])
    guess = np.zeros((4, z.size))
    guess[0], guess[1] = X * z / L, X / L
    sol = solve_bvp(rhs, bc, z, guess, tol=1e-8, max_nodes=400000)
    assert sol.success, sol.message
    s0 = sol.sol(0.0)
    return float(s0[1]), float(ei * s0[2])


def test_zero_stiffness_is_the_pinned_screen():
    pinned = screen_ttr(**CASE)
    spring = screen_ttr(**CASE, base_rotational_stiffness_nm_per_rad=0.0)
    assert spring.response.angle_lower_rad == pytest.approx(pinned.response.angle_lower_rad, rel=1e-12)
    assert spring.base_moment_nm == 0.0
    assert pinned.base_moment_nm == 0.0
    assert pinned.base_rotational_stiffness_nm_per_rad == 0.0


@pytest.mark.parametrize("k_theta", [2.0e6, 2.0e7, 2.0e8])
def test_rotational_spring_matches_independent_bvp(k_theta):
    r = screen_ttr(**CASE, base_rotational_stiffness_nm_per_rad=k_theta)
    lower, m0 = _bvp(k_theta, r.top_tension_n, r.base_tension_n)
    assert r.response.angle_lower_rad == pytest.approx(lower, rel=1e-4)
    assert r.base_moment_nm == pytest.approx(m0, rel=1e-4)
    assert r.base_moment_nm == pytest.approx(k_theta * r.response.angle_lower_rad, rel=1e-12)
    assert r.response.bending_moment_nm[0] == pytest.approx(r.base_moment_nm, rel=1e-3)


def test_clamped_base_matches_independent_bvp():
    r = screen_ttr(**CASE, base_rotational_stiffness_nm_per_rad=math.inf)
    lower, m0 = _bvp(math.inf, r.top_tension_n, r.base_tension_n)
    assert r.response.angle_lower_rad == 0.0
    assert abs(lower) < 1e-9
    assert r.base_moment_nm == pytest.approx(m0, rel=1e-4)


def test_base_moment_grows_with_stiffness_and_angle_falls():
    rs = [screen_ttr(**CASE, base_rotational_stiffness_nm_per_rad=k) for k in (0.0, 2e6, 2e7, 2e8, math.inf)]
    angles = [abs(r.response.angle_lower_rad) for r in rs]
    moments = [abs(r.base_moment_nm) for r in rs]
    assert angles == sorted(angles, reverse=True)
    assert moments == sorted(moments)


def test_gap_statement_follows_the_base_model():
    pinned = screen_ttr(**CASE)
    spring = screen_ttr(**CASE, base_rotational_stiffness_nm_per_rad=2e7)
    assert any("both ends are pinned" in s for s in pinned.not_established)
    assert not any("both ends are pinned" in s for s in spring.not_established)
    assert any("taper" in s for s in spring.not_established)


@pytest.mark.parametrize("bad", [-1.0, math.nan])
def test_bad_stiffness_is_refused(bad):
    with pytest.raises(ValueError):
        screen_ttr(**CASE, base_rotational_stiffness_nm_per_rad=bad)
