"""#7292: keel guide of a spar as a lateral support in the TTR static screen.

The riser spans from the wellhead (z = 0) to the keel guide (z = z_k), where the
hull holds it at the host offset X; above the keel it rides vertical in the
hull. The keel guide carries the lateral contact force
``H = T_k y'(z_k) - EI y'''(z_k)`` of the lower span.

Comparators, written here without importing the code under test:

* an independent ``scipy.integrate.solve_bvp`` solution of
  ``EI y'''' - (T y')' = w`` with ``T(z) = Tb + q z`` on the lower span;
* horizontal equilibrium of the lower span with the wellhead reaction;
* the taut-string limit ``T y' = C - w z`` of a riser whose bending length is
  short against the span.

All inputs are synthetic screening values (assumed), SI units.
"""
from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.subsea.riser.ttr_keel import screen_ttr_keel_guide

G = 9.80665
OD, WT = 0.27305, 0.020244  # generic 10.75 in x 0.797 in casing class, assumed
E = 207.0e9
CASE = dict(
    length_m=1500.0,
    keel_elevation_m=1350.0,
    outer_diameter_m=OD,
    wall_thickness_m=WT,
    inner_strings=((0.1143, 0.00688),),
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


def _bvp(zk: float, tk: float, tb: float, X: float, w: float, k_theta: float = 0.0):
    """Keel angle, keel contact force and signed base shear by solve_bvp."""
    from scipy.integrate import solve_bvp

    ei = _ei()
    q = (tk - tb) / zk

    def rhs(z, y):  # EI y'''' = w + T y'' + q y'
        return np.vstack([y[1], y[2], y[3], (w + (tb + q * z) * y[2] + q * y[1]) / ei])

    def bc(a, b):
        lower = a[1] if math.isinf(k_theta) else ei * a[2] - k_theta * a[1]
        return np.array([a[0], lower, b[0] - X, b[2]])

    z = np.concatenate([np.linspace(0, 60, 1200), np.linspace(60, zk - 60, 600)[1:-1],
                        np.linspace(zk - 60, zk, 1200)])
    guess = np.zeros((4, z.size))
    guess[0], guess[1] = X * z / zk, X / zk
    sol = solve_bvp(rhs, bc, z, guess, tol=1e-8, max_nodes=400000)
    assert sol.success, sol.message
    s0, sk = sol.sol(0.0), sol.sol(zk)
    keel_force = tk * sk[1] - ei * sk[3]
    base_shear = ei * s0[3] - tb * s0[1]
    return float(sk[1]), float(keel_force), float(base_shear)


def test_keel_tension_and_full_length_tension_factor():
    r = screen_ttr_keel_guide(**CASE)
    w_s = r.span.submerged_weight_n_per_m
    assert r.tension_factor == pytest.approx(1.4, rel=1e-12)
    assert r.top_tension_n == pytest.approx(1.4 * w_s * 1500.0, rel=1e-12)
    assert r.keel_tension_n == pytest.approx(r.top_tension_n - w_s * 150.0, rel=1e-12)
    assert r.span.base_tension_n == pytest.approx(r.top_tension_n - w_s * 1500.0, rel=1e-9)
    # geometric stroke follows the lower span only: hypot(z_k, X) - z_k
    assert r.span.geometric_stroke_m == pytest.approx(math.hypot(1350.0, 45.0) - 1350.0, rel=1e-12)


@pytest.mark.parametrize("w", [0.0, 40.0, -25.0])
def test_keel_contact_matches_independent_bvp(w):
    r = screen_ttr_keel_guide(**{**CASE, "current_load_n_per_m": w})
    angle, force, base_shear = _bvp(1350.0, r.keel_tension_n, r.span.base_tension_n, 45.0, w)
    assert r.keel_angle_rad == pytest.approx(angle, rel=1e-4)
    assert r.keel_contact_force_n == pytest.approx(force, rel=1e-4)
    # horizontal equilibrium of the lower span: V(z_k) - V(0) = w z_k
    assert -r.keel_contact_force_n - base_shear == pytest.approx(w * 1350.0, abs=1e-3 * abs(force))


@pytest.mark.parametrize("k_theta", [2.0e7, math.inf])
def test_keel_contact_with_wellhead_spring_matches_bvp(k_theta):
    r = screen_ttr_keel_guide(**CASE, base_rotational_stiffness_nm_per_rad=k_theta)
    angle, force, _ = _bvp(1350.0, r.keel_tension_n, r.span.base_tension_n, 45.0, 40.0, k_theta)
    assert r.keel_angle_rad == pytest.approx(angle, rel=1e-4)
    assert r.keel_contact_force_n == pytest.approx(force, rel=1e-4)


def test_taut_string_limit():
    """Bending length sqrt(EI/T) ~ 12 m on a 1350 m span: the string value holds
    within the pinned-end bending-layer term."""
    r = screen_ttr_keel_guide(**CASE)
    tb, tk, zk, X, w = r.span.base_tension_n, r.keel_tension_n, 1350.0, 45.0, 40.0
    q = (tk - tb) / zk
    lg = math.log(tk / tb)
    c = (X + w * (zk / q - tb * lg / q**2)) * q / lg
    assert r.keel_contact_force_n == pytest.approx(c - w * zk, rel=2e-2)


def test_keel_at_the_top_is_the_screen_without_keel():
    from digitalmodel.subsea.riser.ttr_screening import screen_ttr

    case = {k: v for k, v in CASE.items() if k != "keel_elevation_m"}
    full = screen_ttr(**case)
    r = screen_ttr_keel_guide(**{**CASE, "keel_elevation_m": 1500.0})
    assert r.keel_tension_n == pytest.approx(full.top_tension_n, rel=1e-12)
    assert r.keel_angle_rad == pytest.approx(full.response.angle_upper_rad, rel=1e-12)


def test_deeper_keel_raises_contact_force_and_angle():
    """A deeper keel shortens the free span: same offset, steeper span."""
    rs = [screen_ttr_keel_guide(**{**CASE, "keel_elevation_m": zk}) for zk in (1450.0, 1350.0, 1250.0)]
    assert [r.keel_angle_rad for r in rs] == sorted(r.keel_angle_rad for r in rs)
    assert [r.keel_contact_force_n for r in rs] == sorted(r.keel_contact_force_n for r in rs)


def test_gap_statement_names_the_keel_model():
    r = screen_ttr_keel_guide(**CASE)
    assert not any(s.startswith("Keel-joint contact is not established") for s in r.not_established)
    assert any("keel" in s.lower() and "rigid" in s.lower() for s in r.not_established)


@pytest.mark.parametrize("zk", [0.0, -10.0, 1500.1, math.nan])
def test_bad_keel_elevation_is_refused(zk):
    with pytest.raises(ValueError):
        screen_ttr_keel_guide(**{**CASE, "keel_elevation_m": zk})
