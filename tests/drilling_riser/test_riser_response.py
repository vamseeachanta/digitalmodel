"""#1281a: static tensioned beam-column riser-response model.

Test oracles are the closed-form solution of ``EI y'''' - T y'' = w`` with pinned
(moment-free) flex-joint ends, y(0)=0, y(L)=offset:

  * no offset, no current  -> zero deflection / angle / moment
  * offset, no current      -> rigid tilt y = X z/L; both flex-joint angles = X/L
                               (rad); ZERO bending moment (pinned-pinned tension member)
  * current, no offset      -> nonzero angles + interior bending moment
  * monotonicity            -> angle increases with offset; angle AND peak moment
                               increase with current (the anti-degeneracy guard)
"""
from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.drilling_riser.riser_response import (
    RiserResponse,
    solve_static_response,
)

# A representative highly-tensioned 21" drilling riser (SI, synthetic screening values).
_BASE = dict(
    length_m=1500.0,
    tension_n=3.0e6,          # ~674 kip effective tension
    ei_nm2=2.5e9,             # E*I for a 21" x 1" steel section, order of magnitude
    n_nodes=201,
)


def _drag_load_n_per_m(current_speed_mps: float, diameter_m: float = 0.5334) -> float:
    """Static current drag per unit length: w = 1/2 rho Cd D U^2 (SI)."""
    rho_sw, cd = 1025.0, 1.2
    return 0.5 * rho_sw * cd * diameter_m * current_speed_mps**2


# -- oracle 1: quiescent -> zero everything ------------------------------------


def test_no_offset_no_current_is_zero():
    r = solve_static_response(top_offset_m=0.0, current_load_n_per_m=0.0, **_BASE, constant_tension=True)
    assert isinstance(r, RiserResponse)
    assert r.angle_lower_rad == pytest.approx(0.0, abs=1e-12)
    assert r.angle_upper_rad == pytest.approx(0.0, abs=1e-12)
    assert np.allclose(r.deflection_m, 0.0, atol=1e-9)
    assert np.max(np.abs(r.bending_moment_nm)) == pytest.approx(0.0, abs=1e-3)


# -- oracle 2: pure offset -> rigid tilt, no bending ---------------------------


def test_pure_offset_is_rigid_tilt_no_moment():
    offset = 30.0  # m (2% of 1500 m WD)
    r = solve_static_response(top_offset_m=offset, current_load_n_per_m=0.0, **_BASE, constant_tension=True)
    expected_slope = offset / _BASE["length_m"]
    # both flex joints rotate by X/L; deflection is a straight line X z/L
    assert r.angle_lower_rad == pytest.approx(expected_slope, rel=1e-6)
    assert r.angle_upper_rad == pytest.approx(expected_slope, rel=1e-6)
    line = expected_slope * r.z_m
    assert np.allclose(r.deflection_m, line, atol=1e-6)
    # a pinned-pinned tensioned member under pure end offset carries NO moment
    assert np.max(np.abs(r.bending_moment_nm)) == pytest.approx(0.0, abs=1.0)


# -- oracle 3: pure current -> angles + interior moment ------------------------


def test_pure_current_bends_the_riser():
    w = _drag_load_n_per_m(1.0)  # 1 m/s surface-equivalent uniform current
    r = solve_static_response(top_offset_m=0.0, current_load_n_per_m=w, **_BASE, constant_tension=True)
    # cable-limit lower-joint angle ~ w L / (2 T); sign nonzero, small-angle
    approx_cable = w * _BASE["length_m"] / (2.0 * _BASE["tension_n"])
    assert r.angle_lower_rad == pytest.approx(approx_cable, rel=0.05)
    # moment is zero at the pinned ends, nonzero in the interior
    assert abs(r.bending_moment_nm[0]) == pytest.approx(0.0, abs=1.0)
    assert abs(r.bending_moment_nm[-1]) == pytest.approx(0.0, abs=1.0)
    assert np.max(np.abs(r.bending_moment_nm)) > 0.0


# -- oracle 4: monotonicity (the anti-degeneracy guard) ------------------------


def test_angle_increases_with_offset():
    a = solve_static_response(top_offset_m=15.0, current_load_n_per_m=0.0, **_BASE, constant_tension=True)
    b = solve_static_response(top_offset_m=45.0, current_load_n_per_m=0.0, **_BASE, constant_tension=True)
    assert b.angle_lower_rad > a.angle_lower_rad > 0.0


def test_angle_and_moment_increase_with_current():
    a = solve_static_response(
        top_offset_m=20.0, current_load_n_per_m=_drag_load_n_per_m(0.5), **_BASE, constant_tension=True
    )
    b = solve_static_response(
        top_offset_m=20.0, current_load_n_per_m=_drag_load_n_per_m(1.5), **_BASE, constant_tension=True
    )
    assert b.max_bending_moment_nm > a.max_bending_moment_nm > 0.0
    assert abs(b.angle_lower_rad) > abs(a.angle_lower_rad)


# -- degrees convenience + shape ----------------------------------------------


def test_degrees_and_grid_shape():
    r = solve_static_response(top_offset_m=30.0, current_load_n_per_m=_drag_load_n_per_m(1.0), **_BASE, constant_tension=True)
    assert r.angle_lower_deg == pytest.approx(math.degrees(r.angle_lower_rad))
    assert r.z_m.shape == r.deflection_m.shape == r.bending_moment_nm.shape
    assert r.z_m[0] == 0.0 and r.z_m[-1] == pytest.approx(_BASE["length_m"])


# -- lower-flex-joint shear (feeds the conductor model, #1345) -----------------


def test_shear_lower_matches_closed_form():
    X, w = 30.0, _drag_load_n_per_m(1.0)
    r = solve_static_response(top_offset_m=X, current_load_n_per_m=w, **_BASE, constant_tension=True)
    expected = _BASE["tension_n"] * X / _BASE["length_m"] + w * _BASE["length_m"] / 2.0
    assert r.shear_lower_n == pytest.approx(expected, rel=1e-9)


def test_shear_lower_rises_with_offset_and_current():
    base = solve_static_response(top_offset_m=15.0, current_load_n_per_m=_drag_load_n_per_m(0.5), **_BASE, constant_tension=True)
    more_offset = solve_static_response(top_offset_m=45.0, current_load_n_per_m=_drag_load_n_per_m(0.5), **_BASE, constant_tension=True)
    more_current = solve_static_response(top_offset_m=15.0, current_load_n_per_m=_drag_load_n_per_m(1.5), **_BASE, constant_tension=True)
    assert more_offset.shear_lower_n > base.shear_lower_n > 0.0
    assert more_current.shear_lower_n > base.shear_lower_n


# -- tension varying along the riser (#4860) -----------------------------------
#
# Oracles: (1) the taut-string hand calculation for T(z) = Tb + q z,
# T y' = C - w z with C = [X + w (L/q - Tb ln(Tt/Tb)/q^2)] q / ln(Tt/Tb), the
# limit of the beam as EI -> 0; (2) the constant-tension closed form as q -> 0;
# (3) an independent scipy.integrate.solve_bvp solution of
# EI y'''' - (T y')' = w with pinned ends.


def test_varying_tension_string_limit_hand_calculation():
    # L = 1000 m, X = 20 m, Tt = 3 MN, Tb = 1 MN, w = 100 N/m, EI = 1e5 N.m2.
    # q = 2000 N/m; ln(3) = 1.0986123
    # C = [20 + 100 (0.5 - 1e6 x 1.0986123 / 4e6)] x 2000 / 1.0986123
    #   = [20 + 100 x 0.2253469] x 1820.478 = 42.53469 x 1820.478 = 77433.5 N
    # string lower slope C/Tb = 0.0774335 rad.
    # Pinned-end bending layer at the bottom: slope term y''(0)/k0 with
    # y''(0) = -(q C + w Tb)/Tb^2 = -(2000 x 77433.5 + 100 x 1e6)/1e12
    #        = -2.5487e-4 1/m and k0 = sqrt(Tb/EI) = 3.1623 1/m: -8.06e-5 rad.
    # Lower slope = 0.0774335 - 0.0000806 = 0.0773529 rad = 4.4320 deg.
    r = solve_static_response(
        length_m=1000.0, top_offset_m=20.0, tension_n=3.0e6, bottom_tension_n=1.0e6,
        ei_nm2=1.0e5, current_load_n_per_m=100.0,
    )
    assert r.angle_lower_rad == pytest.approx(0.0773529, rel=2e-5)
    assert r.angle_lower_deg == pytest.approx(4.4320, abs=5e-4)
    # upper slope (C - w L)/Tt = (77433.5 - 100000)/3e6 = -0.0075222 rad
    assert r.angle_upper_rad == pytest.approx(-0.0075222, rel=2e-3)


def test_varying_tension_tends_to_constant_closed_form():
    w = _drag_load_n_per_m(1.0)
    const = solve_static_response(top_offset_m=30.0, current_load_n_per_m=w, **_BASE, constant_tension=True)
    near = solve_static_response(
        top_offset_m=30.0, current_load_n_per_m=w,
        **{**_BASE, "tension_n": 3.0e6 * (1 + 5e-5)}, bottom_tension_n=3.0e6 * (1 - 5e-5),
    )
    assert near.angle_lower_rad == pytest.approx(const.angle_lower_rad, rel=1e-4)
    assert near.angle_upper_rad == pytest.approx(const.angle_upper_rad, rel=1e-4)
    assert near.max_bending_moment_nm == pytest.approx(const.max_bending_moment_nm, rel=1e-3)
    assert near.shear_lower_n == pytest.approx(const.shear_lower_n, rel=1e-4)


def _bvp_reference(L, X, tt, tb, ei, w):
    from scipy.integrate import solve_bvp

    q = (tt - tb) / L

    def rhs(z, y):  # EI y'''' = w + T y'' + q y'
        return np.vstack([y[1], y[2], y[3], (w + (tb + q * z) * y[2] + q * y[1]) / ei])

    def bc(a, b):
        return np.array([a[0], a[2], b[0] - X, b[2]])

    z = np.concatenate([np.linspace(0, 200, 400), np.linspace(200, L - 200, 400)[1:-1],
                        np.linspace(L - 200, L, 400)])  # fine near both bending layers
    guess = np.zeros((4, z.size))
    guess[0], guess[1] = X * z / L, X / L
    sol = solve_bvp(rhs, bc, z, guess, tol=1e-8, max_nodes=200000)
    assert sol.success, sol.message
    zz = np.linspace(0, L, 4001)
    return sol.sol(0.0)[1], sol.sol(L)[1], float(np.max(np.abs(ei * sol.sol(zz)[2])))


@pytest.mark.parametrize("case", [
    dict(L=1500.0, X=30.0, tt=3.0e6, tb=1.0e6, ei=2.5e9, w=300.0),
    dict(L=762.0, X=15.24, tt=3.2417e6, tb=0.8391e6, ei=4.0e8, w=82.0),
    dict(L=2500.0, X=50.0, tt=6.0e6, tb=0.8e6, ei=1.2e9, w=150.0),
])
def test_varying_tension_matches_independent_bvp_solution(case):
    lower, upper, m_max = _bvp_reference(case["L"], case["X"], case["tt"], case["tb"], case["ei"], case["w"])
    r = solve_static_response(
        length_m=case["L"], top_offset_m=case["X"], tension_n=case["tt"], bottom_tension_n=case["tb"],
        ei_nm2=case["ei"], current_load_n_per_m=case["w"],
    )
    assert r.angle_lower_rad == pytest.approx(lower, rel=1e-4)
    assert r.angle_upper_rad == pytest.approx(upper, rel=1e-4, abs=1e-6)
    assert r.max_bending_moment_nm == pytest.approx(m_max, rel=5e-3)
    assert r.tension_n[0] == pytest.approx(case["tb"]) and r.tension_n[-1] == pytest.approx(case["tt"])


def test_constant_mid_tension_understates_lower_angle():
    # 1500 m, top 3 MN, bottom 1 MN: the mid-length constant tension (2 MN)
    # gives a lower angle well below the varying-tension value (unsafe side).
    # Constant T = 2 MN closed form: k = sqrt(2e6/2.5e9) = 0.028284 1/m,
    # X/L + (w/T)(L/2 - tanh(kL/2)/k) = 0.02 + 1.5e-4 x (750 - 35.355)
    # = 0.127197 rad = 7.288 deg.
    kw = dict(length_m=1500.0, top_offset_m=30.0, ei_nm2=2.5e9, current_load_n_per_m=300.0)
    mid = solve_static_response(tension_n=2.0e6, **kw, constant_tension=True)
    varying = solve_static_response(tension_n=3.0e6, bottom_tension_n=1.0e6, **kw)
    assert mid.angle_lower_deg == pytest.approx(7.288, abs=0.001)
    assert varying.angle_lower_deg == pytest.approx(11.194, abs=0.002)  # solve_bvp: 11.194036


def test_small_angle_limit_flag():
    kw = dict(length_m=1500.0, top_offset_m=30.0, ei_nm2=2.5e9, current_load_n_per_m=300.0)
    assert solve_static_response(tension_n=3.0e6, bottom_tension_n=1.0e6, **kw).small_angle_exceeded
    assert not solve_static_response(tension_n=3.0e6, **kw, constant_tension=True).small_angle_exceeded
    tight = solve_static_response(tension_n=3.0e6, small_angle_limit_deg=1.0, **kw, constant_tension=True)
    assert tight.small_angle_limit_deg == 1.0 and tight.small_angle_exceeded


@pytest.mark.parametrize("bottom", [0.0, -1.0, 3.5e6, float("nan")])
def test_bottom_tension_must_be_positive_and_not_above_top(bottom):
    with pytest.raises(ValueError, match="bottom_tension_n"):
        solve_static_response(top_offset_m=0.0, current_load_n_per_m=0.0, bottom_tension_n=bottom, **_BASE)


def test_varying_tension_moment_is_zero_at_pinned_ends_and_peak_keeps_its_coordinate():
    """PR #5294 review: the fine-grid peak must not overwrite an end node.

    Inputs of the string-limit hand check: the peak lies near z = 2 m, between
    the z = 0 and z = 5 m output nodes.
    """
    r = solve_static_response(
        length_m=1000.0, top_offset_m=20.0, tension_n=3.0e6, bottom_tension_n=1.0e6,
        ei_nm2=1.0e5, current_load_n_per_m=100.0,
    )
    assert r.bending_moment_nm[0] == pytest.approx(0.0, abs=1e-9)
    assert r.bending_moment_nm[-1] == pytest.approx(0.0, abs=1e-9)
    assert 0.0 < r.peak_location_m < r.z_m[1]
    assert r.max_bending_moment_nm == pytest.approx(abs(r.peak_bending_moment_nm))
    assert r.max_bending_moment_nm > float(np.max(np.abs(r.bending_moment_nm)))
