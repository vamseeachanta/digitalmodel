"""#7292: stress joint at the wellhead as a rotational spring in the TTR screen.

The lower boundary condition ``EI y''(0) = k_theta y'(0)`` replaces the pinned
end (``k_theta = 0``); ``k_theta = inf`` clamps the base (``y'(0) = 0``).

Comparator: an independent ``scipy.integrate.solve_bvp`` solution of
``EI y'''' - (T y')' = w`` with ``T(z) = Tb + q z``, written here without
importing the code under test. All inputs are synthetic screening values
(assumed), SI units.
"""
from __future__ import annotations

import datetime
import math

import numpy as np
import pytest

from digitalmodel.drilling_riser.riser_response_base_spring import (
    _fd_solve_base_spring,
    solve_static_response_base_spring,
)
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


# Synthetic case with the upper angle above the default warning threshold.
SPRING = dict(
    length_m=1000, top_offset_m=300, tension_n=1_200_000, bottom_tension_n=800_000,
    ei_nm2=100_000_000, line_load_n_per_m=100, base_rotational_stiffness_nm_per_rad=100_000_000,
)
BAD_SCALARS = (
    True, np.bool_(False), np.ma.masked, np.ma.array(3, mask=True), math.nan,
    None, datetime.timedelta(days=3), np.timedelta64(3, "D"), datetime.datetime(2026, 1, 1),
    np.datetime64("2026-01-01"), 1 + 0j, np.complex128(3), "3", "bad",
)


@pytest.mark.parametrize("name", ["small_angle_limit_deg", "top_offset_m", "line_load_n_per_m"])
def test_nan_cannot_hide_angle_warning(name):
    response, _ = solve_static_response_base_spring(**SPRING)
    assert response.angle_upper_deg > 10
    assert response.small_angle_exceeded and response.notes
    with pytest.raises(ValueError, match=name):
        solve_static_response_base_spring(**dict(SPRING, **{name: math.nan}))


def test_spring_input_domains():
    for name in (*SPRING, "small_angle_limit_deg", "n_nodes"):
        for bad in BAD_SCALARS:
            with pytest.raises((TypeError, ValueError), match=name):
                solve_static_response_base_spring(**dict(SPRING, **{name: bad}))
    for name, values in {
        "small_angle_limit_deg": (0, 90, -1, math.inf),
        "length_m": (0, math.inf), "ei_nm2": (-1, math.inf),
        "tension_n": (0, math.inf), "bottom_tension_n": (0, 1_200_001),
        "line_load_n_per_m": (-math.inf,), "top_offset_m": (math.inf,),
        "base_rotational_stiffness_nm_per_rad": (-1, -math.inf),
        "n_nodes": (2, 3.5, math.inf),
    }.items():
        for bad in values:
            with pytest.raises(ValueError, match=name):
                solve_static_response_base_spring(**dict(SPRING, **{name: bad}))


def test_grid_inputs_refuse_invalid_scalars():
    grid = dict(L=1000, X=300, tb=800_000, q=400, EI=1e8, w=100, n=400, k_theta=1e8)
    for name in grid:
        for bad in BAD_SCALARS:
            with pytest.raises((ValueError, TypeError), match=name):
                _fd_solve_base_spring(**dict(grid, **{name: bad}))


@pytest.mark.parametrize("k", [1e25, 1e308])
def test_large_finite_stiffness_obeys_moment_law(k):
    result = screen_ttr(**CASE, base_rotational_stiffness_nm_per_rad=k)
    _, clamped_moment = _bvp(math.inf, result.top_tension_n, result.base_tension_n)
    assert result.base_moment_nm == pytest.approx(clamped_moment, rel=1e-4)
    assert k * result.response.angle_lower_rad == pytest.approx(result.base_moment_nm, rel=1e-12)
    # Reverse the signed loads in a direct call. Multiplication avoids an
    # absolute tolerance that would also accept a zero angle at large k.
    response, moment = solve_static_response_base_spring(
        length_m=CASE["length_m"], top_offset_m=-CASE["top_offset_m"],
        tension_n=result.top_tension_n, bottom_tension_n=result.base_tension_n,
        ei_nm2=_ei(), line_load_n_per_m=-CASE["current_load_n_per_m"],
        base_rotational_stiffness_nm_per_rad=k,
    )
    assert moment == pytest.approx(-clamped_moment, rel=1e-4)
    assert k * response.angle_lower_rad == pytest.approx(moment, rel=1e-12)


def test_zero_stiffness_near_uniform_tension_matches_pinned_screen():
    case = dict(CASE, wall_thickness_m=0.00922492, inner_strings=(), contents_density_kg_m3=0,
                tension_factor=None, top_tension_n=np.int64(1_000_000), n_nodes=np.int32(3))
    pinned = screen_ttr(**case)
    zero = screen_ttr(**case, base_rotational_stiffness_nm_per_rad=np.uint64(0))
    assert zero.not_established == pinned.not_established
    assert zero.base_moment_nm == 0
    assert zero.response.angle_lower_rad == pinned.response.angle_lower_rad
    np.testing.assert_array_equal(zero.response.deflection_m, pinned.response.deflection_m)
    with pytest.raises(ValueError, match="varies"):
        screen_ttr(**case, base_rotational_stiffness_nm_per_rad=1e8)


@pytest.mark.parametrize("bottom", [1_000_000, 999_999.5])
def test_direct_pin_before_tension_cutoff(bottom):
    case = dict(SPRING, tension_n=np.int64(1_000_000), bottom_tension_n=bottom,
                n_nodes=np.uint32(3), small_angle_limit_deg=np.int32(5))
    response, moment = solve_static_response_base_spring(
        **dict(case, base_rotational_stiffness_nm_per_rad=np.int64(0)))
    # Closed-form pinned slope at the mean tension used below the cutoff.
    tension = (case["tension_n"] + bottom) / 2
    length = case["length_m"]
    scale = math.sqrt(case["ei_nm2"] / tension)
    expected = case["top_offset_m"] / length + case["line_load_n_per_m"] / tension * (
        length / 2 - scale * math.tanh(length / (2 * scale)))
    assert response.angle_lower_rad == pytest.approx(expected, rel=1e-12)
    assert moment == 0 and response.small_angle_limit_deg == 5
    np.testing.assert_array_equal(response.z_m, [0, 500, 1000])
    with pytest.raises(ValueError, match="varies"):
        solve_static_response_base_spring(**case)
    solve_static_response_base_spring(**dict(case, bottom_tension_n=999_999))


def test_zero_stiffness_checks_inputs_before_returning_pinned_result():
    case = dict(CASE, base_rotational_stiffness_nm_per_rad=0)
    for column in (0, 1):
        pairs = np.ma.array([[0.11, 0.006], [0.08, 0.005]])
        pairs[:, column] = np.ma.masked
        for missing in (pairs, pairs.filled(np.nan)):
            with pytest.raises(ValueError, match="inner_strings"):
                screen_ttr(**dict(case, inner_strings=missing))
    for name in ("top_offset_m", "current_load_n_per_m", "n_nodes", "base_rotational_stiffness_nm_per_rad"):
        for bad in BAD_SCALARS:
            if bad is None and name == "base_rotational_stiffness_nm_per_rad":
                continue  # The screen treats None as an omitted spring.
            with pytest.raises((TypeError, ValueError), match=name):
                screen_ttr(**dict(case, **{name: bad}))
    assert screen_ttr(**case).not_established == screen_ttr(**CASE).not_established
