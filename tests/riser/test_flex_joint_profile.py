"""Golden cases for the flexible-joint and stress-joint moment profile (#7829).

Inputs and expected values are the synthetic workbook cases of issue #7829,
given in mm, kN, kNm, MPa and deg; the module works in SI (m, N, Pa, rad).
"""

from __future__ import annotations

import math
from datetime import datetime, timedelta

import numpy as np
import pytest

from digitalmodel.riser import flex_joint_profile
from digitalmodel.riser.flex_joint_profile import (
    march_grid,
    static_dynamic_joint_rotation,
    stress_joint_profile,
)

DEG = math.pi / 180.0
KNM_PER_DEG = 1e3 / DEG  # 1 kNm/deg = 57 295.78 N m/rad
STEPS = (0.025, 0.040, 0.060)


def _si(D, t, t_top, L1, L, k):
    """Geometry from mm (and k in 1/mm) to m (and 1/m)."""
    return dict(D=D / 1e3, t=t / 1e3, t_top=t_top / 1e3, L1=L1 / 1e3, L=L / 1e3, k=k * 1e3)


GEOM = {
    1: _si(254, 20, 35, 300, 3000, 0.0),
    2: _si(324, 25, 45, 500, 4000, 1e-6),
    3: _si(254, 22, 40, 400, 2500, 0.0),
}
TENSION = {1: 1500e3, 2: 2500e3, 3: 2000e3}
E = 207000e6
CASE1 = dict(**GEOM[1], E=E, T=TENSION[1], k_fj=30 * KNM_PER_DEG,
             theta=6 * DEG, steps=STEPS)
BAD_VALUES = (
    True, np.bool_(False), np.ma.masked, math.nan, math.inf, None,
    timedelta(days=1), datetime(2026, 1, 1), np.timedelta64(1, "D"),
    np.datetime64("2026-01-01"), 1 + 0j, "1.2 m", "1",
)

LINEAR = [
    # case, k_fj, theta, z_N, K_inf, K_sj, theta_fj, phi_0, M_0, M_L, phi_L, phi_N
    (1, 30, 6, 13080, 97.916847, 117.417558, 4.778979, 1.221021, 143.369357, 67.980585, 0.694284, 0.046890659),
    (2, 50, 8, 13080, 204.104257, 243.991476, 6.639416, 1.360584, 331.970817, 148.686747, 0.728498, 0.104572284),
    # The near-rigid joint needs M_0 / k_fj before rounding the angle to six decimals.
    (3, 1e6, 2, 13060, 117.164143, 142.332852, 284.625193 / 1e6, 1.999715,
     284.625193, 142.947002, 1.220104, 0.052488518),
]


@pytest.mark.parametrize("case", [1, 2, 3])
def test_grid_has_306_nodes_and_hits_taper_ends(case):
    g = GEOM[case]
    z = march_grid(g["L1"], g["L"], STEPS)
    assert len(z) == 306
    assert z[0] == 0.0
    assert any(abs(x - g["L1"]) < 1e-12 for x in z)
    assert any(abs(x - g["L"]) < 1e-12 for x in z)
    assert all(b > a for a, b in zip(z, z[1:]))


@pytest.mark.parametrize("name", ["L1", "L", "steps", "counts"])
def test_grid_refuses_invalid_inputs(name):
    grid = dict(L1=0.3, L=3, steps=STEPS, counts=(80, 121, 104))
    for value in BAD_VALUES:
        if name in ("steps", "counts"):
            value = (*grid[name][:2], value)
        with pytest.raises((TypeError, ValueError), match=name):
            march_grid(**(grid | {name: value}))


def test_grid_requires_vectors_and_integer_counts():
    with pytest.raises(ValueError, match="steps"):
        march_grid(0.3, 3, np.full(3, np.nan))
    with pytest.raises(ValueError, match="steps"):
        march_grid(0.3, 3, np.array(STEPS)[:, None])
    with pytest.raises(ValueError, match="counts"):
        march_grid(0.3, 3, STEPS, counts=(80, 121, 0.5))
    with pytest.raises(ValueError, match="reach"):
        stress_joint_profile(**CASE1, counts=(1, 1, 1))


@pytest.mark.parametrize("row", LINEAR, ids=["case1", "case2", "case3"])
def test_linear_joint_golden(row):
    case, k_fj, theta, z_n, k_inf, k_sj, theta_fj, phi0, m0, m_l, phi_l, phi_n = row
    r = stress_joint_profile(**GEOM[case], E=E, T=TENSION[case], k_fj=k_fj * KNM_PER_DEG,
                             theta=theta * DEG, steps=STEPS)
    assert r.z[-1] * 1e3 == pytest.approx(z_n, rel=1e-9)
    assert r.far_end_stiffness / KNM_PER_DEG == pytest.approx(k_inf, rel=1e-6)
    assert r.stress_joint_stiffness / KNM_PER_DEG == pytest.approx(k_sj, rel=1e-6)
    assert r.joint_rotation / DEG == pytest.approx(theta_fj, rel=1e-6)
    assert r.top_rotation / DEG == pytest.approx(phi0, rel=2e-6)
    assert r.top_moment / 1e3 == pytest.approx(m0, rel=1e-6)
    assert r.moment_at_taper_end / 1e3 == pytest.approx(m_l, rel=1e-6)
    assert r.rotation_at_taper_end / DEG == pytest.approx(phi_l, rel=2e-6)
    assert r.phi[-1] / DEG == pytest.approx(phi_n, rel=1e-4)
    assert r.residual / DEG < 1e-9
    assert len(r.z) == len(r.moment) == len(r.phi) == len(r.shear) == 306
    assert r.shear[0] == pytest.approx(TENSION[case] * math.sin(r.phi[0]))


NONLINEAR = [
    # case, geometry case, k_0, theta_s, theta_d, k_ref, alpha, expected
    (4, 1, 40, 5, 3, 100, 0.3, dict(
        K=117.414945, k_s=11.1474, theta_s=6.122125, m_s=68.245774, theta_d=3.505215,
        k_d=17.31141, m_d=60.680213, theta_fj=9.62734, M_fj=128.925987, k_sec=13.391652,
        pipe=1.098037, theta=10.725377, prof_K=117.418095, prof_M0=128.926341,
        prof_theta_fj=9.627366)),
    (5, 2, 60, 8, 2, 150, 0.25, dict(
        K=243.976105, k_s=24.1029, theta_s=9.071239, m_s=218.643177, theta_d=2.14595,
        k_d=39.326022, m_d=84.391679, theta_fj=11.217189, M_fj=303.034855, k_sec=27.015221,
        pipe=1.242068, theta=12.459257, prof_K=243.992692, prof_M0=303.036909,
        prof_theta_fj=11.217265)),
]
TABLE_DEG = [0.02, 0.05, 0.1, 0.2, 0.5, 1, 2, 3, 4, 6, 8, 10, 12, 15]


def _table(k_ref, alpha):
    ks = [round(k_ref * (th / 0.01) ** (-alpha), 4) for th in TABLE_DEG]
    return [th * DEG for th in TABLE_DEG], [k * KNM_PER_DEG for k in ks]


SPLIT = dict(**GEOM[1], E=E, T=TENSION[1], k_0=40 * KNM_PER_DEG,
             theta_s=5 * DEG, theta_d=3 * DEG, steps=STEPS,
             rotations=(0, DEG, 2 * DEG, 4 * DEG), stiffnesses=(40 * KNM_PER_DEG,) * 4,
             riser_stiffness=117 * KNM_PER_DEG)


@pytest.mark.parametrize("name", [
    "k_0", "theta_s", "theta_d", "riser_stiffness", "pre_run_joint_stiffness", "max_iterations",
])
def test_split_refuses_invalid_scalars_even_with_explicit_stiffness(name):
    for value in BAD_VALUES:
        with pytest.raises((TypeError, ValueError), match=name):
            static_dynamic_joint_rotation(**(SPLIT | {name: value}))


@pytest.mark.parametrize("name", ["rotations", "stiffnesses"])
def test_split_checks_whole_table_including_unused_knots(name):
    column = SPLIT[name]
    for value in BAD_VALUES:
        with pytest.raises(ValueError, match=name):
            static_dynamic_joint_rotation(**(SPLIT | {name: (column[0], value, *column[2:])}))
    for values in (np.full(4, np.nan), np.ma.masked_all(4), np.array(column)[:, None]):
        with pytest.raises(ValueError, match=name):
            static_dynamic_joint_rotation(**(SPLIT | {name: values}))


def test_split_refuses_undefined_secant_with_two_zero_amplitudes():
    with pytest.raises(ValueError, match="theta_s.*theta_d"):
        static_dynamic_joint_rotation(**(SPLIT | {"theta_s": 0, "theta_d": 0}))


def test_numpy_integers_preserve_decreasing_stiffness_interpolation():
    # At the midpoint k equals k_0, so the correction factor is exactly one.
    r = static_dynamic_joint_rotation(**(SPLIT | dict(
        E=np.int64(E), T=np.int32(TENSION[1]), counts=np.array([80, 121, 104], dtype=np.int32),
        theta_s=np.int32(0), theta_d=DEG, k_0=np.int64(2_000_000),
        rotations=[0, 2 * DEG], stiffnesses=np.array([3_000_000, 1_000_000], dtype=np.uint64),
        max_iterations=np.int32(1),
    )))
    assert r.dynamic_stiffness == pytest.approx(2_000_000)
    assert r.joint_moment == pytest.approx(2_000_000 * DEG)


@pytest.mark.parametrize("row", NONLINEAR, ids=["case4", "case5"])
def test_nonlinear_joint_golden(row):
    """Golden chain from the golden ``K`` (the pre-run ``K`` is tested below)."""
    _, gc, k0, th_s, th_d, k_ref, alpha, x = row
    rot, stiff = _table(k_ref, alpha)
    kd, m = KNM_PER_DEG, 1e3
    r = static_dynamic_joint_rotation(**GEOM[gc], E=E, T=TENSION[gc], k_0=k0 * KNM_PER_DEG,
                                      theta_s=th_s * DEG, theta_d=th_d * DEG,
                                      rotations=rot, stiffnesses=stiff, steps=STEPS,
                                      riser_stiffness=x["K"] * kd)
    assert r.static_stiffness / kd == pytest.approx(x["k_s"], rel=1e-6)
    assert r.static_rotation / DEG == pytest.approx(x["theta_s"], rel=1e-6)
    assert r.static_moment / m == pytest.approx(x["m_s"], rel=1e-6)
    assert r.dynamic_rotation / DEG == pytest.approx(x["theta_d"], rel=1e-6)
    assert r.dynamic_stiffness / kd == pytest.approx(x["k_d"], rel=1e-6)
    assert r.dynamic_moment / m == pytest.approx(x["m_d"], rel=1e-6)
    assert r.joint_rotation / DEG == pytest.approx(x["theta_fj"], rel=1e-6)
    assert r.joint_moment / m == pytest.approx(x["M_fj"], rel=1e-6)
    assert r.secant_stiffness / kd == pytest.approx(x["k_sec"], rel=1e-6)
    assert r.pipe_rotation / DEG == pytest.approx(x["pipe"], rel=1e-6)
    assert r.total_rotation / DEG == pytest.approx(x["theta"], rel=1e-6)
    p = r.profile
    assert p.stress_joint_stiffness / kd == pytest.approx(x["prof_K"], rel=1e-6)
    assert p.top_moment / m == pytest.approx(x["prof_M0"], rel=1e-6)
    assert p.joint_rotation / DEG == pytest.approx(x["prof_theta_fj"], rel=1e-6)


@pytest.mark.parametrize("row", NONLINEAR, ids=["case4", "case5"])
def test_nonlinear_pre_run_stiffness(row):
    """Default 10 deg pre-run with k_0 is within 1e-4 of the golden K.

    The golden K is not matched to 1e-6: the workbook's pre-run joint
    stiffness is not established (open item on #7829).
    """
    _, gc, k0, th_s, th_d, k_ref, alpha, x = row
    rot, stiff = _table(k_ref, alpha)
    r = static_dynamic_joint_rotation(**GEOM[gc], E=E, T=TENSION[gc], k_0=k0 * KNM_PER_DEG,
                                      theta_s=th_s * DEG, theta_d=th_d * DEG,
                                      rotations=rot, stiffnesses=stiff, steps=STEPS)
    assert r.riser_stiffness / KNM_PER_DEG == pytest.approx(x["K"], rel=1e-4)
    assert r.profile.stress_joint_stiffness == pytest.approx(r.riser_stiffness, rel=1e-4)


def test_dynamic_rotation_outside_table_raises():
    rot, stiff = _table(100, 0.3)
    with pytest.raises(ValueError):
        static_dynamic_joint_rotation(**GEOM[1], E=E, T=TENSION[1], k_0=40 * KNM_PER_DEG,
                                      theta_s=5 * DEG, theta_d=20 * DEG,
                                      rotations=rot, stiffnesses=stiff, steps=STEPS)


def test_case1_monotone_taper_includes_limit():
    # #7829: zero wall slope at L gives k_max = (t_top - t) / (L - L1)^2.
    limit = (0.035 - 0.020) / (3.0 - 0.3) ** 2
    assert stress_joint_profile(**(CASE1 | {"k": limit})).top_moment > 0
    for k in (0.03, limit * (1 + 1e-6), -limit):
        with pytest.raises(ValueError, match="k"):
            stress_joint_profile(**(CASE1 | {"k": k}))


@pytest.mark.parametrize("t, t_top, L1, L", [
    (0.025, 0.045, 0.5, 4.0),     # case 2 geometry: k = 0.02/3.5**2
    (0.008, 0.009, 0.95, 1.45),   # computed limit 0.003999999999999997 < k = 0.004
])
def test_k_on_decimal_limit_is_accepted(t, t_top, L1, L):
    # The second reader, round 2: k written as the correctly rounded exact
    # limit must pass even when the float limit rounds an ulp or more low.
    from decimal import Decimal
    k = float((Decimal(str(t_top)) - Decimal(str(t))) / (Decimal(str(L)) - Decimal(str(L1))) ** 2)
    result = stress_joint_profile(D=0.324, t=t, t_top=t_top, L1=L1, L=L, k=k, E=207e9,
                                  T=2.5e6, k_fj=30e3 * 180 / math.pi, theta=6 * math.pi / 180,
                                  steps=(0.025, 0.040, 0.060))
    assert result.top_moment > 0


@pytest.mark.parametrize("name", ["D", "t", "t_top", "L1", "L", "k", "E", "T", "k_fj", "theta"])
def test_profile_refuses_invalid_scalars(name):
    for value in BAD_VALUES:
        with pytest.raises((TypeError, ValueError), match=name):
            stress_joint_profile(**(CASE1 | {name: value}))


# Linearise the #7829 step in mm and kN with unit rotation at each lower
# node. For R = M/phi, a = h/(EI_1 + EI_2), m = R + T*h*(1 + a*R),
# the next R is m/(1 + a*(R + m)). Start at sqrt(EI_N*T) and take 305 steps.
CASE1_LIMIT_K = 117.42036203367243  # kNm/deg


@pytest.mark.parametrize("degrees", [6, 1e-3, 1e-9, -1e-9, 1e-12, 1e-200])
def test_linear_joint_matches_series_share(degrees):
    theta = degrees * DEG
    r = stress_joint_profile(**(CASE1 | {"theta": theta}))
    share = theta / (1 + CASE1["k_fj"] / r.stress_joint_stiffness)
    assert r.top_moment / 1e3 == pytest.approx(30 * share / DEG, rel=1e-9, abs=0)
    assert r.joint_rotation == pytest.approx(share, rel=1e-9, abs=0)
    assert r.residual < min(1e-9 * DEG, 1e-9 * abs(theta))
    if abs(degrees) <= 1e-9:
        assert r.stress_joint_stiffness / KNM_PER_DEG == pytest.approx(CASE1_LIMIT_K, rel=1e-12)


def test_zero_rotation_returns_limiting_stiffness_and_unloaded_profile():
    r = stress_joint_profile(**(CASE1 | {"theta": 0}))
    assert r.stress_joint_stiffness / KNM_PER_DEG == pytest.approx(CASE1_LIMIT_K, rel=1e-12)
    assert r.joint_rotation == r.top_rotation == r.residual == r.top_moment == 0
    assert r.rotation_at_taper_end == r.moment_at_taper_end == 0
    assert r.moment == r.phi == r.shear == (0.0,) * len(r.z)


def test_documented_derivatives_follow_downward_depth():
    r = stress_joint_profile(**CASE1)
    # Case 1 has positive shear and moment. Both slopes are negative going down.
    for i in range(1, len(r.z)):
        assert r.z[i] > r.z[i - 1]
        assert 0 < r.moment[i] < r.moment[i - 1]
        assert 0 < r.phi[i] < r.phi[i - 1]
    assert "dM/dz = -T sin(phi)" in flex_joint_profile.__doc__
    assert "dphi/dz = -M / (E I)" in flex_joint_profile.__doc__


def test_short_far_end_warns():
    with pytest.warns(UserWarning, match="semi-infinite"):
        stress_joint_profile(**GEOM[1], E=E, T=TENSION[1], k_fj=30 * KNM_PER_DEG,
                             theta=6 * DEG, steps=(0.010, 0.020, 0.020))


# Pre-run joint stiffness (kNm/deg) that reproduces the golden K row: found by
# inverting the 10 deg pre-run for each case (24.0014 and 76.9908, see
# INVERSE_KFJ), then rounded. These are fitted values; the workbook cell that
# holds the input is not established (#7829).
PRE_RUN_KFJ = {4: 24.0, 5: 77.0}
# Root of K(10 deg pre-run, k_fj) = golden K, to 4 decimals (kNm/deg).
INVERSE_KFJ = {4: 24.0014, 5: 76.9908}
INVERSE_BRACKET = {4: (23.0, 25.0), 5: (76.0, 78.0)}


def _pre_run_k(gc, q):
    """Stress-joint stiffness (kNm/deg) of the 10 deg pre-run for joint stiffness q (kNm/deg)."""
    return stress_joint_profile(**GEOM[gc], E=E, T=TENSION[gc], k_fj=q * KNM_PER_DEG,
                                theta=10 * DEG, steps=STEPS).stress_joint_stiffness / KNM_PER_DEG


@pytest.mark.parametrize("row", NONLINEAR, ids=["case4", "case5"])
def test_inverse_pre_run_joint_stiffness(row):
    """Bisection of the 10 deg pre-run reproduces the stated inverse and the golden K."""
    case, gc, *_, x = row
    lo, hi = INVERSE_BRACKET[case]
    f_lo = _pre_run_k(gc, lo) - x["K"]
    assert f_lo * (_pre_run_k(gc, hi) - x["K"]) < 0
    while hi - lo > 1e-8:
        mid = 0.5 * (lo + hi)
        f_mid = _pre_run_k(gc, mid) - x["K"]
        if (f_mid < 0) == (f_lo < 0):
            lo, f_lo = mid, f_mid
        else:
            hi = mid
    assert round(0.5 * (lo + hi), 4) == INVERSE_KFJ[case]
    assert round(_pre_run_k(gc, INVERSE_KFJ[case]), 6) == x["K"]


@pytest.mark.parametrize("row", NONLINEAR, ids=["case4", "case5"])
def test_nonlinear_golden_with_pre_run_joint_stiffness(row):
    """A 10 deg pre-run with the inverted joint stiffness gives the golden K and chain."""
    case, gc, k0, th_s, th_d, k_ref, alpha, x = row
    rot, stiff = _table(k_ref, alpha)
    kd = KNM_PER_DEG
    r = static_dynamic_joint_rotation(**GEOM[gc], E=E, T=TENSION[gc], k_0=k0 * kd,
                                      theta_s=th_s * DEG, theta_d=th_d * DEG,
                                      rotations=rot, stiffnesses=stiff, steps=STEPS,
                                      pre_run_joint_stiffness=PRE_RUN_KFJ[case] * kd)
    assert r.riser_stiffness / kd == pytest.approx(x["K"], rel=1e-6)
    assert r.static_rotation / DEG == pytest.approx(x["theta_s"], rel=1e-6)
    assert r.dynamic_rotation / DEG == pytest.approx(x["theta_d"], rel=1e-6)
    assert r.joint_moment / 1e3 == pytest.approx(x["M_fj"], rel=1e-6)
    assert r.total_rotation / DEG == pytest.approx(x["theta"], rel=1e-6)
    assert r.profile.stress_joint_stiffness / kd == pytest.approx(x["prof_K"], rel=1e-6)
    assert r.profile.top_moment / 1e3 == pytest.approx(x["prof_M0"], rel=1e-6)


@pytest.mark.parametrize("row, moment_knm", [(NONLINEAR[0], 100.063966), (NONLINEAR[1], 247.308276)])
def test_explicit_riser_stiffness_allows_pinned_reference(row, moment_knm):
    # Series springs with k_0 = 0 give corrected rotation theta * K / (K + k).
    _, gc, _, th_s, th_d, k_ref, alpha, x = row
    rot, stiff = _table(k_ref, alpha)
    r = static_dynamic_joint_rotation(**GEOM[gc], E=E, T=TENSION[gc], k_0=0.0,
                                      theta_s=th_s * DEG, theta_d=th_d * DEG,
                                      rotations=rot, stiffnesses=stiff, steps=STEPS,
                                      riser_stiffness=x["K"] * KNM_PER_DEG)
    assert r.joint_moment / 1e3 == pytest.approx(moment_knm, abs=1e-6)


def test_zero_explicit_riser_stiffness_is_refused_before_rotation_correction():
    rot, stiff = _table(100, 0.3)
    with pytest.raises(ValueError, match="riser_stiffness"):
        static_dynamic_joint_rotation(**GEOM[1], E=E, T=TENSION[1], k_0=40 * KNM_PER_DEG,
                                      theta_s=5 * DEG, theta_d=3 * DEG, rotations=rot,
                                      stiffnesses=stiff, steps=STEPS, riser_stiffness=0.0)


def test_pre_run_joint_stiffness_must_be_positive():
    rot, stiff = _table(100, 0.3)
    with pytest.raises(ValueError):
        static_dynamic_joint_rotation(**GEOM[1], E=E, T=TENSION[1], k_0=40 * KNM_PER_DEG,
                                      theta_s=5 * DEG, theta_d=3 * DEG, rotations=rot,
                                      stiffnesses=stiff, steps=STEPS,
                                      pre_run_joint_stiffness=0.0)
