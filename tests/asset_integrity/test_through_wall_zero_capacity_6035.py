# ABOUTME: #6035 - a through-wall defect (d/t = 1, A/A0 = 1) has zero burst
# ABOUTME: capacity in DNV-RP-F101 Part B and RSTRENG; no 0.999 clamp.
"""Through-wall defects return a failure pressure of exactly 0 (#6035).

Failure-pressure form (1 - d/t) / (1 - d/(t Q)) (Kiefner and Zelenak 2002,
p. 6) and (1 - A/A0) / (1 - A/(A0 M)) (ORNL/TM-2019/1192, Eq. 2): both are 0
at a relative loss of 1 when Q, M > 1.
"""

import math

import numpy as np
import pytest

from digitalmodel.asset_integrity.corroded_pipe import rstreng_effective_area
from digitalmodel.asset_integrity.dnv_rp_f101 import dnv_f101_single_defect


def test_dnv_part_b_through_wall_is_zero():
    r = dnv_f101_single_defect(D=20, t=0.5, d=0.5, L=10, smts_psi=77500)
    assert r.capacity_pressure_psi == 0.0


def test_rstreng_through_wall_is_zero():
    r = rstreng_effective_area(24, 0.5, [0, 10], [0.5, 0.5], 52000)
    assert r.failure_pressure_psi == 0.0
    assert r.rsf == 0.0
    assert r.safe_pressure_psi == 0.0


def test_rstreng_through_wall_numpy_int32_inputs():
    x = np.array([0, 5, 10], dtype=np.int32)
    d = np.array([1, 1, 1], dtype=np.int32)
    r = rstreng_effective_area(np.int32(24), np.int32(1), x, d, np.int32(52000))
    assert r.failure_pressure_psi == 0.0


def test_rstreng_through_wall_refused_with_maop():
    r = rstreng_effective_area(24, 0.5, [0, 10], [0.5, 0.5], 52000, maop_psi=100)
    assert r.acceptable is False


def test_dnv_part_b_near_through_wall_is_continuous():
    # Just below full wall the formula is evaluated as written (no clamp):
    # capacity is small, positive and tends to 0.
    D, t, L, f_u = 20.0, 0.5, 10.0, 77500.0
    r = dnv_f101_single_defect(D=D, t=t, d=0.4999, L=L, smts_psi=f_u)
    Q = math.sqrt(1 + 0.31 * (L / math.sqrt(D * t)) ** 2)
    dt = 0.4999 / t
    expected = 2 * t * f_u / (D - t) * (1 - dt) / (1 - dt / Q)
    assert r.capacity_pressure_psi == pytest.approx(expected, rel=1e-9)
    assert 0.0 < r.capacity_pressure_psi < 2.0


def test_rstreng_partial_depth_unchanged():
    # A partial-depth profile is not affected by the fix.
    r = rstreng_effective_area(24, 0.5, [0, 10], [0.25, 0.25], 52000)
    flow, ar = 52000 + 10000, 0.5
    z = 100 / (24 * 0.5)
    M = math.sqrt(1 + 0.6275 * z - 0.003375 * z * z)
    expected = 2 * flow * 0.5 / 24 * (1 - ar) / (1 - ar / M)
    assert r.failure_pressure_psi == pytest.approx(expected, rel=1e-12)


@pytest.mark.parametrize("bad", [math.nan, math.inf])
def test_dnv_part_b_nonfinite_depth_refused(bad):
    with pytest.raises(ValueError):
        dnv_f101_single_defect(D=20, t=0.5, d=bad, L=10, smts_psi=77500)


def test_rstreng_nan_depth_refused():
    with pytest.raises(ValueError):
        rstreng_effective_area(24, 0.5, [0, 10], [0.5, math.nan], 52000)


def test_rstreng_empty_profile_refused():
    with pytest.raises(ValueError):
        rstreng_effective_area(24, 0.5, [], [], 52000)


def test_rstreng_adjacent_full_depth_interval_is_exactly_zero():
    # Interval (1, 2) has depth t at both ends: A = 0.5 in^2 = A0.  The prefix
    # difference 0.95 - 0.45 rounds to 0.49999999999999994, which used to give
    # 1.14e-11 psi; the window is now detected as through-wall directly.
    r = rstreng_effective_area(24, 0.5, [0, 1, 2], [0.4, 0.5, 0.5], 52000,
                               maop_psi=100)
    assert r.failure_pressure_psi == r.safe_pressure_psi == r.rsf == 0.0
    assert r.area_ratio == 1.0
    assert r.details["critical_segment"] == (1, 2)
    assert r.acceptable is False


@pytest.mark.parametrize("x", [[0.0, 0.1, 0.3, 0.7], [0.0, 0.1, 0.2, 0.3]])
def test_rstreng_full_depth_irregular_spacing_is_zero(x):
    r = rstreng_effective_area(24, 0.3, x, [0.3, 0.3, 0.3, 0.3], 52000)
    assert r.failure_pressure_psi == 0.0
    assert r.area_ratio == 1.0


def test_rstreng_full_depth_int32_profile_with_partial_neighbour():
    x = np.array([0, 5, 10, 15], dtype=np.int32)
    d = np.array([0, 1, 1, 0], dtype=np.int32)
    r = rstreng_effective_area(np.int32(24), np.int32(1), x, d, np.int32(52000))
    assert r.failure_pressure_psi == 0.0
    assert r.details["critical_segment"] == (1, 2)


def test_rstreng_single_full_depth_sample_stays_continuous():
    # One through-wall reading between partial ones is not a full-area loss:
    # the 10 in window has A/A0 = 3.75/5 = 0.75 and governs (931.02 psi).
    r = rstreng_effective_area(24, 0.5, [0, 5, 10], [0.25, 0.5, 0.25], 52000)
    flow, ar = 62000.0, 0.75
    z = 100 / (24 * 0.5)
    M = math.sqrt(1 + 0.6275 * z - 0.003375 * z * z)
    expected = 2 * flow * 0.5 / 24 * (1 - ar) / (1 - ar / M)
    assert r.area_ratio == pytest.approx(0.75, rel=1e-12)
    assert r.failure_pressure_psi == pytest.approx(expected, rel=1e-12)
    assert r.failure_pressure_psi == pytest.approx(931.023795, rel=1e-8)


def test_rstreng_fully_missing_depth_column_refused():
    with pytest.raises(ValueError):
        rstreng_effective_area(24, 0.5, [0, 5, 10], [math.nan] * 3, 52000)
