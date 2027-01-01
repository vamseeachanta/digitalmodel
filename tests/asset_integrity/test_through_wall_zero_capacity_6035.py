# ABOUTME: #6035 - a through-wall defect (d/t = 1, A/A0 = 1) has zero burst
# ABOUTME: capacity in DNV-RP-F101 Part B and RSTRENG; no 0.999 clamp.
"""Through-wall defects return a failure pressure of exactly 0 (#6035).

Failure-pressure form (1 - d/t) / (1 - d/(t Q)) (report 02-48, 2002,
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
    # Interval (1, 2) has depth t at both ends: A = 0.5 in^2 = A0.  The old
    # prefix difference 0.95 - 0.45 rounded to 0.49999999999999994 and gave
    # 1.14e-11 psi; windows are now summed from their own start, so A = A0.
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


# Round 3: a window whose samples are all just shallower than the wall must not
# round up to A/A0 = 1 through cancellation in the prefix-sum difference.
_D_NEAR = 0.499999999999
# 50-digit reference from the float inputs: r = d/t = 0.999999999998,
# L = 10.0001 - 10 = 9.999999999976694e-05 in, M = 1.0000000002614583,
# Pf = 2(62000)(0.5)/24 (1 - r)/(1 - r/M) = 19.6105136454 psi.
_PF_NEAR = 19.6105136454


def test_rstreng_near_full_partial_window_not_rounded_to_zero():
    a = rstreng_effective_area(24, 0.5, [0, 10, 10.0001], [0.4, _D_NEAR, _D_NEAR],
                               52000, maop_psi=100)
    b = rstreng_effective_area(24, 0.5, [10, 10.0001], [_D_NEAR, _D_NEAR], 52000,
                               maop_psi=100)
    assert a.details["critical_segment"] == (1, 2)
    assert a.area_ratio < 1
    assert abs(a.failure_pressure_psi - b.failure_pressure_psi) < 0.001
    assert a.failure_pressure_psi == pytest.approx(_PF_NEAR, abs=1e-6)
    assert b.failure_pressure_psi == pytest.approx(_PF_NEAR, abs=1e-6)
    assert a.acceptable is False and b.acceptable is False


def test_rstreng_near_full_partial_window_numpy_int32_positions():
    x = np.array([0, 10, 20], dtype=np.int32)
    d = np.array([0.4, _D_NEAR, _D_NEAR])
    r = rstreng_effective_area(np.int32(24), 0.5, x, d, np.int32(52000))
    # Window (1, 2), L = 10 in: rem = (t - d)/t = 1.999955756559757e-12 from the
    # float inputs, z = 100/12, M = 2.448426365, P0 = 2583.333333 psi;
    # Pf = P0 rem M/((M - 1) + rem) = 8.73e-9 psi, small and positive.  This
    # pins the near-full branch with NumPy int32 inputs.
    z = 100 / 12
    M = math.sqrt(1 + 0.6275 * z - 0.003375 * z * z)
    rem = (0.5 - _D_NEAR) / 0.5
    expected = 2 * 62000 * 0.5 / 24 * rem * M / ((M - 1) + rem)
    assert r.details["critical_segment"] == (1, 2)
    assert r.area_ratio < 1.0
    assert r.failure_pressure_psi == pytest.approx(expected, rel=1e-9)


def test_rstreng_near_full_nan_in_window_refused():
    with pytest.raises(ValueError):
        rstreng_effective_area(24, 0.5, [0, 10, 10.0001], [0.4, _D_NEAR, math.nan],
                               52000)


def test_rstreng_full_depth_window_after_prefix_still_zero():
    # Round 4, point 1: x[2] = 0.1 + 0.2 = 0.30000000000000004.  The prefix
    # difference gave A/A0 = 0.8333 for the full-depth window (1, 2), so the
    # window kept a positive pressure; its own area is A0 (A/A0 = 1).
    x = [0, 0.3, 0.1 + 0.2]
    a = rstreng_effective_area(24, 0.3, x, [0.1, 0.3, 0.3], 52000, maop_psi=100)
    b = rstreng_effective_area(24, 0.3, x[1:], [0.3, 0.3], 52000, maop_psi=100)
    assert a.failure_pressure_psi == b.failure_pressure_psi == 0
    assert a.details["critical_segment"] == (1, 2)
    assert a.acceptable is False


def test_rstreng_full_depth_window_after_prefix_int32_and_nan():
    x = np.array([0, 3, 6], dtype=np.int32)
    r = rstreng_effective_area(24, 0.3, x, np.array([0.1, 0.3, 0.3]), 52000)
    assert r.failure_pressure_psi == 0.0
    with pytest.raises(ValueError):
        rstreng_effective_area(24, 0.3, [0, 0.3, 0.1 + 0.2], [0.1, math.nan, 0.3],
                               52000)


@pytest.mark.parametrize("L, ref", [
    (1.5e-7, 959.697836913239),   # 60-digit reference from the float inputs
    (1e-7, 1658.6672623362837),
])
def test_dnv_part_b_short_near_full_depth_no_cancellation(L, ref):
    # Round 4, point 2: 1 - d/t and a rounded Q lost the small remainders and
    # gave 1324.786325 psi (L = 1.5e-7) and the intact 3974.358974 psi (1e-7).
    r = dnv_f101_single_defect(20, 0.5, 0.49999999999999994, L, 77500)
    assert abs(r.capacity_pressure_psi - ref) < 1e-6


@pytest.mark.parametrize("d, L, ref", [
    (0.25, 10, 2638.7796858731387),
    (0.4999, 10, 1.570166829369803),
    (np.float32(0.375), np.int32(1) / 2, 3928.9487227362676),
])
def test_dnv_part_b_rewritten_form_matches_reference(d, L, ref):
    r = dnv_f101_single_defect(20, 0.5, float(d), float(L), 77500)
    assert r.capacity_pressure_psi == pytest.approx(ref, rel=1e-12)


def test_dnv_part_b_near_full_branch_int32_and_nan_length():
    r = dnv_f101_single_defect(np.int32(20), 0.5, 0.4999, np.int32(10),
                               np.int32(77500))
    assert r.capacity_pressure_psi == pytest.approx(1.570166829369803, rel=1e-12)
    with pytest.raises(ValueError):
        dnv_f101_single_defect(20, 0.5, 0.4999, math.nan, 77500)


def test_dnv_narrow_depth_preserves_remaining_wall():
    # Report 02-48, p. 6. With t = 0.50000001 and d = 0.5 in, Q² = 1 + 31/(20t).
    # Evaluating the depth form at 65 digits gives the pressure below. Casting
    # t to the depth's float32 precision before subtraction erases the ligament.
    r = dnv_f101_single_defect(20, 0.50000001, np.float32(0.5), 10, 77500)
    assert r.capacity_pressure_psi == pytest.approx(0.0001570473239156, rel=1e-10)


def test_rstreng_near_full_long_window():
    # ORNL/TM-2019/1192, Eqs. 2 and 11. z = 30²/(24 × 0.5) = 75,
    # M = 0.032 × 75 + 3.3 = 5.7. Pf = (62000/24) × 0.0002/(1 - 0.9998/5.7).
    r = rstreng_effective_area(24, 0.5, [0, 30], [0.4999, 0.4999], 52000)
    assert r.failure_pressure_psi == pytest.approx(0.6265690821666473, rel=1e-12)
