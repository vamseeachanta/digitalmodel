"""Known-answer tests for the Ramberg-Osgood reeling section (#5870).

Comparators:
- closed form: tube moment for a pure power-law stress, exact for any wall
  (``m = 1`` gives ``E I kappa``);
- EPP limit (large exponent) against ``moment_curvature.epp_moment``;
- material round trip: ``strain(stress(eps)) == eps``.
"""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.pipelay.moment_curvature import TubeSection, epp_moment
from digitalmodel.pipelay.ramberg_osgood import (
    RambergOsgood,
    ro_moment,
    tube_moment_from_stress,
)

# Illustrative section, not a project case (same as test_reeling_stages).
D, T, E, SY = 0.2731, 0.013655, 207e9, 450e6
KR = 1.0 / 8.0
I_SEC = math.pi * (D**4 - (D - 2 * T) ** 4) / 64.0
NEAR_EPP = RambergOsgood(E, SY, 0.002, 400.0)
SOFT = RambergOsgood(E, SY, 0.002, 10.0)


def test_material_round_trip_scalar_array_and_numpy_types():
    eps = np.array([-0.03, -0.002, 0.0, 1e-5, 0.002, 0.02, 0.05])
    sig = SOFT.stress(eps)
    assert np.allclose(SOFT.strain(sig), eps, rtol=1e-10, atol=1e-14)
    # Offset definition: stress SY at strain SY/E + 0.002.
    assert SOFT.stress(SY / E + 0.002) == pytest.approx(SY, rel=1e-10)
    assert SOFT.stress(np.float32(0.01)) == pytest.approx(SOFT.stress(0.01), rel=1e-6)
    # NumPy integer parameters are accepted and keep their value (int64: no overflow).
    m = RambergOsgood(np.int64(207_000_000) * 1000, SY, 0.002, np.int32(10))
    assert m.youngs_modulus_pa == 207e9 and m.exponent == 10.0


def test_power_law_closed_form_any_wall():
    k, m, big_k = 0.05, 0.2, 9.0e8
    ro, ri = D / 2.0, D / 2.0 - T
    exact = (
        4.0 * big_k * k**m * (ro ** (m + 3) - ri ** (m + 3)) / (m + 3)
        * math.sqrt(math.pi) / 2.0 * math.gamma((m + 2) / 2) / math.gamma((m + 3) / 2)
    )
    got = tube_moment_from_stress(D, T, lambda e: big_k * np.sign(e) * np.abs(e) ** m, k)
    assert got == pytest.approx(exact, rel=1e-6)
    lin = tube_moment_from_stress(D, T, lambda e: E * e, k)
    assert lin == pytest.approx(E * I_SEC * k, rel=1e-10)


def test_elastic_at_small_curvature_and_odd():
    k = 1e-4
    assert ro_moment(D, T, SOFT, k) == pytest.approx(E * I_SEC * k, rel=1e-6)
    assert ro_moment(D, T, SOFT, -0.1) == pytest.approx(-ro_moment(D, T, SOFT, 0.1))
    assert ro_moment(D, T, SOFT, 0.0) == 0.0


def test_large_exponent_approaches_epp():
    sec = TubeSection(D, T, E, SY)
    for k in (0.01, 0.03, KR):
        assert ro_moment(D, T, NEAR_EPP, k) == pytest.approx(epp_moment(sec, k), rel=0.005)
    # Exponent 10 hardens past the EPP plateau at the reel curvature (ratio 1.167).
    assert ro_moment(D, T, SOFT, KR) / epp_moment(sec, KR) == pytest.approx(1.167, abs=0.001)


@pytest.mark.parametrize(
    "args",
    [
        (float("nan"), SY, 0.002, 10.0),
        (E, True, 0.002, 10.0),
        (E, SY, None, 10.0),
        (E, SY, 0.002, 1.0),
        (E, SY, "0.002", 10.0),
        (E, -SY, 0.002, 10.0),
    ],
)
def test_material_refuses_bad_inputs(args):
    with pytest.raises((TypeError, ValueError)):
        RambergOsgood(*args)


def test_moment_refuses_bad_inputs():
    with pytest.raises(ValueError):
        ro_moment(D, T, SOFT, float("nan"))
    with pytest.raises(TypeError):
        ro_moment(D, T, SOFT, False)
    with pytest.raises(ValueError):
        ro_moment(D, 0.6 * D, SOFT, KR)
    with pytest.raises(TypeError):
        SOFT.stress(np.array([True]))
    # Times and complex numbers are not strains (#6666 after-merge read, point 1).
    for bad in (np.timedelta64("NaT"), np.timedelta64(1, "ms"), complex(0.01, np.nan)):
        with pytest.raises(TypeError):
            SOFT.stress(bad)
    with pytest.raises(TypeError):
        ro_moment(D, T, SOFT, np.timedelta64(1, "ms"))


# --- Reverse bending by Masing's rule (issue #6665) -------------------------

from digitalmodel.pipelay.moment_curvature import springback_residual_curvature  # noqa: E402
from digitalmodel.pipelay.reeling_cycle import (  # noqa: E402
    residual_curvature_after_straightener,
    straightener_curvature_for_zero_residual,
)
from digitalmodel.pipelay.ramberg_osgood import (  # noqa: E402
    ro_masing_moment,
    ro_residual_curvature,
    ro_straightener_curvature_for_zero_residual,
)

EI = E * I_SEC
SEC = TubeSection(D, T, E, SY)


def test_masing_branch_closes_and_doubles():
    mr = ro_moment(D, T, SOFT, KR)
    assert ro_masing_moment(D, T, SOFT, KR, KR) == pytest.approx(mr, rel=1e-12)
    assert ro_masing_moment(D, T, SOFT, KR, -KR) == pytest.approx(-mr, rel=1e-12)
    k = 0.03
    assert ro_masing_moment(D, T, SOFT, KR, k) == pytest.approx(
        mr + 2.0 * ro_moment(D, T, SOFT, (k - KR) / 2.0), rel=1e-12
    )
    # Odd in the pair (peak, curvature).
    assert ro_masing_moment(D, T, SOFT, -KR, -k) == pytest.approx(
        -ro_masing_moment(D, T, SOFT, KR, k), rel=1e-12
    )


def test_large_exponent_recovers_epp_routes():
    ks_epp = straightener_curvature_for_zero_residual(SEC, KR)
    ks_ro = ro_straightener_curvature_for_zero_residual(D, T, NEAR_EPP, KR)
    assert ks_ro == pytest.approx(ks_epp, rel=0.005)
    # Springback (release straight from the reel) against the EPP route.
    spring_epp = residual_curvature_after_straightener(SEC, KR, KR)
    assert ro_residual_curvature(D, T, NEAR_EPP, KR, KR) == pytest.approx(spring_epp, rel=0.005)
    assert spring_epp == pytest.approx(springback_residual_curvature(SEC, KR))


def test_zero_residual_and_monotonic_in_setting():
    ks = ro_straightener_curvature_for_zero_residual(D, T, SOFT, KR)
    assert -KR < ks < 0.0
    assert abs(ro_residual_curvature(D, T, SOFT, KR, ks)) < 1e-10 * KR
    settings = np.linspace(-KR, KR, 21)
    res = [ro_residual_curvature(D, T, SOFT, KR, s) for s in settings]
    ms = [ro_masing_moment(D, T, SOFT, KR, s) for s in settings]
    spring = ro_residual_curvature(D, T, SOFT, KR, KR)
    # Strictly increasing while the setting reverses the moment; a setting
    # whose moment keeps the reel sign releases along the same reverse branch,
    # so the residual equals the springback residual.
    for a, b, m in zip(res, res[1:], ms[1:]):
        assert b > a if m < 0.0 else b == pytest.approx(spring, rel=1e-10)
    assert ms[-3] > 0.0  # setting 0.1 1/m lies on the flat part
    # Mirror reel direction.
    assert ro_straightener_curvature_for_zero_residual(D, T, SOFT, -KR) == pytest.approx(-ks, rel=1e-9)
    assert ro_straightener_curvature_for_zero_residual(D, T, SOFT, 0.0) == 0.0


def test_exponent_10_draft_values():
    # Illustrative tube, reel radius 8 m: issue #6665 draft -0.02135 1/m
    # (RO, n = 10) against the EPP setting -0.02098 1/m.
    ks = ro_straightener_curvature_for_zero_residual(D, T, SOFT, KR)
    assert ks == pytest.approx(-0.02135, abs=5e-6)
    assert straightener_curvature_for_zero_residual(SEC, KR) == pytest.approx(-0.02098, abs=5e-6)


@pytest.mark.parametrize("ks", [KR, 0.0, -0.01, -KR])
def test_masing_release_below_elastic_estimate(ks):
    # The doubled curve is softer than E I, so the release takes back more
    # curvature than the elastic estimate ks - M_s / (E I).
    ms = ro_masing_moment(D, T, SOFT, KR, ks)
    elastic = ks - ms / EI
    masing = ro_residual_curvature(D, T, SOFT, KR, ks)
    assert abs(masing - elastic) > 1e-6 * KR
    assert (masing - ks) * (elastic - ks) > 0.0  # same direction of release
    assert abs(masing - ks) > abs(elastic - ks)


def test_reverse_bending_refuses_bad_inputs():
    with pytest.raises(ValueError):
        ro_residual_curvature(D, T, SOFT, KR, -1.5 * KR)
    with pytest.raises(ValueError):
        ro_masing_moment(D, T, SOFT, KR, 2.0 * KR)
    with pytest.raises(ValueError):
        ro_residual_curvature(D, T, SOFT, 0.0, 0.0)
    with pytest.raises(ValueError):
        ro_straightener_curvature_for_zero_residual(D, T, SOFT, float("nan"))
    with pytest.raises(TypeError):
        ro_residual_curvature(D, T, SOFT, True, 0.0)
    with pytest.raises(TypeError):
        ro_masing_moment(D, T, SOFT, KR, None)
    with pytest.raises(TypeError):
        ro_straightener_curvature_for_zero_residual(D, T, SOFT, "0.125")
    with pytest.raises(TypeError):
        ro_straightener_curvature_for_zero_residual(D, T, 450e6, KR)
    # NumPy scalars are accepted.
    assert ro_residual_curvature(D, T, SOFT, np.float32(KR), np.int32(0)) == pytest.approx(
        ro_residual_curvature(D, T, SOFT, float(np.float32(KR)), 0.0)
    )


# --- after-merge read of #6666 -------------------------------------------------


@pytest.mark.parametrize(
    "bad",
    [
        None,
        "4.5e8",
        True,
        np.array([True, False]),
        np.datetime64("2026-12-24"),
        np.timedelta64(100, "s"),
        np.timedelta64("NaT"),
        complex(4.5e8, 0.0),
        np.array([None, None, None]),  # a fully missing column
    ],
)
def test_strain_refuses_non_numbers(bad):
    with pytest.raises(TypeError):
        SOFT.strain(bad)


@pytest.mark.parametrize("bad", [float("nan"), float("inf"), np.array([np.nan, np.nan, np.nan])])
def test_strain_and_stress_refuse_non_finite(bad):
    with pytest.raises(ValueError):
        SOFT.strain(bad)
    with pytest.raises(ValueError):
        SOFT.stress(bad)


def test_numpy_integer_and_empty_inputs():
    # sigma_r = 450e6 Pa gives eps = sigma/E + eps_o = 450e6/207e9 + 0.002.
    assert SOFT.strain(np.int64(450_000_000)) == pytest.approx(SY / E + 0.002, rel=1e-15)
    assert SOFT.strain(np.uint32(450_000_000)) == pytest.approx(SY / E + 0.002, rel=1e-15)
    assert SOFT.stress(np.int8(0)) == 0.0
    assert SOFT.stress(np.array([0, 0], dtype=np.uint16)).tolist() == [0.0, 0.0]
    assert SOFT.strain([]).shape == (0,)
    assert SOFT.stress([]).shape == (0,)


def test_stress_converges_where_logs_exceed_float_resolution():
    # |ln eps| >= 64 makes one ulp of ln eps >= 1.4e-14, finer than the old stop.
    soft15 = RambergOsgood(E, SY, 0.002, 1.5)
    # Elastic: M = E I k = 207e9 * 9.390e-5 * 1e-25 = 1.944e-18 N m.
    assert ro_moment(D, T, soft15, 1e-25) == pytest.approx(E * I_SEC * 1e-25, rel=1e-10)
    # n = 1.1 is not elastic even here (q/p ~ sigma^0.1 is 13 % at k = 1e-10), so
    # check that the moment exists, stays below E I k and rises with k.
    soft11 = RambergOsgood(E, SY, 0.002, 1.1)
    ks = np.logspace(-40, -10, 61)
    ratio = np.array([ro_moment(D, T, soft11, k) / (E * I_SEC * k) for k in ks])
    assert np.all((ratio > 0.0) & (ratio <= 1.0))
    assert np.all(np.diff(ratio * ks) > 0.0)
    # Subnormal strains: elastic, sigma = E eps (5.2e-311 * 207e9 = 1.0764e-299).
    for eps in (5.2e-311, 3.8e-309):
        assert SOFT.stress(eps) == pytest.approx(E * eps, rel=1e-12)


@pytest.mark.parametrize("n", [1.0001, 1.1, 1.5, 2.0, 10.0, 400.0, 5000.0])
def test_round_trip_over_the_float_range(n):
    mat = RambergOsgood(E, SY, 0.002, n)
    a = np.logspace(-300, 300, 601)
    a = a[a < 1e280] if n < 1.05 else a  # n -> 1: sigma ~ sr (a/eps_o)^(1/n) overflows
    sig = mat.stress(a)
    assert np.all(np.isfinite(sig))
    assert np.allclose(mat.strain(sig) / a, 1.0, rtol=1e-11, atol=0.0)
    if n >= 1.05:
        assert np.isfinite(mat.stress(1.7e308))


def test_stress_where_sigma_over_sr_leaves_the_normal_range():
    # E / sr = 444.4..., not an integer, so the elastic quotient is inexact.
    # Strain 5e-324 is elastic: sigma = E eps = 200e9 * 4.94e-324 = 9.8813e-313
    # (a subnormal; within one subnormal step of the exact value).
    mat = RambergOsgood(200e9, SY, 0.002, 10.0)
    assert mat.stress(5e-324) == pytest.approx(200e9 * 5e-324, rel=0.0, abs=5e-324)
    # 1e-318 * 200e9 = 2.0e-307, a normal stress built from sigma / sr = 4.4e-316.
    assert mat.stress(1e-318) == pytest.approx(200e9 * 1e-318, rel=1e-12)
    # Odd, and vector equals scalar across the switch at |u| = 700.
    a = np.array([5e-324, -1e-318, 1e-300, 0.01, np.int64(1)])
    assert np.array_equal(mat.stress(a), [mat.stress(x) for x in a])
    # sr < 1 (inputs in GPa): sigma = 1e306 / (1/207 + 0.002/0.45) = 1.078125e308
    # in the n -> 1 limit; n = 1 + 1e-12 gives 1.0781249996331e308 (60-digit
    # bisection). It is finite, though sigma / sr = 2.4e308 is not.
    gpa = RambergOsgood(207.0, 0.45, 0.002, 1 + 1e-12)
    assert gpa.stress(1e306) == pytest.approx(1.0781249996331e308, rel=1e-12)
    assert gpa.stress(np.array([-1e306])) == pytest.approx([-1.0781249996331e308], rel=1e-12)


def test_stress_beyond_float_range_raises_overflow():
    # n = 1.0001: sigma = 450e6 (1.7e308 / 0.002)^(1/1.0001) ~ 1e319 > 1.8e308.
    with pytest.raises(OverflowError):
        RambergOsgood(E, SY, 0.002, 1.0001).stress(1.7e308)


@pytest.mark.parametrize(
    "fn",
    [
        lambda e: None,
        lambda e: np.full_like(e, np.nan),
        lambda e: 1.0,  # scalar: not vectorised
        lambda e: np.array([]),
    ],
)
def test_tube_moment_checks_the_stress_function(fn):
    with pytest.raises(ValueError):
        tube_moment_from_stress(D, T, fn, 0.01)


# --- after-merge read of #6689 -------------------------------------------------


@pytest.mark.parametrize(
    "d, t, exc",
    [
        (None, T, TypeError),
        (float("nan"), T, ValueError),
        (np.array([None, None, None]), T, TypeError),  # a fully missing column
        (D, None, TypeError),
        (D, float("nan"), ValueError),
        (-1.0, T, ValueError),
        ("x", T, TypeError),
        (D, D, ValueError),  # wall thicker than the outer radius
    ],
)
@pytest.mark.parametrize("kr", [0.0, -0.0, np.int64(0)])
def test_straightener_checks_the_tube_at_zero_reel_curvature(d, t, exc, kr):
    with pytest.raises(exc):
        ro_straightener_curvature_for_zero_residual(d, t, SOFT, kr)


def test_straightener_zero_reel_curvature_with_numpy_integer_tube():
    # NumPy integer dimensions (a 1 m tube, wall 0 m is refused) still pass.
    assert ro_straightener_curvature_for_zero_residual(np.int64(1), np.float64(T), SOFT, np.int32(0)) == 0.0


def test_residual_mirrors_for_negative_reel_curvature():
    for ks in (KR, 0.0, -0.01, -KR):
        assert ro_residual_curvature(D, T, SOFT, -KR, -ks) == pytest.approx(
            -ro_residual_curvature(D, T, SOFT, KR, ks), rel=1e-12, abs=1e-15
        )


# --- after-merge read of #6882 -------------------------------------------------

# np.timedelta64 subclasses np.signedinteger, so it passed numbers.Real, and
# float() returns the raw count for the "ns" and generic units.
TIMES = [np.timedelta64(1, "ns"), np.timedelta64(1), np.timedelta64(1, "s"), np.timedelta64("NaT")]


@pytest.mark.parametrize("bad", TIMES)
@pytest.mark.parametrize("kr", [0.0, KR])
def test_straightener_refuses_a_time_as_the_diameter(bad, kr):
    with pytest.raises(TypeError, match="real number"):
        ro_straightener_curvature_for_zero_residual(bad, T, SOFT, kr)


@pytest.mark.parametrize("bad", TIMES)
def test_straightener_refuses_a_time_as_the_wall_or_reel_curvature(bad):
    with pytest.raises(TypeError, match="real number"):
        ro_straightener_curvature_for_zero_residual(D, bad, SOFT, KR)
    with pytest.raises(TypeError, match="real number"):
        ro_straightener_curvature_for_zero_residual(D, T, SOFT, bad)


@pytest.mark.parametrize("bad", [np.timedelta64(1, "ns"), np.timedelta64(1)])
def test_scalar_guard_refuses_times_elsewhere(bad):
    with pytest.raises(TypeError, match="real number"):
        ro_moment(D, T, SOFT, bad)
    with pytest.raises(TypeError, match="real number"):
        ro_masing_moment(D, T, SOFT, KR, bad)
    with pytest.raises(TypeError, match="real number"):
        ro_residual_curvature(D, T, SOFT, KR, bad)
    with pytest.raises(TypeError, match="real number"):
        tube_moment_from_stress(D, T, SOFT.stress, bad)
    with pytest.raises(TypeError, match="real number"):
        RambergOsgood(E, SY, 0.002, bad)


def test_numpy_integers_still_pass_the_scalar_guard():
    # np.int64 and np.uint8 are real numbers, not times: 1 m tube, wall T, kr = 0.
    assert ro_straightener_curvature_for_zero_residual(np.int64(1), T, SOFT, np.uint8(0)) == 0.0


def test_missing_stress_cannot_contribute_to_moment():
    with pytest.raises(ValueError, match="masked"):
        tube_moment_from_stress(.30, .02, lambda x: np.ma.masked_where(abs(x) > .002, 200e9*x), .1)


@pytest.mark.parametrize("bad", [[.004, False], np.ma.array([.002], mask=[True])])
def test_invalid_strain_entries(bad):
    material = RambergOsgood(200e9, 400e6, .002, 10)
    with pytest.raises(TypeError):
        material.stress(bad)


def test_list_of_masked_strain_rows_is_refused():
    # #8944 review round 2, point 3: the old guard returned 334.032 MPa here.
    material = RambergOsgood(200e9, 400e6, .002, 10)
    with pytest.raises(TypeError, match="masked"):
        material.stress([np.ma.array([.002], mask=[True])])
    with pytest.raises(TypeError, match="masked"):
        material.strain([np.ma.array([4e8], mask=[True])])


def test_list_of_masked_stress_rows_cannot_contribute_to_moment():
    # #8944 review round 2, point 3: the old guard returned 3,465,805 N m.
    with pytest.raises(ValueError, match="finite numbers"):
        tube_moment_from_stress(
            .30, .02, lambda x: list(np.ma.masked_where(abs(x) > .002, 200e9 * x)), .1)


@pytest.mark.parametrize("bad", [np.ma.masked, np.ma.array(0.1, mask=True), np.timedelta64(1, "s")])
def test_masked_or_time_curvature_is_refused(bad):
    with pytest.raises(TypeError):
        tube_moment_from_stress(.30, .02, lambda x: 200e9 * x, bad)


def test_int32_curvature_and_strain_pass():
    material = RambergOsgood(200e9, 400e6, .002, 10)
    assert tube_moment_from_stress(.30, .02, lambda x: 200e9 * x, np.int32(0)) == 0.0
    assert material.stress(np.array([0], dtype=np.int32)).tolist() == [0.0]
