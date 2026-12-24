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
    assert RambergOsgood(np.int32(207_000_000_000 // 1000) * 1000, SY, 0.002, np.int32(10))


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
