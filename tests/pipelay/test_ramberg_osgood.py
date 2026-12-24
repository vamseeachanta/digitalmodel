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
