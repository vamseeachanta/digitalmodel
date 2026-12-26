"""#6406: a through-wall defect (d = t) has no burst capacity in B31G.

Original B31G (A/A0 = 2/3 d/t) and Modified B31G (A/A0 = 0.85 d/t) leave
A/A0 below 1 at d = t, so the area form kept a ligament that is not there and
returned a positive failure pressure for a hole. Both now return 0 at d >= t.
Partial depths keep the formula value (and the d/t > 0.80 flag).
"""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.asset_integrity.corroded_pipe import b31g_original, modified_b31g

# Issue example: D 24 in, t 0.48 in, L = 2 sqrt(D t) (z = 4), SMYS 65,000 psi.
D, T, SMYS = 24.0, 0.48, 65_000.0
L_Z4 = 2.0 * math.sqrt(D * T)


def test_b31g_original_through_wall_issue_example_is_zero():
    # Unfixed: 2860 x (1/3) / (1 - (2/3)/sqrt(4.2)) = 1412.97 psi.
    r = b31g_original(D, T, T, L_Z4, SMYS)
    assert r.failure_pressure_psi == 0.0
    assert r.safe_pressure_psi == 0.0
    assert r.rsf == 0.0
    assert r.intact_pressure_psi == pytest.approx(2860.0, rel=1e-12)


def test_modified_b31g_through_wall_issue_example_is_zero():
    # Unfixed: 3000 x 0.15 / (1 - 0.85/1.85903) = 829.08 psi.
    r = modified_b31g(D, T, T, L_Z4, SMYS)
    assert r.failure_pressure_psi == 0.0
    assert r.safe_pressure_psi == 0.0
    assert r.rsf == 0.0
    assert r.intact_pressure_psi == pytest.approx(3000.0, rel=1e-12)


@pytest.mark.parametrize(
    "fn, z",
    [(b31g_original, z) for z in (0.01, 1.0, 4.0, 20.0)]
    + [(modified_b31g, z) for z in (0.01, 1.0, 4.0, 20.0, 50.0, 51.0, 200.0)],
)
def test_through_wall_is_zero_for_every_folias_branch(fn, z):
    L = math.sqrt(z * D * T)
    r = fn(D, T, T, L, SMYS)
    assert r.failure_pressure_psi == 0.0
    assert r.applicability.ok is False  # still flagged outside d/t <= 0.80


def test_through_wall_with_maop_is_rejected_not_unknown():
    # Unfixed: safe 1016.5 psi >= MAOP 100 outside applicability gave None.
    for fn in (b31g_original, modified_b31g):
        r = fn(D, T, T, L_Z4, SMYS, maop_psi=100.0)
        assert r.acceptable is False
        assert r.details["acceptance_status"] == "not_evaluated_outside_applicability"


@pytest.mark.parametrize("cast", [np.int32, np.int64, np.float32])
def test_through_wall_numpy_scalars(cast):
    # D 24, t 1, d 1, L 3 (z = 0.375), SMYS 52,000: unfixed values were positive.
    args = (cast(24), cast(1), cast(1), cast(3), cast(52_000))
    for fn in (b31g_original, modified_b31g):
        assert fn(*args).failure_pressure_psi == 0.0


def test_partial_depth_keeps_formula_value():
    # Guard (passes before and after): d/t = 0.9 is not a hole.
    d = 0.9 * T
    m = math.sqrt(1.0 + 0.8 * 4.0)
    ar = (2.0 / 3.0) * 0.9
    hand = 2860.0 * (1.0 - ar) / (1.0 - ar / m)  # 1617.58 psi
    r = b31g_original(D, T, d, L_Z4, SMYS)
    assert r.failure_pressure_psi == pytest.approx(hand, rel=1e-12)
    assert r.failure_pressure_psi > 0.0
    assert modified_b31g(D, T, d, L_Z4, SMYS).failure_pressure_psi > 0.0


@pytest.mark.parametrize("bad", [float("nan"), None, True, "0.48", 0.49, np.float64("inf")])
def test_bad_depth_refused_at_boundary(bad):
    # Guard (passes before and after): the boundary already refuses these.
    for fn in (b31g_original, modified_b31g):
        with pytest.raises((TypeError, ValueError), match="defect depth"):
            fn(D, T, bad, L_Z4, SMYS)
