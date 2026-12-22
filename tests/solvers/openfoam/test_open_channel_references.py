"""Rehbock weir and Belanger jump references for OpenFOAM verification (#5619)."""

from __future__ import annotations

import math

import pytest

from digitalmodel.solvers.openfoam.validation.open_channel import (
    belanger_depth_ratio,
    belanger_jump,
    compare,
    jump_verification,
    mesh_study,
    rehbock_cd,
    rehbock_discharge,
    weir_verification,
)


def test_rehbock_hand_value():
    # H = 0.10 m, P = 0.50 m, b = 1.0 m, g = 9.81 m/s2:
    # Cd = 0.611 + 0.08 * 0.2 = 0.627
    # Q = 2/3 * 0.627 * 1.0 * sqrt(19.62) * 0.1**1.5
    #   = 0.418 * 4.429447 * 0.0316228 = 0.0585504 m3/s
    assert rehbock_cd(0.10, 0.50) == pytest.approx(0.627, abs=1e-12)
    assert rehbock_discharge(0.10, 0.50, 1.0) == pytest.approx(0.0585504, rel=1e-5)


def test_rehbock_scales_with_width_and_rejects_bad_input():
    q1 = rehbock_discharge(0.08, 0.3, 1.0)
    assert rehbock_discharge(0.08, 0.3, 0.25) == pytest.approx(q1 / 4)
    for bad in (0.0, -0.1, float("nan")):
        with pytest.raises(ValueError):
            rehbock_discharge(bad, 0.3, 1.0)


def test_belanger_hand_values():
    # Fr1 = 3: (sqrt(1 + 72) - 1) / 2 = (8.5440037 - 1) / 2 = 3.7720019
    assert belanger_depth_ratio(3.0) == pytest.approx(3.7720019, rel=1e-7)
    # Fr1 = 1 + tiny -> ratio -> 1 (critical flow has no jump)
    assert belanger_depth_ratio(1.0 + 1e-9) == pytest.approx(1.0, abs=1e-8)
    with pytest.raises(ValueError, match="Fr1 > 1"):
        belanger_depth_ratio(0.9)


def test_belanger_jump_from_depth_and_velocity():
    # y1 = 0.05 m, V1 = 2.0 m/s: Fr1 = 2 / sqrt(9.81 * 0.05) = 2.855686
    # ratio = (sqrt(1 + 8 * 8.154944) - 1) / 2 = (8.138768 - 1) / 2 = 3.569384
    # y2 = 0.05 * 3.569384 = 0.178469 m
    jump = belanger_jump(0.05, 2.0)
    assert jump.froude_1 == pytest.approx(2.855686, rel=1e-6)
    assert jump.y2_m == pytest.approx(0.05 * (math.sqrt(1 + 8 * jump.froude_1 ** 2) - 1) / 2)
    assert jump.y2_m == pytest.approx(0.178469, rel=1e-5)
    assert jump.head_loss_m == pytest.approx((jump.y2_m - 0.05) ** 3 / (4 * 0.05 * jump.y2_m))
    # Momentum flux per width is conserved across the jump: q V + g y^2 / 2.
    q = 0.05 * 2.0
    m1 = q * 2.0 + 9.81 * 0.05 ** 2 / 2
    m2 = q * (q / jump.y2_m) + 9.81 * jump.y2_m ** 2 / 2
    assert m2 == pytest.approx(m1, rel=1e-12)
    # Energy is lost, never gained: E1 - E2 equals the closed-form loss.
    e1 = 0.05 + 2.0 ** 2 / (2 * 9.81)
    e2 = jump.y2_m + (q / jump.y2_m) ** 2 / (2 * 9.81)
    assert e1 - e2 == pytest.approx(jump.head_loss_m, rel=1e-9)


def test_weir_verification_reports_a_miss_against_the_preset_limit():
    heads = [0.04, 0.06, 0.08, 0.10]
    ref = [rehbock_discharge(h, 0.3, 0.1) for h in heads]
    cfd = [ref[0] * 1.005, ref[1] * 0.99, ref[2] * 1.012, ref[3] * 1.03]
    result = weir_verification(heads, 0.3, 0.1, cfd, limit=0.02)
    assert [p["status"] for p in result["points"]] == ["pass", "pass", "pass", "fail"]
    assert result["verdict"] == "fail"
    assert result["max_abs_deviation"] == pytest.approx(0.03)
    assert result["limit"] == 0.02
    with pytest.raises(ValueError, match="four or more heads"):
        weir_verification(heads[:3], 0.3, 0.1, cfd[:3], limit=0.02)


def test_missing_value_is_not_evaluated_not_a_pass():
    result = compare([1.0, None], [1.0, 2.0], 0.01, label="x")
    assert result["verdict"] == "not evaluated"
    assert result["max_abs_deviation"] is None
    assert result["points"][1]["status"] == "not evaluated"


def test_jump_verification_pass():
    ref = belanger_jump(0.05, 2.0).y2_m
    result = jump_verification(0.05, 2.0, ref * 0.996, limit=0.01)
    assert result["verdict"] == "pass"
    assert result["max_abs_deviation"] == pytest.approx(0.004)
    assert result["reference"]["y2_m"] == pytest.approx(ref)


def test_mesh_study_needs_three_levels_and_returns_gci():
    # f = 1 + h**2 exactly: observed order 2, extrapolated value 1.
    sizes = [0.004, 0.002, 0.001]
    values = [1 + h ** 2 for h in sizes]
    gci = mesh_study(sizes, values)
    assert gci["p"] == pytest.approx(2.0, rel=1e-9)
    assert gci["f_ext"] == pytest.approx(1.0, rel=1e-12)
    with pytest.raises(ValueError, match="three mesh levels"):
        mesh_study(sizes[:2], values[:2])
