"""Literal synthetic regressions for the minimum-wall decision boundary."""

import math

import pytest

from digitalmodel.asset_integrity.assessment.ffs_decision import FFSDecision


@pytest.mark.parametrize(
    "measured, rate, rsf, expected",
    [
        pytest.param(0.390, None, 1.0, "REPAIR", id="below-unknown-rate"),
        pytest.param(0.390, 0.010, 1.0, "REPAIR", id="below-known-rate"),
        pytest.param(0.400, None, 1.0, "REPAIR", id="equal-unknown-rate"),
        pytest.param(0.400, 0.010, 1.0, "REPAIR", id="equal-known-rate"),
        pytest.param(0.390, 0.0, 1.0, "REPAIR", id="below-zero-rate"),
        pytest.param(0.400, 0.0, 1.0, "REPAIR", id="equal-zero-rate"),
        pytest.param(0.390, None, 0.92, "REPAIR", id="below-monitor-margin"),
        # Existing bands: derate_floor=0.50 <= 0.85 < allowable=0.90.
        pytest.param(0.390, None, 0.85, "RE_RATE", id="below-derate-band"),
        # Existing replacement band: 0.49 < derate_floor=0.50.
        pytest.param(0.390, None, 0.49, "REPLACE", id="below-replace-band"),
    ],
)
def test_wall_at_or_below_minimum_fails_screen(measured, rate, rsf, expected):
    result = FFSDecision.decide(
        "ACCEPT", "ACCEPT", rsf, 0.90, measured, 0.400, rate,
        design_pressure_psi=1000.0,
    )

    assert result["verdict"] == expected
    assert result["action"] == expected
    assert result["remaining_life_yr"] == 0.0
    reason = result["governing_criterion"]
    assert "at or below the required minimum" in reason
    assert f"t_mm={measured:.3f} in" in reason
    assert "t_min=0.400 in" in reason
    if expected == "REPAIR":
        # Existing short-life branch: 0.0 yr < repair_life_yr=2.0.
        assert "remaining life 0.0 yr is short" in reason
    if expected == "RE_RATE":
        assert "de-rating band [0.50, 0.90)" in reason
        assert "Re-rate to MAWP_r=944 psi" in reason
        assert result["rerated_mawp_psi"] == pytest.approx(944.4444444444445)
    assert result["rsf"] == result["margin"] == rsf
    assert result["rsf_a"] == result["margin_allowable"] == 0.90
    assert result["level2_verdict"] == "ACCEPT"
    assert result["corrosion_rate_in_per_yr"] == rate


@pytest.mark.parametrize(
    "rate, rsf, expected, life",
    [
        pytest.param(0.010, 1.0, "ACCEPT", 0.1, id="known-rate-accept"),
        pytest.param(0.0, 1.0, "ACCEPT", math.inf, id="zero-rate-accept"),
        pytest.param(0.010, 0.92, "MONITOR", 0.1, id="known-rate-monitor"),
        pytest.param(0.0, 0.92, "MONITOR", math.inf, id="zero-rate-monitor"),
    ],
)
def test_wall_above_minimum_retains_passing_screen(rate, rsf, expected, life):
    result = FFSDecision.decide(
        "ACCEPT", "ACCEPT", rsf, 0.90, 0.401, 0.400, rate,
    )

    assert result["verdict"] == expected
    assert result["remaining_life_yr"] == pytest.approx(life)
    assert "at or below the required minimum" not in result["governing_criterion"]


@pytest.mark.parametrize("invalid", [math.nan, math.inf, -math.inf])
@pytest.mark.parametrize("operand", ["measured", "required"])
def test_nonfinite_wall_still_escalates(invalid, operand):
    measured = invalid if operand == "measured" else 0.390
    required = invalid if operand == "required" else 0.400
    result = FFSDecision.decide(
        "ACCEPT", "ACCEPT", 1.0, 0.90, measured, required, 0.010,
        design_pressure_psi=1000.0,
    )

    assert result["verdict"] == "ESCALATE"
    assert math.isnan(result["remaining_life_yr"])
    assert result["rerated_mawp_psi"] is None
    assert "ffs.wall_not_evaluated" in result["applicability"]["flags"]


@pytest.mark.parametrize("rate", [math.nan, math.inf, -math.inf, -0.010])
@pytest.mark.parametrize("measured", [0.390, 0.400])
def test_invalid_rate_at_or_below_minimum_still_escalates(rate, measured):
    result = FFSDecision.decide(
        "ACCEPT", "ACCEPT", 1.0, 0.90, measured, 0.400, rate,
        design_pressure_psi=1000.0,
    )

    assert result["verdict"] == "ESCALATE"
    assert math.isnan(result["remaining_life_yr"])
    assert result["rerated_mawp_psi"] is None
    assert "ffs.corrosion_rate_not_evaluated" in result["applicability"]["flags"]
