"""Revision M of the power module report: relay_coordination inputs (#7106).

F17: a negative or non-finite requested grading margin was accepted, so a
pair whose upstream relay trips first passed the coordination check.
F18: settings that cannot describe a relay (NaN or infinite minimum operate
current, negative or NaN restraint current, a non-positive instantaneous
pickup) were stored without error.
"""

import math
from pathlib import Path

import pytest

from digitalmodel.power.protection.relay_coordination import (
    CurveType,
    DifferentialRelay,
    OvercurrentRelay,
    RelayType,
    coordination_check,
    inverse_time_curve,
)


def _relay(relay_id, pickup, tds, curve=CurveType.VERY_INVERSE, inst=None):
    return OvercurrentRelay(relay_id, RelayType.OVERCURRENT_51, curve, pickup, tds, inst)


def test_guard_citations_point_to_the_merged_relay_checks():
    pack = Path(__file__).resolve().parents[3] / "src/digitalmodel/power/protection/docs/agent-pack.md"
    rows = pack.read_text(encoding="utf-8").splitlines()
    # The historical probes at 2aa19e88 predate the checks merged in #9074.
    revision = "4e6836999dd8bfeee3dfc0bd8dd437aa1c94dc06"
    for field, lines in [
        ("OvercurrentRelay.instantaneous_pickup_A", "L121-L127"),
        ("DifferentialRelay.minimum_operate_current_A", "L149-L157"),
        ("DifferentialRelay.restraint_current_A", "L150-L162"),
        ("coordination_check(", "L223-L261"),
    ]:
        row = next(line for line in rows if line.startswith("| `" + field))
        assert f"relay_coordination.py@{revision}:{lines}]" in row


def test_hand_case_very_inverse_grading():
    """H19: M = 10 at TDS 1 and M = 5 at TDS 2 on the module's VI equation."""
    down = _relay("down", 200.0, 1.0)
    up = _relay("up", 400.0, 2.0)
    t_down = 19.61 / (10.0**2 - 1.0) + 0.491
    t_up = 2.0 * (19.61 / (5.0**2 - 1.0) + 0.491)
    assert t_down == pytest.approx(0.689080808, rel=1e-9)
    assert t_up == pytest.approx(2.616166667, rel=1e-9)
    result = coordination_check(up, down, 2000.0)
    assert result["downstream_time_s"] == pytest.approx(t_down, rel=1e-12)
    assert result["upstream_time_s"] == pytest.approx(t_up, rel=1e-12)
    assert result["margin_s"] == pytest.approx(t_up - t_down, rel=1e-12)
    assert result["pass"] is True


@pytest.mark.parametrize("margin", [-2.0, math.nan, math.inf, -math.inf])
def test_requested_margin_must_be_finite_and_not_negative(margin):
    """F17: upstream faster than downstream by 1.5 s passed at min_margin_s = -2."""
    fast_up = _relay("up", 100.0, 0.5, CurveType.DEFINITE_TIME)
    slow_down = _relay("down", 100.0, 2.0, CurveType.DEFINITE_TIME)
    with pytest.raises(ValueError, match="min_margin_s"):
        coordination_check(fast_up, slow_down, 500.0, min_margin_s=margin)


def test_zero_margin_is_still_accepted():
    up = _relay("up", 100.0, 2.0, CurveType.DEFINITE_TIME)
    down = _relay("down", 100.0, 2.0, CurveType.DEFINITE_TIME)
    assert coordination_check(up, down, 500.0, min_margin_s=0.0)["pass"] is True


@pytest.mark.parametrize("value", [math.nan, math.inf])
def test_differential_minimum_operate_must_be_finite(value):
    with pytest.raises(ValueError, match="minimum_operate_current_A"):
        DifferentialRelay("87", 20.0, value, 100.0)


@pytest.mark.parametrize("value", [-1.0, math.nan, math.inf])
def test_differential_restraint_must_be_finite_and_not_negative(value):
    with pytest.raises(ValueError, match="restraint_current_A"):
        DifferentialRelay("87", 20.0, 10.0, value)


def test_differential_zero_restraint_is_accepted():
    assert DifferentialRelay("87", 20.0, 10.0, 0.0).restraint_current_A == 0.0


@pytest.mark.parametrize("value", [0.0, -5.0, math.nan, math.inf])
def test_instantaneous_pickup_must_be_positive_and_finite(value):
    with pytest.raises(ValueError, match="instantaneous_pickup_A"):
        _relay("50", 100.0, 1.0, inst=value)


def test_unset_instantaneous_pickup_is_accepted():
    assert _relay("51", 100.0, 1.0).instantaneous_pickup_A is None
    assert _relay("50", 100.0, 1.0, inst=1000.0).instantaneous_pickup_A == 1000.0


def test_valid_inputs_give_earlier_results():
    assert inverse_time_curve(500.0, 100.0, 1.0, CurveType.VERY_INVERSE) == pytest.approx(
        19.61 / 24.0 + 0.491, rel=1e-12
    )
