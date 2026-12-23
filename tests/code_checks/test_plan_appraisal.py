"""Tests for the packet-driven plan-appraisal runner (issue #5825, slice 1).

Expected capacities are hand-computed from the closed-form DNV-OS-F101
formulas with generic round-number inputs (mm / MPa); no project data.
"""

import json
import math

import numpy as np
import pytest

from digitalmodel.code_checks.dnv_os_f101 import collapse_pressure
from digitalmodel.code_checks.plan_appraisal import run_appraisal

# Pb = (2 t / (D - t)) * min(fy, fu/1.15) * 2/sqrt(3); D=500, t=20, fy=450
PB = (2.0 * 20.0 / 480.0) * 450.0 * (2.0 / math.sqrt(3.0))
PC = collapse_pressure(500.0, 20.0, 450.0, 207000.0, ovality=0.005)


def _packet(**case):
    base = {"name": "operation", "internal_pressure": 30.0, "external_pressure": 5.0}
    base.update(case)
    return {
        "code": "DNV-ST-F101",
        "pipe": {
            "diameter": 500.0,
            "t": 20.0,
            "SMYS": 450.0,
            "Fu": 535.0,
            "E": 207000.0,
        },
        "load_cases": [base],
    }


def _row(result, check):
    return next(r for r in result["checks"] if r["check"] == check)


def test_pressure_containment_matches_hand_calculation():
    row = _row(run_appraisal(_packet()), "pressure_containment")
    assert row["capacity"] == pytest.approx(PB)
    assert row["demand"] == pytest.approx(25.0)
    assert row["utilization"] == pytest.approx(25.0 / PB)
    assert row["passes"] is True
    assert "DNV-OS-F101" in row["reference"]


def test_collapse_uses_external_pressure_and_governs_when_shallow_internal():
    result = run_appraisal(_packet(internal_pressure=0.0, external_pressure=20.0))
    row = _row(result, "collapse")
    assert row["capacity"] == pytest.approx(PC)
    assert row["utilization"] == pytest.approx(20.0 / PC)
    assert result["governing"]["check"] == "collapse"


def test_resistance_factor_scales_utilization():
    result = run_appraisal(_packet(resistance_factor=1.308))
    assert _row(result, "pressure_containment")["utilization"] == pytest.approx(
        1.308 * 25.0 / PB
    )


def test_seeded_submitted_error_is_flagged_and_correct_ratio_is_not():
    correct = 25.0 / PB
    case = {"submitted": {"pressure_containment": correct * 0.9, "collapse": 5.0 / PC}}
    result = run_appraisal(_packet(**case))
    pc_row = _row(result, "pressure_containment")
    assert pc_row["delta"] == pytest.approx(-0.1 * correct)
    assert pc_row["discrepancy"] is True
    assert _row(result, "collapse")["discrepancy"] is False
    assert result["discrepancies"] == 1


def test_missing_submitted_ratio_gives_no_delta():
    row = _row(run_appraisal(_packet()), "collapse")
    assert row["delta"] is None and row["discrepancy"] is None


def test_failing_case_reported():
    result = run_appraisal(_packet(internal_pressure=60.0, external_pressure=0.0))
    assert result["passes"] is False
    assert result["governing"]["check"] == "pressure_containment"


def test_numpy_integer_inputs_accepted_and_json_serialisable():
    packet = _packet(internal_pressure=np.int32(30), external_pressure=np.int64(5))
    packet["pipe"]["t"] = np.int32(20)
    result = run_appraisal(packet)
    assert _row(result, "pressure_containment")["utilization"] == pytest.approx(
        25.0 / PB
    )
    json.dumps(result)


@pytest.mark.parametrize("value", [float("nan"), float("inf"), "abc", None])
def test_non_finite_pipe_input_rejected(value):
    packet = _packet()
    packet["pipe"]["SMYS"] = value
    with pytest.raises(ValueError, match="SMYS"):
        run_appraisal(packet)


def test_nan_submitted_ratio_rejected():
    with pytest.raises(ValueError, match="submitted"):
        run_appraisal(_packet(submitted={"collapse": float("nan")}))


def test_missing_pipe_field_named():
    packet = _packet()
    del packet["pipe"]["E"]
    with pytest.raises(ValueError, match="E"):
        run_appraisal(packet)


def test_empty_load_cases_rejected():
    packet = _packet()
    packet["load_cases"] = []
    with pytest.raises(ValueError, match="load_cases"):
        run_appraisal(packet)


def test_unsupported_code_fails_closed():
    packet = _packet()
    packet["code"] = "AISC-360"
    with pytest.raises(ValueError, match="unsupported code"):
        run_appraisal(packet)


def test_collapse_demand_uses_min_internal_pressure_not_operating_pressure():
    result = run_appraisal(_packet(min_internal_pressure=2.0))
    assert _row(result, "collapse")["demand"] == pytest.approx(3.0)
    assert _row(run_appraisal(_packet()), "collapse")["demand"] == pytest.approx(5.0)
