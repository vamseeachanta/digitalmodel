"""Tests for the packet-driven plan-appraisal runner (issue #5825, slice 1).

Expected capacities are hand-computed from the closed-form DNV-OS-F101
formulas with generic round-number inputs (mm / MPa); no project data. PC is
pinned to an independent bisection of the collapse cubic, not taken from the
production function.
"""

import json
import math

import numpy as np
import pytest

from digitalmodel.code_checks.plan_appraisal import run_appraisal

# Pb = (2 t / (D - t)) * min(fy, fu/1.15) * 2/sqrt(3); D=500, t=20, fy=450
PB = (2.0 * 20.0 / 480.0) * 450.0 * (2.0 / math.sqrt(3.0))
# Pel = 2 E (t/D)^3 / (1 - nu^2) = 2*207000*0.04^3/0.91 = 29.11648352
# Pp = fy * 2t/D = 450 * 0.08 = 36; f0 = 0.005, D/t = 25.
# Smallest root on [0, Pel] of (x - Pel)(x^2 - Pp^2) - x Pel Pp f0 D/t.
PC = 24.50173434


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
    assert row["capacity"] == pytest.approx(PC, abs=1e-8)
    assert row["utilization"] == pytest.approx(20.0 / PC)
    assert result["governing"]["check"] == "collapse"


def test_resistance_factor_scales_utilization():
    factors = {"pressure_containment": 1.308, "collapse": 1.308}
    result = run_appraisal(_packet(resistance_factors=factors))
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


# --- second-reader round 1 -------------------------------------------------


def test_min_internal_pressure_above_case_pressure_rejected():
    # 0 / 30 / 10 would credit 10 MPa the case never has: 20/PC = 0.816269 pass.
    with pytest.raises(ValueError, match="min_internal_pressure"):
        run_appraisal(
            _packet(internal_pressure=0.0, external_pressure=30.0,
                    min_internal_pressure=10.0)
        )  # fmt: skip


def test_without_conflicting_minimum_collapse_fails():
    result = run_appraisal(_packet(internal_pressure=0.0, external_pressure=30.0))
    row = _row(result, "collapse")
    assert row["utilization"] == pytest.approx(1.224403, abs=1e-6)
    assert row["passes"] is False and result["passes"] is False


@pytest.mark.parametrize("field", ["internal_pressure", "external_pressure",
                                   "min_internal_pressure"])  # fmt: skip
@pytest.mark.parametrize("value", [-1.0, float("nan"), None, np.int32(-2)])
def test_negative_or_non_finite_pressure_rejected(field, value):
    with pytest.raises(ValueError, match=field):
        run_appraisal(_packet(**{field: value}))


def test_min_internal_pressure_equal_to_case_pressure_allowed():
    row = _row(run_appraisal(_packet(min_internal_pressure=np.int32(30))), "collapse")
    assert row["demand"] == 0.0


def test_separate_factors_per_check():
    # Containment 1.15 x 1.138 = 1.3087, collapse 1.15 x 1.14 = 1.311 (medium
    # class, demonstration values). 18.7 * 1.311 / 24.50173434 = 1.000570.
    case = {"internal_pressure": 30.0, "external_pressure": 18.7,
            "resistance_factors": {"pressure_containment": 1.3087,
                                   "collapse": 1.311}}  # fmt: skip
    result = run_appraisal(_packet(**case))
    collapse = _row(result, "collapse")
    containment = _row(result, "pressure_containment")
    assert collapse["resistance_factor"] == 1.311
    assert containment["resistance_factor"] == 1.3087
    assert collapse["utilization"] == pytest.approx(1.000570, abs=1e-6)
    assert containment["utilization"] == pytest.approx(1.3087 * 11.3 / PB)
    assert collapse["passes"] is False
    assert result["basis"] == "factored code check"
    assert result["code_pass"] is False


def test_single_resistance_factor_key_rejected():
    # One factor for both checks could pass collapse at 0.998815.
    with pytest.raises(ValueError, match="resistance_factor"):
        run_appraisal(_packet(external_pressure=18.7, resistance_factor=1.3087))


def test_omitted_factors_are_an_unfactored_screen_not_a_code_pass():
    result = run_appraisal(_packet())
    assert result["passes"] is True
    assert result["basis"] == "unfactored screen"
    assert result["code_pass"] is None
    assert all(r["basis"] == "unfactored screen" for r in result["checks"])
    assert all(r["resistance_factor"] == 1.0 for r in result["checks"])


def test_partly_factored_case_is_still_a_screen():
    result = run_appraisal(_packet(resistance_factors={"collapse": np.int32(2)}))
    assert _row(result, "collapse")["utilization"] == pytest.approx(10.0 / PC)
    assert _row(result, "pressure_containment")["basis"] == "unfactored screen"
    assert result["code_pass"] is None


@pytest.mark.parametrize("factors", [
    {"collpase": 1.3}, {"collapse": 0.9}, {"collapse": float("nan")},
    {"collapse": None}, [1.3], 1.3, None,
])  # fmt: skip
def test_malformed_resistance_factors_rejected(factors):
    with pytest.raises(ValueError, match="resistance_factors"):
        run_appraisal(_packet(resistance_factors=factors))


@pytest.mark.parametrize("submitted", [
    {"collpase": 1.5}, {"collpase": float("nan")}, {"collapse": None},
    {"collapse": "0.2"}, {"collapse": True}, {"collapse": float("inf")},
    [0.2], 0.2, None,
])  # fmt: skip
def test_malformed_submission_rejected(submitted):
    with pytest.raises(ValueError, match="submitted"):
        run_appraisal(_packet(submitted=submitted))


def test_corrected_submission_key_gives_one_discrepancy():
    result = run_appraisal(_packet(submitted={"collapse": 1.5}))
    row = _row(result, "collapse")
    assert row["delta"] == pytest.approx(1.29593281, abs=1e-8)
    assert result["discrepancies"] == 1
    assert result["submission_agrees"] is False
    assert result["passes"] is True  # physical result kept apart


def test_no_submission_reports_comparison_as_absent():
    result = run_appraisal(_packet())
    assert result["submitted_checks"] == 0
    assert result["submission_agrees"] is None
    numpy_ok = run_appraisal(_packet(submitted={"collapse": np.float32(5.0 / PC)}))
    assert numpy_ok["submission_agrees"] is True


@pytest.mark.parametrize("where, key", [
    ("case", "min_internal_presure"), ("pipe", "ovalty"), ("packet", "tolerence"),
])  # fmt: skip
def test_unknown_keys_rejected(where, key):
    packet = _packet()
    block = {"case": packet["load_cases"][0], "pipe": packet["pipe"],
             "packet": packet}[where]  # fmt: skip
    block[key] = 1.0
    with pytest.raises(ValueError, match="unknown keys"):
        run_appraisal(packet)


def test_output_states_basis_and_unverified_clauses():
    result = run_appraisal(_packet())
    basis = result["calculation_basis"]
    assert basis["clauses_verified"] is False
    assert basis["code_requested"] == "DNV-ST-F101"
    assert basis["assumptions"]["ovality"] == 0.005
    assert basis["assumptions"]["alpha_fab"] == 1.0
    assert all("not verified" in r["reference"] for r in result["checks"])
    json.dumps(result)


# --- second reader, after-merge read (follow-up to #5946) -------------------
# DNV-OS-F101 (Oct 2013) Table 5-2 (p.68): gamma_m = 1.15 (SLS/ULS/ALS).
# Table 5-3 (p.69) gamma_SC low/medium/high: containment 1.046/1.138/1.308,
# other 1.04/1.14/1.26. Products: containment 1.2029/1.3087/1.5042,
# collapse 1.196/1.311/1.449.


def _deep(**factors):
    return _packet(internal_pressure=0.0, external_pressure=22.0,
                   resistance_factors=factors)  # fmt: skip


@pytest.mark.parametrize("pc, col", [
    (1, 1), (1.0, 1.0), (1.1, 1.1), (np.int64(1), np.int32(1)),
    (1.3087, 1.3087),  # containment value copied onto collapse
    (1.2029, 1.311),  # low containment with medium collapse: two classes
    (1.6, 1.6),  # above every class, still not a tabulated pair
])  # fmt: skip
def test_point1_non_tabulated_factor_is_a_screen_not_a_code_pass(pc, col):
    # 22/24.50173434 = 0.8978956 with factor 1: passes, but no code pass.
    result = run_appraisal(_deep(pressure_containment=pc, collapse=col))
    assert result["code_pass"] is None
    assert result["basis"] == "unfactored screen"
    assert all(r["safety_class"] is None for r in result["checks"])


def test_point1_factor_one_utilisation_is_still_reported():
    result = run_appraisal(_deep(pressure_containment=1, collapse=1))
    assert _row(result, "collapse")["utilization"] == pytest.approx(0.8978956, abs=1e-7)
    assert result["passes"] is True and result["code_pass"] is None


def test_point1_lowest_tabulated_pair_fails_the_same_pipe():
    # 1.196 * 22 = 26.312; 26.312 / 24.50173434 = 1.0738832.
    result = run_appraisal(_deep(pressure_containment=1.2029, collapse=1.196))
    row = _row(result, "collapse")
    assert row["utilization"] == pytest.approx(1.0738832, abs=1e-7)
    assert row["safety_class"] == "low"
    assert result["basis"] == "factored code check"
    assert result["code_pass"] is False


@pytest.mark.parametrize("cls, pc, col", [
    ("low", 1.15 * 1.046, 1.15 * 1.04),
    ("medium", np.float32(1.3087), np.float32(1.311)),
    ("high", 1.5042, 1.449),
])  # fmt: skip
def test_point1_tabulated_pairs_are_code_checks(cls, pc, col):
    result = run_appraisal(_packet(resistance_factors={
        "pressure_containment": pc, "collapse": col}))  # fmt: skip
    assert {r["safety_class"] for r in result["checks"]} == {cls}
    assert result["code_pass"] is True
    # The tabulated value is used, so 1.15*1.046 and np.float32 match exactly.
    tab = {"low": (1.2029, 1.196), "medium": (1.3087, 1.311),
           "high": (1.5042, 1.449)}[cls]  # fmt: skip
    assert _row(result, "pressure_containment")["resistance_factor"] == tab[0]
    assert _row(result, "collapse")["resistance_factor"] == tab[1]


@pytest.mark.parametrize("value, used", [
    (0.001, 0.005), (0.0, 0.005), (0.004999, 0.005), (np.float32(0.001), 0.005),
    (0.005, 0.005), (0.0051, 0.0051), (np.int64(0), 0.005),
])  # fmt: skip
def test_point2_reported_ovality_is_the_one_the_solver_used(value, used):
    packet = _packet(internal_pressure=0.0, external_pressure=20.0)
    packet["pipe"]["ovality"] = value
    result = run_appraisal(packet)
    assumptions = result["calculation_basis"]["assumptions"]
    assert assumptions["ovality"] == used
    assert assumptions["ovality_input"] == pytest.approx(float(value))
    if used == 0.005:
        assert _row(result, "collapse")["capacity"] == pytest.approx(PC, abs=1e-8)


def test_point2_negative_ovality_rejected():
    packet = _packet()
    packet["pipe"]["ovality"] = -0.001
    with pytest.raises(ValueError, match="ovality"):
        run_appraisal(packet)


def test_point3_overflow_does_not_make_a_zero_submission_agree():
    # 2 * (1e308 - 5) / 43.30127019 = 4.6188e306, finite.
    result = run_appraisal(_packet(
        internal_pressure=1e308, resistance_factors={"pressure_containment": 2},
        submitted={"pressure_containment": 0}))  # fmt: skip
    row = _row(result, "pressure_containment")
    assert math.isfinite(row["utilization"])
    assert row["utilization"] == pytest.approx(2.0 * (1e308 / PB), rel=1e-12)
    assert row["utilization"] == pytest.approx(4.6188e306, rel=1e-4)
    assert row["discrepancy"] is True
    assert result["submission_agrees"] is False
    json.dumps(result, allow_nan=False)


def test_point3_submission_of_1e300_is_a_discrepancy():
    result = run_appraisal(_packet(
        internal_pressure=1e308, resistance_factors={"pressure_containment": 2},
        submitted={"pressure_containment": 1e300}))  # fmt: skip
    assert result["submission_agrees"] is False


def test_point3_unrepresentable_utilisation_refused():
    # Pb = (40/480) x min(1e-10, 1e-10/1.15) x 2/sqrt(3) = 8.367e-12 MPa; 1e308/Pb
    # overflows even without the factor: refuse, never report inf.
    packet = _packet(internal_pressure=1e308, external_pressure=0.0,
                     resistance_factors={"pressure_containment": 1.5042,
                                         "collapse": 1.449},
                     submitted={"pressure_containment": 0})  # fmt: skip
    packet["pipe"].update(SMYS=1e-10, Fu=1e-10)
    with pytest.raises(ValueError, match="utili"):
        run_appraisal(packet)


def test_point3_huge_integer_raises_value_error():
    with pytest.raises(ValueError, match="internal_pressure"):
        run_appraisal(_packet(internal_pressure=10**400))


_TIME_VALUES = [
    np.timedelta64(30, "ns"),
    np.timedelta64(30),
    np.timedelta64(30, "s"),
    np.timedelta64("NaT"),
    np.datetime64("NaT"),
    np.datetime64(30, "ns"),
    np.datetime64("2026-12-24"),
]


@pytest.mark.parametrize("value", _TIME_VALUES, ids=repr)
@pytest.mark.parametrize("field", ["internal_pressure", "external_pressure"])
def test_point4_time_value_refused_as_pressure(field, value):
    with pytest.raises(ValueError, match=field):
        run_appraisal(_packet(**{field: value}))


@pytest.mark.parametrize("value", _TIME_VALUES, ids=repr)
def test_point4_time_value_refused_as_wall_factor_or_submission(value):
    packet = _packet()
    packet["pipe"]["t"] = value
    with pytest.raises(ValueError, match="pipe.t"):
        run_appraisal(packet)
    with pytest.raises(ValueError, match="resistance_factors.collapse"):
        run_appraisal(_packet(resistance_factors={"collapse": value}))
    with pytest.raises(ValueError, match="submitted.collapse"):
        run_appraisal(_packet(submitted={"collapse": value}))


def test_point4_datetime_column_difference_refused():
    # What a datetime64[ns] column difference gives a caller.
    start = np.array(["2026-12-24T00:00:00"], dtype="datetime64[ns]")
    diff = (start + np.timedelta64(30, "ns") - start)[0]
    assert diff.dtype == np.dtype("m8[ns]")
    with pytest.raises(ValueError, match="time"):
        run_appraisal(_packet(internal_pressure=diff))


def test_numpy_integer_and_float_types_still_accepted():
    packet = _packet(internal_pressure=np.uint16(30), external_pressure=np.int8(5))
    packet["pipe"]["t"] = np.float32(20.0)
    row = _row(run_appraisal(packet), "pressure_containment")
    assert row["utilization"] == pytest.approx(25.0 / PB)


def test_docstring_names_local_incidental_pressure():
    import digitalmodel.code_checks.plan_appraisal as pa

    assert "p_li" in pa.__doc__
    result = run_appraisal(_packet())
    assert "p_li" in result["calculation_basis"]["assumptions"]["internal_pressure"]


def test_footnote_4_pair_is_a_stated_tool_assumption_not_a_code_pass():
    # Table 5-3 footnote 4: location class 1 may take medium containment
    # (1.15 x 1.138 = 1.3087) with high collapse (1.15 x 1.26 = 1.449).
    # The tool does not assess the pair and says so.
    import digitalmodel.code_checks.plan_appraisal as pa

    packet = _packet()
    packet["load_cases"][0]["resistance_factors"] = {
        "pressure_containment": 1.3087,
        "collapse": 1.449,
    }
    result = run_appraisal(packet)
    assert result["code_pass"] is None
    assert result["basis"] == "unfactored screen"
    note = result["calculation_basis"]["assumptions"]["safety_class"]
    assert "tool assumption" in note and "footnote 4" in note
    assert "footnote 4" in pa.__doc__ and "assumption of this tool" in pa.__doc__
