"""Tests for the packet-driven plan-appraisal runner (issue #5825, slice 1).

Expected capacities are hand-computed from the closed-form DNV-OS-F101
formulas with generic round-number inputs (mm / MPa); no project data. PC is
pinned to an independent bisection of the collapse cubic, not taken from the
production function.
"""

import json
import math
from fractions import Fraction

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
    packet["code"] = "AASHTO-LRFD"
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
    # Pb = (40/480) x min(450, 1e-10/1.15) x 2/sqrt(3) = 8.367e-12 MPa; 1e308/Pb
    # overflows even without the factor: refuse, never report inf.
    packet = _packet(internal_pressure=1e308, external_pressure=0.0,
                     resistance_factors={"pressure_containment": 1.5042,
                                         "collapse": 1.449},
                     submitted={"pressure_containment": 0})  # fmt: skip
    # Isolate containment overflow from ill-conditioned collapse at tiny SMYS.
    packet["pipe"].update(Fu=1e-10)
    with pytest.raises(ValueError, match="pressure_containment utilisation"):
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


# --- second-reader round 2 -------------------------------------------------


@pytest.mark.parametrize("factors", [
    None,
    {"pressure_containment": 1, "collapse": 1},
    {"pressure_containment": np.int64(1), "collapse": np.int32(1)},
    {"pressure_containment": 1.2029, "collapse": 1.195},
])  # fmt: skip
def test_factors_below_code_minimum_are_not_a_code_pass(factors):
    # 22 / 24.50173434 = 0.897896 passes as supplied, but the lowest ULS
    # collapse factor 1.15 x 1.04 = 1.196 gives 26.312 / Pc = 1.073883, fail.
    case = {"internal_pressure": 0, "external_pressure": 22}
    if factors is not None:
        case["resistance_factors"] = factors
    result = run_appraisal(_packet(**case))
    assert result["passes"] is bool(factors is None or factors["collapse"] <= 1)
    assert result["code_pass"] is None
    assert result["basis"] == "unfactored screen"
    assert _row(result, "collapse")["basis"] == "unfactored screen"


def test_lowest_code_factors_give_a_factored_code_fail():
    case = {"internal_pressure": 0, "external_pressure": 22,
            "resistance_factors": {"pressure_containment": 1.2029,
                                   "collapse": 1.196}}  # fmt: skip
    result = run_appraisal(_packet(**case))
    assert _row(result, "collapse")["utilization"] == pytest.approx(1.0738832, abs=1e-7)
    assert result["basis"] == "factored code check"
    assert result["code_pass"] is False


def test_code_minimum_factors_are_reported():
    result = run_appraisal(_packet())
    assert _row(result, "collapse")["code_minimum_factor"] == 1.196
    assert _row(result, "pressure_containment")["code_minimum_factor"] == 1.2029


@pytest.mark.parametrize("ovality, effective, pc", [
    (0.001, 0.005, 24.50173434),
    (0, 0.005, 24.50173434),
    (np.float32(0.004), 0.005, 24.50173434),
    (np.int32(0), 0.005, 24.50173434),
    (0.005, 0.005, 24.50173434),
])  # fmt: skip
def test_reported_ovality_is_the_value_the_solver_used(ovality, effective, pc):
    # Pc at the raw 0.001 would be 27.73648153 (bisection); the solver floors
    # to 0.005, so the report must say 0.005 and keep the input separately.
    packet = _packet()
    packet["pipe"]["ovality"] = ovality
    result = run_appraisal(packet)
    assumptions = result["calculation_basis"]["assumptions"]
    assert assumptions["ovality"] == effective
    assert assumptions["ovality_input"] == pytest.approx(float(ovality))
    assert _row(result, "collapse")["capacity"] == pytest.approx(pc, abs=1e-8)
    json.dumps(result)


@pytest.mark.parametrize("value", [-0.001, float("nan"), None, "0.01"])
def test_bad_ovality_rejected_by_name(value):
    packet = _packet()
    packet["pipe"]["ovality"] = value
    with pytest.raises(ValueError, match="pipe.ovality"):
        run_appraisal(packet)


def test_large_finite_inputs_cannot_report_agreement():
    # Correct ratio 2 x (1e308 / 43.30127019) = 4.61880215e306; multiplying
    # first gives inf and inf > inf would hide the discrepancy.
    result = run_appraisal(
        _packet(internal_pressure=1e308,
                resistance_factors={"pressure_containment": 2},
                submitted={"pressure_containment": 0})
    )  # fmt: skip
    row = _row(result, "pressure_containment")
    assert row["utilization"] == pytest.approx(4.61880215e306, rel=1e-8)
    assert row["discrepancy"] is True
    assert result["submission_agrees"] is False
    assert result["passes"] is False


def test_unrepresentable_utilisation_rejected():
    with pytest.raises(ValueError, match="utilisation"):
        run_appraisal(
            _packet(internal_pressure=1.7e308,
                    resistance_factors={"pressure_containment": 1e10})
        )  # fmt: skip


def test_non_finite_capacity_rejected():
    packet = _packet()
    packet["pipe"]["E"] = 1e308  # Pel = 2 E (t/D)^3 overflows to inf
    with pytest.raises(ValueError, match="capacity|finite"):
        run_appraisal(packet)


@pytest.mark.parametrize("value", [-1, np.int32(-1), -1e-9])
def test_negative_submitted_ratio_rejected(value):
    with pytest.raises(ValueError, match="submitted"):
        run_appraisal(_packet(submitted={"collapse": value}))


# --- second-reader round 3 -------------------------------------------------


@pytest.mark.parametrize("collapse", [
    1.3087,  # medium containment product copied to collapse
    1.25, 1.5, 1.2029, np.float32(1.3087),
])  # fmt: skip
def test_factor_that_is_no_tabulated_collapse_value_is_a_screen(collapse):
    # 18.7 x 1.3087 / 24.50173434 = 24.47269 / Pc = 0.998815 passes as
    # supplied, but medium collapse 1.311 gives 24.5157 / Pc = 1.000570, fail.
    result = run_appraisal(
        _packet(external_pressure=18.7,
                resistance_factors={"pressure_containment": 1.3087,
                                    "collapse": collapse})
    )  # fmt: skip
    row = _row(result, "collapse")
    assert row["basis"] == "unfactored screen"
    assert row["safety_class"] is None
    assert result["code_pass"] is None
    if collapse == 1.3087:
        assert result["passes"] is True
        assert row["utilization"] == pytest.approx(0.998815, abs=1e-6)


def test_copied_medium_containment_factor_regression_pair():
    def run(collapse):
        return run_appraisal(
            _packet(external_pressure=18.7,
                    resistance_factors={"pressure_containment": 1.3087,
                                        "collapse": collapse})
        )  # fmt: skip

    copied, medium = run(1.3087), run(1.311)
    assert (copied["passes"], copied["code_pass"]) == (True, None)
    assert (medium["passes"], medium["code_pass"]) == (False, False)
    assert medium["governing"]["utilization"] == pytest.approx(1.000570, abs=1e-6)
    assert {r["safety_class"] for r in medium["checks"]} == {"medium"}


def test_mixed_safety_classes_in_one_case_are_a_screen():
    # The runner only assesses one class per case. Low containment (1.2029)
    # and medium collapse (1.311) together give a screen.
    result = run_appraisal(
        _packet(resistance_factors={"pressure_containment": 1.2029,
                                    "collapse": 1.311})
    )  # fmt: skip
    assert result["code_pass"] is None
    assert all(r["basis"] == "unfactored screen" for r in result["checks"])


@pytest.mark.parametrize("cls, containment, collapse", [
    ("low", 1.15 * 1.046, 1.15 * 1.04),
    ("low", 1.2029, 1.196),
    ("low", np.float32(1.2029), np.float32(1.196)),
    ("medium", 1.15 * 1.138, 1.15 * 1.14),
    ("medium", 1.3087, 1.311),
    ("medium", np.float32(1.3087), np.float32(1.311)),
])  # fmt: skip
def test_computed_products_match_like_the_literals(cls, containment, collapse):
    # 1.15 x 1.046 = 1.2028999999999999 in binary64, one step below 1.2029.
    # 22 x 1.196 / Pc = 26.312 / 24.50173434; 22 x 1.311 / Pc = 28.842 / Pc.
    result = run_appraisal(
        _packet(internal_pressure=0, external_pressure=22,
                resistance_factors={"pressure_containment": containment,
                                    "collapse": collapse})
    )  # fmt: skip
    row = _row(result, "collapse")
    assert row["basis"] == "factored code check"
    assert row["safety_class"] == cls
    expected = {"low": 1.073883164, "medium": 1.177141161}
    assert row["utilization"] == pytest.approx(expected[cls], abs=1e-8)
    assert result["code_pass"] is False
    json.dumps(result)


def test_computed_low_product_is_the_same_code_fail_as_the_literal():
    def run(containment):
        result = run_appraisal(
            _packet(internal_pressure=0, external_pressure=22,
                    resistance_factors={"pressure_containment": containment,
                                        "collapse": 1.15 * 1.04})
        )  # fmt: skip
        for row in result["checks"]:
            row.pop("resistance_factor_input")
        return result

    literal, computed = run(1.2029), run(1.15 * 1.046)
    assert literal["code_pass"] is False and computed["code_pass"] is False
    assert literal["checks"] == computed["checks"]


@pytest.mark.parametrize("containment, collapse", [
    (1.15 * 1.308, 1.15 * 1.26), (1.5042, 1.449),
    (np.float32(1.5042), np.float32(1.449)),
])  # fmt: skip
def test_high_class_is_a_factored_code_check(containment, collapse):
    # High class, ST table (Karamanos 2023, Table 8.2): containment 1.15 x
    # 1.308 = 1.5042, collapse 1.15 x 1.26 = 1.449. At 0 / 22 MPa collapse is
    # 22 x 1.449 / Pc = 31.878 / 24.50173434 = 1.301050756, a code failure.
    result = run_appraisal(
        _packet(internal_pressure=0, external_pressure=22,
                resistance_factors={"pressure_containment": containment,
                                    "collapse": collapse})
    )  # fmt: skip
    assert {r["safety_class"] for r in result["checks"]} == {"high"}
    assert _row(result, "collapse")["utilization"] == pytest.approx(
        1.301050756, abs=1e-8
    )
    assert (result["passes"], result["code_pass"]) == (False, False)


def test_tiny_demand_is_not_lost_to_underflow():
    # Demand 1e-322 is stored as 9.88131e-323; 1e308 x 9.88131e-323 / Pb =
    # 9.88131e-15 / 43.30127019 = 2.28199147e-16, above 1e-5 x 1e-12 = 1e-17.
    packet = _packet(internal_pressure=1e-322, external_pressure=0,
                     resistance_factors={"pressure_containment": 1e308},
                     submitted={"pressure_containment": 0})  # fmt: skip
    packet["tolerance"] = 1e-5
    result = run_appraisal(packet)
    row = _row(result, "pressure_containment")
    expected = 2.2819914689903195e-16
    assert row["utilization"] == pytest.approx(expected, rel=1e-12, abs=0)
    assert row["discrepancy"] is True
    assert result["submission_agrees"] is False


@pytest.mark.parametrize("p_i, gamma, expected", [
    (1e308, 2, 4.618802153517e306),  # 2 x 1e308 overflows if multiplied first
    (1e-322, 1e308, 2.2819914689903195e-16),  # 1e-322 / Pb underflows to 0
    (25.0, 1, 25.0 / PB),
])  # fmt: skip
def test_utilisation_is_exact_at_both_extremes(p_i, gamma, expected):
    result = run_appraisal(
        _packet(internal_pressure=p_i, external_pressure=0,
                resistance_factors={"pressure_containment": gamma})
    )  # fmt: skip
    utilization = _row(result, "pressure_containment")["utilization"]
    assert utilization == pytest.approx(expected, rel=1e-12, abs=0)


# --- second-reader round 4 -------------------------------------------------


def _near_unity(collapse):
    # 18.68934 x 1.311 = 24.50172474, below Pc = 24.50173434;
    # 18.68934 x 1.311001 = 24.50174342934, above Pc.
    return run_appraisal(
        _packet(internal_pressure=0, external_pressure=18.68934,
                resistance_factors={"pressure_containment": 1.3087,
                                    "collapse": collapse})
    )  # fmt: skip


def test_nearby_factor_is_not_replaced_by_the_tabulated_value():
    near = _near_unity(1.311001)
    row = _row(near, "collapse")
    assert row["resistance_factor"] == 1.311001
    assert row["safety_class"] is None
    # 24.50174342934 / 24.50173434364 = 1 + 9.0857e-6 / 24.5017 = 1.000000371
    assert row["utilization"] == pytest.approx(1.0000003708185092, rel=1e-12, abs=0)
    assert (near["passes"], near["code_pass"]) == (False, None)

    genuine = _near_unity(1.311)
    # 24.50172474 / Pc = 1 - 9.6036e-6 / 24.5017 = 0.999999608
    assert _row(genuine, "collapse")["utilization"] == pytest.approx(
        0.9999996080423017, rel=1e-12, abs=0
    )
    assert (genuine["passes"], genuine["code_pass"]) == (True, True)


@pytest.mark.parametrize("collapse", [
    1.311001, 1.3109995, 1.311 * (1 + 1e-7),
    math.nextafter(1.311, 2.0), math.nextafter(1.15 * 1.14, 0.0),
    np.float64(np.float32(1.311)) * (1 + 1e-9),
])  # fmt: skip
def test_only_exact_representations_of_a_tabulated_factor_match(collapse):
    assert _row(_near_unity(collapse), "collapse")["safety_class"] is None


@pytest.mark.parametrize("collapse", [
    1.311, 1.15 * 1.14, 1.14 * 1.15, np.float32(1.311),
    np.float32(np.float32(1.15) * np.float32(1.14)), np.float64(1.311),
])  # fmt: skip
def test_every_supported_representation_of_medium_collapse_matches(collapse):
    assert _row(_near_unity(collapse), "collapse")["safety_class"] == "medium"


def test_sub_ulp_exceedance_fails_although_reported_ratio_rounds_to_one():
    # Stored demand x 1.2029 = 43.3012701892219423 (binary64 inputs), above stored
    # Pb = 43.3012701892219383; the exact ratio is 1 + 9.4e-17.
    result = run_appraisal(
        _packet(internal_pressure=35.99739811224702, external_pressure=0,
                resistance_factors={"pressure_containment": 1.2029,
                                    "collapse": 1.196})
    )  # fmt: skip
    row = _row(result, "pressure_containment")
    exact = (Fraction(row["resistance_factor"]) * Fraction(row["demand"])
             / Fraction(row["capacity"]))  # fmt: skip
    assert exact > 1
    assert row["utilization"] == 1.0
    assert row["passes"] is False
    assert (result["passes"], result["code_pass"]) == (False, False)


@pytest.mark.parametrize("gamma", [1, 2, np.int32(4)])
def test_exact_unity_still_passes(gamma):
    # Demand Pb / gamma is exact for powers of two, so gamma x demand / Pb = 1.
    result = run_appraisal(
        _packet(internal_pressure=PB / int(gamma), external_pressure=0,
                resistance_factors={"pressure_containment": gamma})
    )  # fmt: skip
    row = _row(result, "pressure_containment")
    assert row["capacity"] == PB
    assert row["utilization"] == 1.0
    assert row["passes"] is True


def test_nan_factor_and_missing_pressure_still_raise():
    with pytest.raises(ValueError, match="finite"):
        _near_unity(float("nan"))
    packet = _packet()
    del packet["load_cases"][0]["external_pressure"]
    with pytest.raises(ValueError, match="external_pressure"):
        run_appraisal(packet)


_HIGH = {"pressure_containment": 1.5042, "collapse": 1.449}


def test_exceedance_lost_to_a_rounded_pressure_difference_fails():
    # 29 - 0.213089888829983 rounds to 28.786910111170016 in binary64, and
    # that x 1.5042 sits 6.1e-16 MPa below Pb; the exact difference x 1.5042
    # is 43.30127018922193903 > Pb = 43.30127018922193827 (ratio 1 + 1.8e-17).
    p_e = 0.213089888829983
    result = run_appraisal(
        _packet(internal_pressure=29, external_pressure=p_e,
                resistance_factors=_HIGH)
    )  # fmt: skip
    row = _row(result, "pressure_containment")
    exact = (Fraction(29) - Fraction(p_e)) * Fraction(1.5042) / Fraction(PB)
    assert exact > 1
    assert Fraction(29 - p_e) * Fraction(1.5042) / Fraction(PB) <= 1
    assert row["capacity"] == PB
    assert row["utilization"] == 1.0
    assert row["passes"] is False
    assert (result["passes"], result["code_pass"]) == (False, False)


@pytest.mark.parametrize("p_i, p_e", [
    (np.int32(29), 0.213089888829983),
    (29, np.float64(0.213089888829983)),
])  # fmt: skip
def test_exact_difference_holds_for_numpy_inputs(p_i, p_e):
    result = run_appraisal(
        _packet(internal_pressure=p_i, external_pressure=p_e,
                resistance_factors=_HIGH)
    )  # fmt: skip
    assert (result["passes"], result["code_pass"]) == (False, False)


def test_collapse_difference_is_exact_too():
    # Min internal pressure 0.1 and external 18.8: demand 18.7 is not exact in
    # binary64 but the exact difference still gives a finite, stated ratio.
    result = run_appraisal(
        _packet(internal_pressure=0.1, external_pressure=18.8,
                min_internal_pressure=0.1)
    )  # fmt: skip
    row = _row(result, "collapse")
    exact = (Fraction(18.8) - Fraction(0.1)) / Fraction(row["capacity"])
    assert row["utilization"] == float(exact)
    assert row["demand"] == float(Fraction(18.8) - Fraction(0.1))


@pytest.mark.parametrize("order", [("A", "B"), ("B", "A")])
def test_governing_case_is_the_exact_maximum_when_ratios_round_to_one(order):
    # Both containment ratios print 1.0. Exact ratios minus 1: A -1.4e-17
    # (passes), B +1.1e-16 (fails). B governs in either order.
    pressures = {"A": 28.786910111170016, "B": 28.78691011117002}
    packet = _packet(resistance_factors=_HIGH)
    base = packet["load_cases"][0]
    packet["load_cases"] = [
        dict(base, name=n, internal_pressure=pressures[n], external_pressure=0)
        for n in order
    ]
    result = run_appraisal(packet)
    rows = {r["case"]: r for r in result["checks"]
            if r["check"] == "pressure_containment"}  # fmt: skip
    assert rows["A"]["utilization"] == rows["B"]["utilization"] == 1.0
    assert (rows["A"]["passes"], rows["B"]["passes"]) == (True, False)
    assert result["governing"] == {"case": "B", "check": "pressure_containment",
                                   "utilization": 1.0}  # fmt: skip
    assert (result["passes"], result["code_pass"]) == (False, False)


def test_governing_tie_keeps_the_first_case():
    packet = _packet()
    base = packet["load_cases"][0]
    packet["load_cases"] = [dict(base, name="first"), dict(base, name="second")]
    assert run_appraisal(packet)["governing"]["case"] == "first"


HIGH = {"pressure_containment": 1.5042, "collapse": 1.449}


@pytest.mark.parametrize("offset", [0, 2**53, np.int64(2**53)])
def test_integer_pressures_are_not_rounded_before_subtraction(offset):
    # R6.1: 29 MPa containment demand x 1.5042 = 43.6218 > Pb = 43.30127.
    # Converting 2**53 + 29 to float gives 2**53 + 28 (demand 28, 42.1176 MPa,
    # a false pass); exact inputs keep demand 29 at any offset.
    r = run_appraisal(
        _packet(
            internal_pressure=offset + 29,
            external_pressure=offset,
            min_internal_pressure=offset,
            resistance_factors=HIGH,
        )
    )
    row = r["checks"][0]
    assert row["demand"] == 29.0
    assert row["passes"] is False and r["code_pass"] is False


def test_exact_fraction_pressure_above_capacity_fails():
    # 28.786910111170017 x stored 1.5042 exceeds stored Pb by ~7.7e-16 MPa;
    # float(Fraction) rounds it below Pb, so it must be kept exact.
    p = Fraction("28.786910111170017")
    r = run_appraisal(
        _packet(internal_pressure=p, external_pressure=0, resistance_factors=HIGH)
    )
    row = r["checks"][0]
    exact = p * Fraction(1.5042) / Fraction(row["capacity"])
    assert exact > 1
    assert row["passes"] is False and r["code_pass"] is False


def test_lossy_extended_precision_pressure_rejected():
    value = np.longdouble(1) / np.longdouble(3)
    if float(value) == value:
        pytest.skip("longdouble is binary64 on this platform")
    with pytest.raises(ValueError, match="exactly"):
        run_appraisal(_packet(internal_pressure=value))


@pytest.mark.parametrize("value", [10**400, Fraction(10**400, 3)])
def test_pressure_beyond_float_range_rejected(value):
    with pytest.raises(ValueError, match="finite"):
        run_appraisal(_packet(internal_pressure=value))


def test_int32_and_fraction_pressures_match_floats():
    a = run_appraisal(
        _packet(internal_pressure=np.int32(30), external_pressure=Fraction(5))
    )
    b = run_appraisal(_packet())
    assert a["checks"] == b["checks"]


def test_submission_comparison_uses_the_exact_utilisation():
    # R6.2: exact u = 7.9 x 1.5042 / Pb ~= 0.274430286873151043; the submitted
    # 0.2716859840044195 differs by 0.0027443028687315310 > 1% of u
    # (0.0027443028687315104); the rounded u hides the excess.
    declared = 0.2716859840044195
    r = run_appraisal(
        _packet(
            internal_pressure=8,
            external_pressure=0.1,
            resistance_factors=HIGH,
            submitted={"pressure_containment": declared},
        )
    )
    row = r["checks"][0]
    u = (Fraction(8) - Fraction(0.1)) * Fraction(1.5042) / Fraction(row["capacity"])
    assert abs(Fraction(declared) - u) > Fraction(r["tolerance"]) * u
    assert row["discrepancy"] is True
    assert r["discrepancies"] == 1 and r["submission_agrees"] is False
    assert row["delta"] == float(Fraction(declared) - u)


def test_output_names_the_separate_st_factor_source():
    basis = run_appraisal(_packet())["calculation_basis"]
    assert "DNV-OS-F101 (2013)" in basis["edition_references"]
    assert "DNV-ST-F101" in basis["factor_source"]
    assert "Table 8.2" in basis["factor_source"]


def test_fraction_factor_near_float32_low_is_not_replaced():
    # r6 point 1: float(g) is the binary32 form of 1.2029, but g is not.
    g = Fraction("1.2029000520706177")
    r = run_appraisal(_packet(internal_pressure=35.997397, external_pressure=0,
                              resistance_factors=dict(pressure_containment=g,
                                                      collapse=1.196)))  # fmt: skip
    row = r["checks"][0]
    assert row["safety_class"] is None and row["basis"] == "unfactored screen"
    assert g * Fraction(35.997397) / Fraction(row["capacity"]) > 1
    assert row["passes"] is False
    assert (r["passes"], r["code_pass"]) == (False, None)


def test_genuine_float32_low_factor_still_matches():
    g32 = Fraction(float(np.float32(1.2029)))
    assert g32 == Fraction("1.20290005207061767578125")
    for g in (np.float32(1.2029), g32):
        r = run_appraisal(_packet(resistance_factors=dict(pressure_containment=g,
                                                          collapse=1.196)))  # fmt: skip
        assert r["checks"][0]["safety_class"] == "low"
        assert r["checks"][0]["resistance_factor"] == 1.2029
        assert r["basis"] == "factored code check"


def test_int32_factor_is_kept_exact():
    r = run_appraisal(_packet(resistance_factors=dict(pressure_containment=np.int32(2),
                                                      collapse=np.int32(1))))  # fmt: skip
    assert r["checks"][0]["utilization"] == float(Fraction(50) / Fraction(PB))
    assert r["checks"][0]["resistance_factor_input"] == 2.0
    assert r["basis"] == "unfactored screen"


def test_supplied_tolerance_is_kept_exact():
    # r6 point 2: exact difference 0.01 exceeds the limit by 1e-19.
    p = _packet(
        internal_pressure=PB,
        external_pressure=0,
        submitted={"pressure_containment": Fraction("1.01")},
    )
    p["tolerance"] = Fraction("0.0099999999999999999")
    r = run_appraisal(p)
    assert r["checks"][0]["utilization"] == 1.0
    assert (r["discrepancies"], r["submission_agrees"]) == (1, False)
    assert r["tolerance"] == 0.01  # rounded for output only
    p["tolerance"] = Fraction("0.01")
    r = run_appraisal(p)
    assert (r["discrepancies"], r["submission_agrees"]) == (0, True)


@pytest.mark.parametrize("tol", [float("nan"), 0, -0.01, np.int32(0)])
def test_bad_tolerance_rejected(tol):
    p = _packet()
    p["tolerance"] = tol
    with pytest.raises(ValueError, match="tolerance"):
        run_appraisal(p)


@pytest.mark.parametrize(
    "field,value",
    [
        ("alpha_fab", 2),
        ("alpha_fab", Fraction("1.00000000000000001")),
        ("poisson_ratio", Fraction("0.50000000000000001")),
    ],
)
def test_pipe_limits_checked_before_rounding(field, value):
    # At alpha_fab = 1, 22 x 1.196 = 26.312 MPa exceeds Pc = 24.502 MPa.
    # Doubling the fabrication factor would raise Pc to 27.490 MPa.
    packet = _deep(pressure_containment=1.2029, collapse=1.196)
    packet["pipe"][field] = value
    with pytest.raises(ValueError, match=field):
        run_appraisal(packet)


def test_inclusive_pipe_limits():
    packet = _deep(pressure_containment=1.2029, collapse=1.196)
    packet["pipe"].update(alpha_fab=1, poisson_ratio=Fraction(1, 2))
    # Bisection of the collapse cubic with Pel = 35.328 and Pp = 36 MPa.
    result = run_appraisal(packet)
    assert _row(result, "collapse")["capacity"] == pytest.approx(27.37080827)
    assert result["code_pass"] is True


@pytest.mark.parametrize("modulus", [1e-12, 2.2e13, 1e15, 1e100])
def test_unreliable_collapse_capacity_cannot_give_a_code_pass(modulus):
    # EPRG (2022), sec. 3.1, Eq. (3). At E = 1e-12, Pc <= Pel = 1.407e-16.
    # For the large moduli, bisection gives Pc = 33.820244 MPa to six
    # decimals. All are below 28.5 x 1.196 = 34.086 MPa.
    packet = _deep(pressure_containment=1.2029, collapse=1.196)
    packet["pipe"]["E"] = modulus
    packet["load_cases"][0]["external_pressure"] = 28.5
    with pytest.raises(ValueError, match="collapse"):
        run_appraisal(packet)


@pytest.mark.parametrize("code", ["DNV-OS-F101", "DNV-ST-F101"])
def test_low_class_system_test_can_govern_containment(code):
    # OS 2013 Eq. 5.6 and Table 5-3 note 2, as in pipeline_pressure.
    # Net 35.5 MPa gives 42.70295 < Pb, but 43.9840385 > Pb at 1.03.
    packet = _packet(
        internal_pressure=40.5,
        external_pressure=5,
        resistance_factors={"pressure_containment": 1.2029, "collapse": 1.196},
        submitted={"pressure_containment": 0.98618239},
    )
    packet["code"] = code
    result = run_appraisal(packet)
    assert _row(result, "pressure_containment")["utilization"] == pytest.approx(
        0.98618239
    )
    assert result["submitted_checks"] == 1 and result["submission_agrees"] is True
    assert result["passes"] is False and result["code_pass"] is False
    assert result["governing"]["check"] == "system_pressure_test"
    assert result["governing"]["utilization"] == pytest.approx(1.01576786)


def test_low_class_system_test_at_unity_and_just_above():
    # The nominal low factor is the stored binary64 literal. The assumed
    # system-test multiplier is exactly 103/100.
    limit = Fraction(PB) / Fraction(1.2029) * 100 / 103
    for pressure, passes in [(limit, True), (limit + Fraction(1, 10**20), False)]:
        result = run_appraisal(
            _packet(
                internal_pressure=pressure,
                external_pressure=0,
                resistance_factors={"pressure_containment": 1.2029, "collapse": 1.196},
            )
        )
        assert result["governing"]["utilization"] == 1.0
        assert result["code_pass"] is passes


# --- Propagation buckling (#5945 item 2, part) -------------------------------
# Ppr = 35 fy alpha_fab (t/D)^2.5 (DNV-OS-F101 2013 Eq. 5.16, as in
# dnv_os_f101.propagation_pressure): 35 * 450 * 0.04^2.5 = 15750 * 0.00032.
PPR = 5.04


def _prop_packet(**case):
    packet = _packet(**case)
    packet["additional_checks"] = ["propagation_buckling"]
    return packet


def test_propagation_is_opt_in_and_old_packets_are_unchanged():
    result = run_appraisal(_packet())
    assert {r["check"] for r in result["checks"]} == {"pressure_containment", "collapse"}


def test_propagation_row_matches_hand_calculation_and_governs():
    medium = {"pressure_containment": 1.3087, "collapse": 1.311,
              "propagation_buckling": 1.311}  # fmt: skip
    packet = _prop_packet(resistance_factors=medium)
    packet["pipe"]["t2"] = 20.0
    result = run_appraisal(packet)
    row = _row(result, "propagation_buckling")
    assert row["capacity"] == pytest.approx(PPR, rel=1e-12)
    assert row["demand"] == 5.0  # pe - pmin, pmin default 0
    assert row["utilization"] == pytest.approx(1.311 * 5.0 / PPR)  # 1.3006
    assert row["passes"] is False
    assert row["safety_class"] == "medium" and row["basis"] == "factored code check"
    assert row["d_over_t"] == 25.0 and row["d_over_t_in_range"] is True
    assert result["governing"]["check"] == "propagation_buckling"
    assert result["code_pass"] is False


# DNV Sesam, DNV-OS-F101 Spreadsheet v3.4 (2018), PDF pages 6-7.
# https://sesam.dnv.com/download/userdocumentation/os-f101-user-manual.pdf#page=6
# Compare the DNVGL-ST-F101:2017 example at the printed precision.
def test_dnv_figure_2_containment_walls():
    # 30 mm nominal less 10% fabrication tolerance. Only operation also
    # deducts 2 mm corrosion and derates both strengths by 66 MPa.
    uncorroded = 30 - 0.10 * 30
    operation = _packet(
        internal_pressure=23.966, external_pressure=10.055,
        resistance_factors={"pressure_containment": 1.15 * 1.138},
    )
    operation["pipe"].update(diameter=600, t=uncorroded - 2, SMYS=384, Fu=469)
    row = _row(run_appraisal(operation), "pressure_containment")
    assert round(row["capacity"] * 10, 2) == 385.57  # MPa to barg
    assert round(row["utilization"], 2) == 0.47

    # Use the actual test pressure in the containment row. The figure
    # supplies this load directly, independently of the assumed 1.03 factor.
    system = _packet(
        internal_pressure=33.165, external_pressure=10.055,
        resistance_factors={"pressure_containment": 1.15 * 1.046},
    )
    system["pipe"].update(diameter=600, t=uncorroded)
    row = _row(run_appraisal(system), "pressure_containment")
    assert round(row["capacity"] * 10, 2) == 489.69
    assert round(row["utilization"], 2) == 0.57


def test_dnv_figure_3_collapse_and_propagation_walls():
    # Both columns use uncorroded steel. Only collapse deducts tolerance.
    packet = _prop_packet(
        internal_pressure=0, external_pressure=10.06,
        resistance_factors={
            "pressure_containment": 1.3087,
            "collapse": 1.15 * 1.14,
            "propagation_buckling": 1.15 * 1.14,
        },
    )
    packet["pipe"].update(
        diameter=600, t=30 - 0.10 * 30, t2=30, ovality=0.01, alpha_fab=0.85
    )
    result = run_appraisal(packet)
    collapse = _row(result, "collapse")
    propagation = _row(result, "propagation_buckling")
    assert round(collapse["capacity"] * 10, 1) == 257.7  # MPa to barg
    assert round(collapse["utilization"], 2) == 0.51
    assert round(propagation["utilization"], 2) == 1.76
    assert result["governing"]["check"] == "propagation_buckling"
    assert result["code_pass"] is False


def test_operating_wall_erosion_changes_propagation_verdict():
    from digitalmodel.code_checks.plan_appraisal_report import appraisal_markdown

    packet = _prop_packet(
        internal_pressure=10, external_pressure=3.6,
        resistance_factors={"pressure_containment": 1.3087, "collapse": 1.311,
                            "propagation_buckling": 1.311},
    )
    nominal, fabrication, corrosion, erosion = 22, 2.2, 2, 1
    pipe = packet["pipe"]
    pipe["t"] = nominal - fabrication - corrosion - erosion
    pipe["t2"] = nominal - corrosion
    omitted = run_appraisal(packet)
    row = _row(omitted, "propagation_buckling")
    assert row["capacity"] == pytest.approx(5.04)
    assert row["utilization"] == pytest.approx(0.936429, abs=5e-7)
    assert omitted["code_pass"] is True

    # Karamanos (2023), Table 8.1, operation. Ppr = 35 x 450 x (19/500)^2.5.
    pipe["t2"] = np.int32(nominal - corrosion - erosion)
    result = run_appraisal(packet)
    row = _row(result, "propagation_buckling")
    assert row["capacity"] == pytest.approx(4.433427, abs=5e-7)
    assert row["utilization"] == pytest.approx(1.064549, abs=5e-7)
    assert result["governing"]["check"] == "propagation_buckling"
    assert result["code_pass"] is False
    report = appraisal_markdown(result)
    assert "Code pass: no" in report
    assert "propagation_buckling | 3.600 | 4.433 | 1.3110 | 1.0645 | FAIL" in report


def test_shared_wall_cannot_establish_a_propagation_code_pass():
    # Karamanos (2023), §8.3.1, Table 8.1. Only t1 loses fabrication tolerance.
    # Synthetic 600 mm pipe with 10% tolerance and no corrosion or erosion.
    packet = _prop_packet(
        internal_pressure=44, external_pressure=5,
        resistance_factors={"pressure_containment": 1.3087, "collapse": 1.311,
                            "propagation_buckling": 1.311},
    )
    pipe = packet["pipe"]
    pipe.update(diameter=600, t=30, ovality=0.01, alpha_fab=0.85)
    shared = run_appraisal(packet)
    assert shared["code_pass"] is None
    assert shared["basis"] == "unfactored screen"
    assert "Missing pipe.t2" in _row(shared, "propagation_buckling")["reference"]

    pipe.update(t=27, t2=30)
    result = run_appraisal(packet)
    # Pb = 54/573 x 450 x 2/sqrt(3). Pc is the first positive cubic root
    # with Pel = 2E (27/600)^3 / 0.91 and Pp = 0.85 x 450 x 54/600.
    containment = _row(result, "pressure_containment")
    assert containment["capacity"] == pytest.approx(48.968976)
    assert containment["utilization"] == pytest.approx(1.042278)
    assert _row(result, "collapse")["capacity"] == pytest.approx(25.769902)
    propagation = _row(result, "propagation_buckling")
    assert propagation["d_over_t"] == 20
    assert propagation["utilization"] == pytest.approx(0.875887)
    assert result["governing"]["check"] == "pressure_containment"
    assert result["passes"] is False and result["code_pass"] is False


@pytest.mark.parametrize("t2", [None, True, float("nan"), 0, 19])
def test_propagation_requires_valid_t2_at_least_t1(t2):
    packet = _prop_packet()
    packet["pipe"]["t2"] = t2
    with pytest.raises(ValueError, match=r"pipe\.t2"):
        run_appraisal(packet)


@pytest.mark.parametrize("factor", [None, 1.311])
def test_low_class_system_test_survives_incomplete_propagation_class(factor):
    from digitalmodel.code_checks.plan_appraisal_report import appraisal_markdown

    factors = {"pressure_containment": 1.2029, "collapse": 1.196}
    if factor is not None:
        factors["propagation_buckling"] = factor
    packet = _prop_packet(
        internal_pressure=36.5, external_pressure=1, resistance_factors=factors
    )
    result = run_appraisal(packet)
    assert result["passes"] is False and result["code_pass"] is None
    assert result["governing"]["check"] == "system_pressure_test"
    assert result["governing"]["utilization"] == pytest.approx(1.2029 * 1.03 * 35.5 / PB)
    assert "Recomputed checks within unity: no" in appraisal_markdown(result)


def test_propagation_demand_subtracts_min_internal_pressure():
    row = _row(run_appraisal(_prop_packet(min_internal_pressure=2.0)),
               "propagation_buckling")  # fmt: skip
    assert row["demand"] == 3.0
    assert row["utilization"] == pytest.approx(3.0 / PPR)


def test_propagation_factor_missing_makes_case_a_screen():
    two = {"pressure_containment": 1.3087, "collapse": 1.311}
    result = run_appraisal(_prop_packet(resistance_factors=two))
    assert result["code_pass"] is None
    assert all(r["safety_class"] is None for r in result["checks"])


def test_propagation_demand_on_the_limit_passes():
    # pe = Ppr built from decimals: ratio is 1 within rounding, counted as on it.
    for pe in (PPR, 35 * 450.0 * (20 / 500.0) ** 2.5, 0.1 * 50.4):
        row = _row(run_appraisal(_prop_packet(external_pressure=pe)),
                   "propagation_buckling")  # fmt: skip
        assert row["passes"] is True
    # High class: 1.449 * (Ppr / 1.449) / Ppr is just above 1 exactly; on the limit.
    high = {"pressure_containment": 1.5042, "collapse": 1.449,
            "propagation_buckling": 1.449}  # fmt: skip
    row = _row(run_appraisal(_prop_packet(external_pressure=PPR / 1.449,
                                          resistance_factors=high)),
               "propagation_buckling")  # fmt: skip
    assert row["passes"] is True and row["safety_class"] == "high"
    row = _row(run_appraisal(_prop_packet(external_pressure=PPR * (1 + 1e-6))),
               "propagation_buckling")  # fmt: skip
    assert row["passes"] is False


def _edge_pipe(k, steps):
    t = steps * 0.1  # wall built from 0.1 steps, D = k * t as callers do
    return k * t, t


@pytest.mark.parametrize("d, t, in_range", [
    (500.0, 10.0, False),  # D/t 50
    (500.0, 500 / 15, False),  # 14.999999999999998
    (*_edge_pipe(15, 7), False),  # 15.000000000000002, on the open edge
    (*_edge_pipe(45, 17), False),  # 45.00000000000001, on the open edge
    (300.0, 20.0, False),  # exactly 15
    (900.0, 20.0, False),  # exactly 45
    (500.0, 500 / 44.99, True),
    (500.0, 500 / 15.01, True),
])  # fmt: skip
def test_propagation_outside_eq_5_16_range_is_a_screen(d, t, in_range):
    packet = _prop_packet(internal_pressure=0.0, external_pressure=0.1,
                          resistance_factors={
        "pressure_containment": 1.3087, "collapse": 1.311,
        "propagation_buckling": 1.311})  # fmt: skip
    packet["pipe"].update(diameter=d, t=t, t2=t)
    result = run_appraisal(packet)
    row = _row(result, "propagation_buckling")
    assert row["d_over_t_in_range"] is in_range
    assert row["basis"] == ("factored code check" if in_range else "unfactored screen")
    assert result["code_pass"] is (True if in_range else None)


def test_propagation_submitted_ratio_is_compared():
    case = {"submitted": {"propagation_buckling": 0.9 * 5.0 / PPR}}
    row = _row(run_appraisal(_prop_packet(**case)), "propagation_buckling")
    assert row["discrepancy"] is True


@pytest.mark.parametrize("value", [
    "propagation_buckling", ["propagation"], [True], [None], [1],
    ["propagation_buckling", "propagation_buckling"], ["Propagation_Buckling "],
    [np.str_("x")], {"propagation_buckling": 1},
])  # fmt: skip
def test_additional_checks_malformed_is_refused(value):
    packet = _packet()
    packet["additional_checks"] = value
    with pytest.raises(ValueError, match="additional_checks must"):
        run_appraisal(packet)


def test_propagation_names_refused_without_opt_in():
    # The message names the opt-in, so this fails on the unfixed code.
    with pytest.raises(ValueError, match="additional_checks"):
        run_appraisal(_packet(submitted={"propagation_buckling": 0.5}))


@pytest.mark.parametrize("bad", [True, np.bool_(True), float("nan"), None, "1.3",
                                 complex(1.3, 0), np.timedelta64(1, "s"), 0.5])  # fmt: skip
def test_propagation_factor_bad_values_refused(bad):
    with pytest.raises(ValueError, match="resistance_factors.propagation_buckling"):
        run_appraisal(_prop_packet(resistance_factors={"propagation_buckling": bad}))


def test_propagation_accepts_numpy_integer_pressures():
    row = _row(run_appraisal(_prop_packet(external_pressure=np.int32(5),
                                          internal_pressure=np.int64(30))),
               "propagation_buckling")  # fmt: skip
    assert row["utilization"] == pytest.approx(5.0 / PPR)


def test_propagation_result_renders_in_markdown_report():
    from digitalmodel.code_checks.plan_appraisal_report import appraisal_markdown

    text = appraisal_markdown(run_appraisal(_prop_packet()))
    assert "propagation_buckling" in text and "5.040" in text


# --- Local buckling, load-controlled combined loading (#5945 item 2) ----------
# Mp = fy (D - t)^2 t = 450 * 480^2 * 20; Sp = fy pi (D - t) t = 450 pi 480 * 20.
MP = 450.0 * 480.0**2 * 20.0
SP = 450.0 * math.pi * 480.0 * 20.0


def _lcc(g, m, s, p_term):
    """Eq. 5.20 / 5.28 written out: {g|M|/Mp + (g S/Sp)^2}^2 + p_term^2."""
    return (g * abs(m) / MP + (g * s / SP) ** 2) ** 2 + p_term**2


def _lb_packet(m=5e8, s=2e6, **case):
    packet = _packet(design_moment=m, design_effective_tension=s, **case)
    packet["additional_checks"] = ["local_buckling"]
    return packet


MEDIUM_LB = {"pressure_containment": 1.3087, "collapse": 1.311, "local_buckling": 1.311}


def test_missing_local_factor_keeps_low_class_system_test():
    result = run_appraisal(_lb_packet(
        internal_pressure=40.5, external_pressure=5,
        resistance_factors={"pressure_containment": 1.2029, "collapse": 1.196},
    ))
    # Low pair, assumed test multiplier on the 35.5 MPa net pressure.
    assert _row(result, "pressure_containment")["utilization"] == pytest.approx(0.98618239)
    assert result["passes"] is False and result["code_pass"] is None
    assert result["governing"]["check"] == "system_pressure_test"
    assert result["governing"]["utilization"] == pytest.approx(1.03 * 1.2029 * 35.5 / PB)


def test_local_buckling_internal_regime_matches_hand_calculation():
    result = run_appraisal(_lb_packet(resistance_factors=MEDIUM_LB))
    row = _row(result, "local_buckling")
    # Internal overpressure: (pi - pe)/Pb = 25 / (25 sqrt 3), no factor (Eq. 5.20).
    assert row["utilization"] == pytest.approx(_lcc(1.311, 5e8, 2e6, 25.0 / PB),
                                               rel=1e-12)  # fmt: skip
    assert row["utilization"] == pytest.approx(0.45825, abs=1e-5)
    assert row["pressure_regime"] == "internal" and row["pressure_capacity"] == PB
    assert row["moment_capacity"] == pytest.approx(MP, rel=1e-15)
    assert row["axial_capacity"] == pytest.approx(SP, rel=1e-15)
    assert row["safety_class"] == "medium" and row["passes"] is True
    # alpha_c and alpha_p are not computed: a screen, never a code pass.
    assert row["basis"] == "unfactored screen" and result["code_pass"] is None


def test_local_buckling_external_regime_uses_pmin_and_collapse():
    case = dict(internal_pressure=2.0, external_pressure=10.0, min_internal_pressure=1.0)
    row = _row(run_appraisal(_lb_packet(m=-5e8, s=-2e6, **case)), "local_buckling")
    # Factor 1 (none given); |M| and S^2, so signs do not matter; (pe - pmin)/Pc.
    assert row["pressure_regime"] == "external"
    assert row["pressure_capacity"] == pytest.approx(PC, abs=1e-8)
    assert row["utilization"] == pytest.approx(_lcc(1.0, 5e8, 2e6, 9.0 / PC), rel=1e-9)


def test_local_buckling_on_the_limit_passes():
    for pe in (PC, 0.1 * (PC * 10)):
        row = _row(run_appraisal(_lb_packet(m=0, s=0, internal_pressure=0.0,
                                            external_pressure=pe)), "local_buckling")
        assert row["passes"] is True
    row = _row(run_appraisal(_lb_packet(m=0, s=0, internal_pressure=5.0 + PB)),
               "local_buckling")  # fmt: skip
    assert row["passes"] is True
    row = _row(run_appraisal(_lb_packet(m=0, s=0, internal_pressure=0.0,
                                        external_pressure=PC * (1 + 1e-6))),
               "local_buckling")  # fmt: skip
    assert row["passes"] is False


def test_local_buckling_governs_and_is_compared():
    result = run_appraisal(_lb_packet(m=2e9, submitted={"local_buckling": 0.5}))
    row = _row(result, "local_buckling")
    assert row["passes"] is False and result["governing"]["check"] == "local_buckling"
    assert row["discrepancy"] is True


def test_local_buckling_accepts_numpy_integers():
    row = _row(run_appraisal(_lb_packet(m=np.int64(500_000_000), s=np.int32(2_000_000))),
               "local_buckling")  # fmt: skip
    assert row["utilization"] == pytest.approx(_lcc(1.0, 5e8, 2e6, 25.0 / PB))


@pytest.mark.parametrize("key", ["design_moment", "design_effective_tension"])
@pytest.mark.parametrize("bad", [True, np.bool_(False), float("nan"), float("inf"),
                                 None, "1e8", complex(1, 0), np.timedelta64(1, "s"),
                                 np.datetime64("2026-01-01"),
                                 np.ma.masked])  # fmt: skip
def test_local_buckling_loads_bad_values_refused(key, bad):
    packet = _lb_packet()
    packet["load_cases"][0][key] = bad
    with pytest.raises(ValueError, match=key):
        run_appraisal(packet)


@pytest.mark.parametrize("key", ["design_moment", "design_effective_tension"])
def test_local_buckling_loads_required_when_opted_in(key):
    packet = _lb_packet()
    del packet["load_cases"][0][key]
    with pytest.raises(ValueError, match=key):
        run_appraisal(packet)


def test_local_buckling_loads_refused_without_opt_in():
    with pytest.raises(ValueError, match="additional_checks"):
        run_appraisal(_packet(design_moment=5e8, design_effective_tension=2e6))


def test_local_buckling_renders_in_markdown_report():
    from digitalmodel.code_checks.plan_appraisal_report import appraisal_markdown

    text = appraisal_markdown(run_appraisal(_lb_packet()))
    assert "local_buckling" in text and "Eq. 5.20" in text
    assert "combined utilisation of Eq. 5.20 or 5.28" in text
    assert "combined utilisation" not in appraisal_markdown(run_appraisal(_packet()))


def test_local_buckling_first_and_last_case_each_get_their_own_loads():
    packet = _lb_packet()
    second = dict(packet["load_cases"][0], name="installation", design_moment=2e9)
    packet["load_cases"].append(second)
    rows = [r for r in run_appraisal(packet)["checks"] if r["check"] == "local_buckling"]
    assert [r["design_moment"] for r in rows] == [5e8, 2e9]
    assert [r["passes"] for r in rows] == [True, False]
