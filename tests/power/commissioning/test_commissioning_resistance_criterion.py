"""Resistance readings are judged against inclusive "R >= x" / "R <= x" criteria (#3936)."""

import datetime
import decimal

import numpy as np
import pytest

from digitalmodel.power.commissioning import (
    CommissioningPhase,
    CommissioningSequenceGenerator,
    TestResult,
    TestResultsValidator,
)
from digitalmodel.power.commissioning.test_sequence_validator import _ohms

# FAT-001 is "R >= 100 MOhm"; FAT-002 is "No breakdown" (not a resistance criterion).
# SAT-001 is "R >= 1 MOhm per km" (needs cable length, so advisory); SAT-002 is "R <= 1 Ohm".
_GEN = CommissioningSequenceGenerator({"subsystems": []})
_FAT = TestResultsValidator(_GEN.generate_sequence(CommissioningPhase.FAT))
_SAT = TestResultsValidator(_GEN.generate_sequence(CommissioningPhase.SAT))


def _result(step_id, actual_value, status="pass"):
    return TestResult(step_id, status, actual_value, "", "2026-12-24T10:00:00")


def _counts(validator, result):
    results = [result]
    if result.step_id.endswith("-002"):
        first = _result(result.step_id[:3] + "-001", "250 MOhm")
        first.timestamp = "2026-12-24T09:00:00"
        results.insert(0, first)
    summary = validator.validate(results)
    # Count only the reading under test, excluding its valid prerequisite.
    return summary["passed"] - (len(results) - 1), summary["failed"], summary["errors"]


# The last two each have 31 significant digits; the default 28-digit Decimal
# context would round them up onto 100 MOhm and pass them.
@pytest.mark.parametrize(
    "reading",
    ["99.9 MOhm", "99999999 Ohm", "0.0999 GOhm", "0 MOhm",
     "99.99999999999999999999999999999 MOhm", "0.09999999999999999999999999999999 GOhm"],
)
def test_reading_below_inclusive_minimum_fails_with_critical_punch(reading):
    result = _result("FAT-001", reading)
    assert _counts(_FAT, result)[:2] == (0, 1)
    (item,) = _FAT.generate_punch_list([result])
    assert item.severity == "critical"
    assert item.description == f"Insulation resistance test: {reading} (criterion: R >= 100 MOhm)"


@pytest.mark.parametrize("reading", ["100 MOhm", "100000000 Ohm", "0.1 GOhm", "1e2 MOhm", " 250MOhm "])
def test_reading_at_or_above_minimum_passes(reading):
    result = _result("FAT-001", reading)
    assert _counts(_FAT, result) == (1, 0, [])
    assert _FAT.generate_punch_list([result]) == []


@pytest.mark.parametrize(
    "reading, passes",
    [("1 Ohm", True), ("0.000001 MOhm", True), ("0 Ohm", True), ("1.01 Ohm", False), ("0.001 kOhm", True),
     ("1.00000000000000000000000000001 Ohm", False), ("-0 Ohm", True),
     # A float sign check rounds these to -0.0 and would pass them.
     ("-1e-400 Ohm", False), ("-2.4e-324 Ohm", False), ("-1e-330 GOhm", False), ("-1e-999999 Ohm", False)],
)
def test_inclusive_maximum(reading, passes):
    assert _counts(_SAT, _result("SAT-002", reading))[:2] == ((1, 0) if passes else (0, 1))


@pytest.mark.parametrize(
    "reading",
    ["OK", "", "250", "nan MOhm", "inf MOhm", "-5 MOhm", "1e999 MOhm", "250 mOhm", "True", "２５０ MOhm",
     # Exponents past the C decimal limit of 999999999999999999 (18 digits).
     "1e-9999999999999999999 MOhm", "1e99999999999999999999 MOhm"],
)
def test_unreadable_reading_is_an_error_and_fails(reading):
    result = _result("FAT-001", reading)
    passed, failed, errors = _counts(_FAT, result)
    assert (passed, failed) == (0, 1)
    assert len(errors) == 1 and errors[0].startswith("Step FAT-001:")
    (item,) = _FAT.generate_punch_list([result])
    assert item.description.endswith("(criterion: R >= 100 MOhm)")


@pytest.mark.parametrize(
    "reading",
    [None, True, np.bool_(True), float("nan"), np.int32(250), 250.0, 250j,
     datetime.datetime(2026, 1, 1), datetime.timedelta(1), np.ma.masked],
)
def test_non_text_reading_fails_a_judged_pass(reading):
    result = _result("FAT-001", reading)
    passed, failed, errors = _counts(_FAT, result)
    assert (passed, failed) == (0, 1)
    assert errors == [f"Step FAT-001: actual_value must be text, got {reading!r} for 'R >= 100 MOhm'"]
    (item,) = _FAT.generate_punch_list([result])
    assert item.description.endswith("(criterion: R >= 100 MOhm)")


@pytest.mark.parametrize("reading", [None, 0.0, float("nan"), np.int32(0)])
@pytest.mark.parametrize(
    "step_id, status, counts, punched",
    # (passed, failed, not_run); the four FAT steps without a result count as not_run.
    [("FAT-001", "fail", (0, 1, 4), True), ("FAT-002", "fail", (0, 1, 4), True),
     ("FAT-001", "not_run", (0, 0, 5), False), ("FAT-002", "not_run", (0, 0, 5), False),
     # FAT-002 cannot pass without FAT-001.
     ("FAT-002", "pass", (0, 0, 5), False)],
)
def test_non_text_reading_keeps_an_unjudged_status(reading, step_id, status, counts, punched):
    result = _result(step_id, reading, status)
    summary = _FAT.validate([result])
    assert (summary["passed"], summary["failed"], summary["not_run"]) == counts
    errors = [f"Step {step_id}: actual_value must be text, got {reading!r}"]
    if status == "pass":
        errors.append("Step FAT-002 requires an earlier pass for FAT-001")
    assert summary["errors"] == errors
    items = _FAT.generate_punch_list([result])
    assert [(i.step_id, i.severity) for i in items] == ([(step_id, "critical")] if punched else [])
    if punched:
        assert "(criterion:" not in items[0].description


def test_short_csv_row_with_stated_fail_stays_failed(tmp_path):
    # csv.DictReader fills a short row's missing cells with None.
    rows = ["step_id,status,actual_value,notes,timestamp",
            "FAT-001,pass,250 MOhm,,t", "FAT-002,fail",
            "FAT-003,pass,OK,,t", "FAT-004,pass,OK,,t", "FAT-005,pass,OK,,t"]
    path = tmp_path / "results.csv"
    path.write_text("\n".join(rows) + "\n")
    results = _FAT.load_results_csv(str(path))
    summary = _FAT.validate(results)
    assert (summary["passed"], summary["failed"], summary["not_run"]) == (1, 1, 3)
    assert summary["errors"][0] == "Step FAT-002: actual_value must be text, got None"
    assert len(summary["errors"]) == 4
    assert [(i.step_id, i.severity) for i in _FAT.generate_punch_list(results)] == [("FAT-002", "critical")]


def test_scaling_does_not_depend_on_the_callers_decimal_context():
    with decimal.localcontext() as ctx:
        ctx.prec = 3
        assert _counts(_FAT, _result("FAT-001", "99.99 MOhm"))[:2] == (0, 1)


def test_clamping_cannot_interrupt_an_exact_limit_check():
    # SI Brochure, 9th edition, Table 7. 1e2 MOhm = 100,000,000 Ohm.
    with decimal.localcontext() as ctx:
        ctx.clamp = 1
        ctx.traps[decimal.Clamped] = True
        result = _result("FAT-001", "1e2 MOhm")
        assert _counts(_FAT, result) == (1, 0, [])
        assert _FAT.generate_punch_list([result]) == []


@pytest.mark.parametrize("trap", [False, True])
@pytest.mark.parametrize("number", ["1e-1000000000000000000", "10e-1000000000000000000"])
def test_below_decimal_exponent_range_cannot_pass_maximum(trap, number):
    with decimal.localcontext() as ctx:
        ctx.traps[decimal.Subnormal] = trap
        result = _result("SAT-002", f"{number} Ohm")
        passed, failed, errors = _counts(_SAT, result)
        assert (passed, failed) == (0, 1)
        assert "out of range" in errors[0]
        (item,) = _SAT.generate_punch_list([result])
        assert item.severity == "critical"


def test_minimum_decimal_exponent_is_inclusive():
    result = _result("SAT-002", "1.0e-999999999999999999 Ohm")
    assert _counts(_SAT, result) == (1, 0, [])


@pytest.mark.parametrize("number", [True, False])
def test_ohms_refuses_boolean_as_number(number):
    with pytest.raises(ValueError, match="actual_value"):
        _ohms("actual_value", number, "Ohm")


@pytest.mark.parametrize("status", ["pass", "fail", "not_run"])
def test_oversized_integer_reading_keeps_counts_and_punch_items(status):
    result = _result("FAT-001", 10**5000, status)
    summary = _FAT.validate([result])
    failed = int(status != "not_run")
    assert (summary["passed"], summary["failed"], summary["not_run"]) == (0, failed, 5 - failed)
    assert "actual_value must be text" in summary["errors"][0]
    assert [i.severity for i in _FAT.generate_punch_list([result])] == ["critical"] * failed


def test_oversized_integer_status_is_reported():
    result = _result("FAT-001", "100 MOhm", 10**5000)
    passed, failed, errors = _counts(_FAT, result)
    assert (passed, failed) == (0, 0)
    assert "unknown status" in errors[0]
    assert _FAT.generate_punch_list([result]) == []


@pytest.mark.parametrize("limit", ["-1e-400 Ohm", "1e-999999999999999999999 Ohm"])
def test_malformed_criterion_limit_raises_value_error(limit):
    steps = _GEN.generate_sequence(CommissioningPhase.FAT)
    steps[0].acceptance_criteria = f"R >= {limit}"
    with pytest.raises(ValueError, match="acceptance limit"):
        TestResultsValidator(steps).validate([_result("FAT-001", "250 MOhm")])


def test_missing_criterion_text_stays_advisory():
    steps = _GEN.generate_sequence(CommissioningPhase.FAT)
    steps[0].acceptance_criteria = None
    validator = TestResultsValidator(steps)
    assert _counts(validator, _result("FAT-001", "1 MOhm")) == (1, 0, [])


@pytest.mark.parametrize("status", ["pending", "passed", None, True, np.bool_(False), 1])
def test_unknown_status_is_refused(status):
    summary = _FAT.validate([_result("FAT-002", "OK", status)])
    # The refused result counts nowhere; the four other FAT steps have no result.
    assert (summary["passed"], summary["failed"], summary["not_run"]) == (0, 0, 4)
    assert summary["errors"] == [f"Step FAT-002: unknown status {status!r}"]


def test_not_run_reading_is_not_judged():
    result = _result("FAT-001", "meter flat", "not_run")
    summary = _FAT.validate([result])
    assert summary["not_run"] == len(_FAT._step_map)
    assert summary["errors"] == []
    assert _FAT.generate_punch_list([result]) == []


def test_stated_fail_stays_failed_without_criterion_note():
    result = _result("FAT-001", "250 MOhm", "fail")
    assert _counts(_FAT, result)[:2] == (0, 1)
    (item,) = _FAT.generate_punch_list([result])
    assert item.description == "Insulation resistance test: 250 MOhm"


@pytest.mark.parametrize("validator, step_id", [(_FAT, "FAT-002"), (_SAT, "SAT-001")])
def test_other_criteria_stay_advisory(validator, step_id):
    assert _counts(validator, _result(step_id, "OK")) == (1, 0, [])


def test_duplicate_and_uppercase_failure():
    first = _result("FAT-001", "250 MOhm")
    failure = _result("FAT-002", "Breakdown", "FAIL")
    with pytest.raises(ValueError, match="duplicate"):
        _FAT.validate([first, first, failure])
    assert _FAT.validate([first, failure])["failed"] == 1
    assert [item.step_id for item in _FAT.generate_punch_list([failure])] == ["FAT-002"]


def test_prerequisite_must_pass_before_dependent_step():
    first = _result("FAT-001", "250 MOhm")
    second = _result("FAT-002", "OK")
    second.timestamp = "2026-12-24T09:00:00"
    summary = _FAT.validate([second, first])
    assert summary["passed"] == 1
    assert "FAT-001" in summary["errors"][0]
    second.timestamp = "2026-12-24T11:00:00"
    assert _FAT.validate([second, first])["passed"] == 2
    first.actual_value = "99 MOhm"
    assert _FAT.validate([first, second])["passed"] == 0


@pytest.mark.parametrize("first_time, second_time, credited", [
    ("2026-12-24", "2026-12-24T09:00", 1),   # the date-only reading may follow 09:00
    ("2026-12-24", "2026-12-25T00:00", 2),   # the whole prerequisite day ends first
    ("2026-12-24T09:00", "2026-12-24T09:00:30", 1),  # same minute
    ("2026-12-24T09:00", "2026-12-24T09:01", 2),
    ("09:00", "2026-12-24T10:00", 1),        # a time alone has no date to compare
    ("2026-12-24T09:00Z", "2026-12-24T10:00", 1),  # aware against naive
])
def test_prerequisite_precision_must_establish_strict_order(first_time, second_time, credited):
    first = _result("FAT-001", "250 MOhm")
    first.timestamp = first_time
    second = _result("FAT-002", "OK")
    second.timestamp = second_time
    summary = _FAT.validate([first, second])
    assert summary["passed"] == credited
    assert bool(summary["errors"]) is (credited == 1)


@pytest.mark.parametrize("second_date", ["2026-12-24", "12/24/2026"])
def test_same_day_dates_block_credit_and_subsequent_dependencies(second_date):
    validator = TestResultsValidator(_GEN.generate_sequence(CommissioningPhase.IST))
    results = [
        TestResult("IST-001", "pass", "OK", "", "2026-12-24"),
        TestResult("IST-002", "pass", "OK", "", second_date),
        TestResult("IST-003", "pass", "OK", "", "2026-12-25T00:00"),
    ]
    summary = validator.validate(results)
    # Two blocked passes and two absent steps leave only IST-001 credited.
    assert (summary["passed"], summary["failed"], summary["not_run"]) == (1, 0, 4)
    assert summary["errors"] == [
        "Step IST-002 requires an earlier pass for IST-001",
        "Step IST-003 requires an earlier pass for IST-002",
    ]


def test_slash_dates_use_calendar_order_across_years():
    first = TestResult("FAT-001", "pass", "250 MOhm", "", "12/31/2025")
    second = TestResult("FAT-002", "pass", "OK", "", "01/01/2026")
    summary = _FAT.validate([second, first])
    assert summary["passed"] == 2
    assert summary["errors"] == []

    first.timestamp = second.timestamp
    assert _FAT.validate([first, second])["passed"] == 1

    second.timestamp = "12/31/2025"
    summary = _FAT.validate([first, second])
    assert summary["passed"] == 1
    assert summary["errors"] == ["Step FAT-002 requires an earlier pass for FAT-001"]


@pytest.mark.parametrize("first_time, second_time", [
    ("10:00:00+00:60", "09:01:00Z"),
    ("09:00:00Z", "08:01:00-00:60"),
    ("10:00:00+01:99", "09:01:00Z"),
])
def test_invalid_offset_cannot_establish_order(first_time, second_time):
    first = _result("FAT-001", "250 MOhm")
    second = _result("FAT-002", "OK")
    first.timestamp = "2026-12-24T" + first_time
    second.timestamp = "2026-12-24T" + second_time
    summary = _FAT.validate([first, second])
    assert summary["passed"] == 1
    assert summary["errors"] == ["Step FAT-002 requires an earlier pass for FAT-001"]

    first.timestamp = "2026-12-24T10:00:00+00:59"  # 09:01:00 UTC
    second.timestamp = "2026-12-24T09:01:01Z"
    assert _FAT.validate([first, second])["passed"] == 2
