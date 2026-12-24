"""Resistance readings are judged against inclusive "R >= x" / "R <= x" criteria (#3936)."""

import datetime

import numpy as np
import pytest

from digitalmodel.power.commissioning import (
    CommissioningPhase,
    CommissioningSequenceGenerator,
    TestResult,
    TestResultsValidator,
)

# FAT-001 is "R >= 100 MOhm"; FAT-002 is "No breakdown" (not a resistance criterion).
# SAT-001 is "R >= 1 MOhm per km" (needs cable length, so advisory); SAT-002 is "R <= 1 Ohm".
_GEN = CommissioningSequenceGenerator({"subsystems": []})
_FAT = TestResultsValidator(_GEN.generate_sequence(CommissioningPhase.FAT))
_SAT = TestResultsValidator(_GEN.generate_sequence(CommissioningPhase.SAT))


def _result(step_id, actual_value, status="pass"):
    return TestResult(step_id, status, actual_value, "", "2026-12-24T10:00:00")


def _counts(validator, result):
    summary = validator.validate([result])
    return summary["passed"], summary["failed"], summary["errors"]


@pytest.mark.parametrize("reading", ["99.9 MOhm", "99999999 Ohm", "0.0999 GOhm", "0 MOhm"])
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
    [("1 Ohm", True), ("0.000001 MOhm", True), ("0 Ohm", True), ("1.01 Ohm", False), ("0.001 kOhm", True)],
)
def test_inclusive_maximum(reading, passes):
    assert _counts(_SAT, _result("SAT-002", reading))[:2] == ((1, 0) if passes else (0, 1))


@pytest.mark.parametrize(
    "reading",
    ["OK", "", "250", "nan MOhm", "inf MOhm", "-5 MOhm", "1e999 MOhm", "250 mOhm", "True", "２５０ MOhm"],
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
def test_non_text_reading_is_refused_on_every_step(reading):
    for validator, step_id in ((_FAT, "FAT-001"), (_FAT, "FAT-002")):
        passed, failed, errors = _counts(validator, _result(step_id, reading))
        assert (passed, failed) == (0, 0)
        assert errors == [f"Step {step_id}: actual_value must be text, got {reading!r}"]


@pytest.mark.parametrize("status", ["PASS", "passed", None, True, np.bool_(False), 1])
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
