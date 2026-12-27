"""Tests for the shared diffraction validation helper (#611 / #625 Phase-1).

Covers the five run-contract verdicts produced by ``run_validation``:
PASS, WARNING, FAIL, ERROR, SKIPPED — plus issue flattening, canonical
verdict-string preservation (no WARN aliasing), and JSON report export.

All tests are CI-safe: no solver, no OrcFxAPI, only synthetic
DiffractionResults fixtures.
"""

from __future__ import annotations

import json
from pathlib import Path
from unittest.mock import patch

import pytest

from digitalmodel.hydrodynamics.diffraction.output_schemas import (
    DiffractionResults,
)
from digitalmodel.hydrodynamics.diffraction.validation_runner import (
    ALL_VERDICTS,
    ValidationOutcome,
    flatten_issues,
    run_validation,
)


# ---------------------------------------------------------------------------
# Verdict tests
# ---------------------------------------------------------------------------


class TestVerdicts:
    """run_validation maps results to the correct run-contract verdict."""

    def test_pass(self, dense_diffraction_results: DiffractionResults, tmp_path: Path):
        outcome = run_validation(dense_diffraction_results, tmp_path, "dense")
        assert outcome.verdict == "PASS"
        assert outcome.issues == []
        assert outcome.report is not None
        assert outcome.report["overall_status"] == "PASS"

    def test_warning(
        self, mock_diffraction_results: DiffractionResults, tmp_path: Path
    ):
        # The sparse conftest fixture (10 freq, 5 head, 0..180) yields WARNING.
        outcome = run_validation(mock_diffraction_results, tmp_path, "sparse")
        assert outcome.verdict == "WARNING"
        assert outcome.issues  # at least one coverage warning
        # Canonical string preserved: never normalized to WARN.
        assert outcome.verdict != "WARN"
        assert outcome.report["overall_status"] == "WARNING"

    def test_fail(
        self, fail_diffraction_results: DiffractionResults, tmp_path: Path
    ):
        outcome = run_validation(fail_diffraction_results, tmp_path, "fail")
        assert outcome.verdict == "FAIL"
        assert any("egative" in issue for issue in outcome.issues)

    def test_error(
        self, dense_diffraction_results: DiffractionResults, tmp_path: Path
    ):
        # Force the underlying validator to raise -> ERROR verdict.
        with patch(
            "digitalmodel.hydrodynamics.diffraction.validation_runner.validate_results",
            side_effect=RuntimeError("boom"),
        ):
            outcome = run_validation(dense_diffraction_results, tmp_path, "err")
        assert outcome.verdict == "ERROR"
        assert outcome.reason == "boom"
        assert outcome.report is None

    def test_skipped_none_results(self, tmp_path: Path):
        outcome = run_validation(None, tmp_path, "none")
        assert outcome.verdict == "SKIPPED"
        assert outcome.reason

    def test_skipped_disabled(
        self, dense_diffraction_results: DiffractionResults, tmp_path: Path
    ):
        outcome = run_validation(
            dense_diffraction_results, tmp_path, "off", enabled=False
        )
        assert outcome.verdict == "SKIPPED"
        # Disabled must short-circuit before touching the validator / writing.
        assert outcome.report is None
        assert not list(tmp_path.glob("*_validation.json"))

    def test_skipped_custom_reason(self, tmp_path: Path):
        outcome = run_validation(
            None, tmp_path, "x", skip_reason="dry-run, no results"
        )
        assert outcome.verdict == "SKIPPED"
        assert outcome.reason == "dry-run, no results"

    def test_all_emitted_verdicts_are_canonical(
        self,
        dense_diffraction_results: DiffractionResults,
        mock_diffraction_results: DiffractionResults,
        fail_diffraction_results: DiffractionResults,
        tmp_path: Path,
    ):
        verdicts = {
            run_validation(dense_diffraction_results, tmp_path, "p").verdict,
            run_validation(mock_diffraction_results, tmp_path, "w").verdict,
            run_validation(fail_diffraction_results, tmp_path, "f").verdict,
            run_validation(None, tmp_path, "s").verdict,
        }
        assert verdicts <= ALL_VERDICTS


# ---------------------------------------------------------------------------
# Report export
# ---------------------------------------------------------------------------


class TestReportExport:
    def test_writes_json_report(
        self, dense_diffraction_results: DiffractionResults, tmp_path: Path
    ):
        outcome = run_validation(dense_diffraction_results, tmp_path, "vessel")
        assert outcome.report_path == tmp_path / "vessel_validation.json"
        assert outcome.report_path.exists()
        data = json.loads(outcome.report_path.read_text())
        assert data["overall_status"] == "PASS"

    def test_no_output_dir_skips_file(
        self, dense_diffraction_results: DiffractionResults
    ):
        outcome = run_validation(dense_diffraction_results, None, "vessel")
        assert outcome.report_path is None
        assert outcome.verdict == "PASS"  # in-memory report still computed


# ---------------------------------------------------------------------------
# Issue flattening
# ---------------------------------------------------------------------------


class TestFlattenIssues:
    def test_flattens_nested_dict(self):
        report = {
            "vessel_name": "V",  # scalar -> ignored
            "overall_status": "WARNING",  # scalar -> ignored
            "physical_validity": {
                "added_mass": ["Negative diagonal term at 0.05"],
                "damping": [],
            },
            "frequency_coverage": {"coverage": ["Min freq too high"]},
            "top_level_list": ["loose issue"],
        }
        issues = flatten_issues(report)
        assert "physical_validity.added_mass: Negative diagonal term at 0.05" in issues
        assert "frequency_coverage.coverage: Min freq too high" in issues
        assert "top_level_list: loose issue" in issues
        # Empty sublists contribute nothing.
        assert all("damping" not in i for i in issues)

    def test_empty_report(self):
        assert flatten_issues({"overall_status": "PASS"}) == []


# ---------------------------------------------------------------------------
# Dataclass defaults
# ---------------------------------------------------------------------------


class TestValidationOutcome:
    def test_defaults(self):
        outcome = ValidationOutcome()
        assert outcome.verdict == "SKIPPED"
        assert outcome.report is None
        assert outcome.report_path is None
        assert outcome.issues == []
        assert outcome.reason is None


def test_negative_dissipation(dense_diffraction_results):
    # v=(1,-1) gives v.T B v = -200.
    dense_diffraction_results.damping.matrices[0].matrix[:2, :2] = [[500, 600], [600, 500]]
    assert run_validation(dense_diffraction_results, None, "case").verdict == "FAIL"


@pytest.mark.parametrize("axis,value", [("headings", float("nan")), ("frequencies", -1), ("headings", 65)])
def test_invalid_roll_grid(dense_diffraction_results, axis, value):
    from copy import deepcopy

    roll = dense_diffraction_results.raos.roll
    grid = deepcopy(getattr(roll, axis))
    grid.values[2] = value
    setattr(roll, axis, grid)
    assert run_validation(dense_diffraction_results, None, "case").verdict == "FAIL"


def test_invalid_depth(dense_diffraction_results):
    r = dense_diffraction_results
    for part in (r, r.raos, r.damping, r.added_mass):
        part.water_depth = -1
    assert run_validation(r, None, "case").verdict == "FAIL"


@pytest.mark.parametrize("b55", [9e9, 1e8])
def test_rotational_coefficient_cannot_hide_negative_dissipation(dense_diffraction_results, b55):
    # Block [[5, 5.75], [5.75, 5]] has eigenvalue 5 - 5.75 = -0.75; v = (1, -1, 0, 0, 0, 0)
    # dissipates 5 + 5 - 2 * 5.75 = -1.5 whatever B55 is.
    matrix = dense_diffraction_results.damping.matrices[0].matrix
    matrix[:2, :2] = [[5, 5.75], [5.75, 5]]
    matrix[4, 4] = b55
    assert run_validation(dense_diffraction_results, None, "case").verdict == "FAIL"


def test_passivity_scaling_cases():
    import numpy as np

    from digitalmodel.hydrodynamics.diffraction.output_validator import _passivity_problem

    assert _passivity_problem(np.diag([1e3, 1e3, 1e3, 1e9, 1e10, 1e9])) is None
    assert _passivity_problem(np.zeros((6, 6))) is None
    # Cauchy-Schwarz: (3e6)**2 = 9e12 <= 1e3 * 1e10 = 1e13, passive despite mixed units.
    coupled = np.diag([1e3, 1e3, 1e3, 1e9, 1e10, 1e9])
    coupled[0, 4] = coupled[4, 0] = 3e6
    assert _passivity_problem(coupled) is None
    coupled[0, 4] = coupled[4, 0] = 4e6  # 1.6e13 > 1e13 = 1e3 * 1e10
    assert "scaled" in _passivity_problem(coupled)
    zero_row = np.diag([0.0, 1, 1, 1, 1, 1])
    zero_row[0, 1] = zero_row[1, 0] = 1e-6
    assert "zero damping" in _passivity_problem(zero_row)
    assert "scaled" in _passivity_problem(np.diag([1.0, 1, 1, 1, -1e-3, 1]))
