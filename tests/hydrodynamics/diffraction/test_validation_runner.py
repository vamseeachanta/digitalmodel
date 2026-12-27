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


def _sphere_damping():
    """Symmetrised SI damping of the WEC-Sim WAMIT hemisphere, one 6x6 per frequency.

    The body origin is 2 m below the centre, so pitch radiation is 2 x surge:
    B15 = 2 B11 and B55 = 4 B11, a rank-deficient block whose printed
    7-digit coefficients give scaled eigenvalues down to about -1.3e-5.
    """
    import numpy as np

    from digitalmodel.hydrodynamics.diffraction.wamit_files import (
        read_wamit,
        to_diffraction_results,
    )

    stem = Path(__file__).parent / "fixtures" / "wamit_wecsim_sphere" / "sphere"
    data = read_wamit(stem, rho=1025.0, g=9.80665, length=1.0)
    results = to_diffraction_results(data, "sphere")
    return [(m.matrix + m.matrix.T) / 2 for m in results.damping.matrices]


def test_genuine_wamit_damping_passes(dense_diffraction_results):
    import numpy as np

    from digitalmodel.hydrodynamics.diffraction.output_validator import _passivity_problem

    sphere = _sphere_damping()
    assert len(sphere) == 26
    assert all(_passivity_problem(b) is None for b in sphere)
    for target, b in zip(dense_diffraction_results.damping.matrices, sphere):
        target.matrix = np.array(b)
    outcome = run_validation(dense_diffraction_results, None, "case")
    assert outcome.verdict == "PASS", outcome.issues
    notes = outcome.report["data_integrity"]["passivity_notes"]
    assert notes and all("within the print tolerance" in n for n in notes)


def test_passivity_tolerance_boundary_and_domain():
    import numpy as np

    from digitalmodel.hydrodynamics.diffraction.output_validator import (
        PASSIVITY_TOLERANCE,
        _passivity_problem,
    )

    assert PASSIVITY_TOLERANCE == 1e-3
    # [[1, r], [r, 1]] has lowest eigenvalue 1 - r.
    assert _passivity_problem(np.array([[1.0, 1.0009], [1.0009, 1.0]])) is None  # -9e-4
    assert "scaled" in _passivity_problem(np.array([[1.0, 1.0011], [1.0011, 1.0]]))  # -1.1e-3
    tight = np.array([[1.0, 1.0001], [1.0001, 1.0]])  # -1e-4
    assert _passivity_problem(tight) is None
    assert "scaled" in _passivity_problem(tight, tolerance=np.float32(1e-5))
    assert _passivity_problem(tight, tolerance=np.int32(1)) is None
    for bad in (float("nan"), float("inf"), -1e-3, True, np.bool_(False), None,
                np.timedelta64(1, "s"), 1e-3 + 0j, "1e-3"):
        with pytest.raises((TypeError, ValueError)):
            _passivity_problem(tight, tolerance=bad)


def test_passivity_matrix_domain():
    import numpy as np

    from digitalmodel.hydrodynamics.diffraction.output_validator import _passivity_problem

    assert _passivity_problem(np.eye(2, dtype=np.int32)) is None
    for bad in (np.array([[1.0, np.nan], [np.nan, 1.0]]), np.ones((2, 3)),
                np.eye(2, dtype=bool), np.ma.array(np.eye(2), mask=[[1, 0], [0, 0]]),
                np.eye(2) + 0j, [["1", "0"], ["0", "1"]],
                np.eye(2).astype("timedelta64[s]")):
        with pytest.raises((TypeError, ValueError)):
            _passivity_problem(bad)
