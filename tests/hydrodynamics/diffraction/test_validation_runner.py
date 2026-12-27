"""Tests for the shared diffraction validation helper (#611 / #625 Phase-1).

Covers the five run-contract verdicts produced by ``run_validation``:
PASS, WARNING, FAIL, ERROR, SKIPPED — plus issue flattening, canonical
verdict-string preservation (no WARN aliasing), and JSON report export.

All tests are CI-safe: no solver, no OrcFxAPI, synthetic results and
public solver fixtures.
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
    assert "negative diagonal" in _passivity_problem(np.diag([1.0, 1, 1, 1, -1e-3, 1]))
    assert "negative diagonal" in _passivity_problem(np.diag([1.0, 1, 1, 1, -1e-300, 1]))


def _sphere_damping():
    """Symmetrised SI damping of the WEC-Sim WAMIT hemisphere, one 6x6 per frequency.

    The largest scaled coupling, about 1 + 1.3e-5 at 0.8 rad/s, is the
    heave-yaw pair: yaw damping there is solver noise (B66 about 2e-13 of
    B33 on an axisymmetric body). Surge-pitch and sway-roll peak below
    1 + 2e-6.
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
    assert notes and all("assumed screening tolerance" in n
                     and "cause is not established" in n for n in notes)


def test_sphere_largest_coupling_is_heave_yaw_noise():
    import numpy as np

    peak = {}
    for b in _sphere_damping():
        d = np.diagonal(b)
        for i, j in ((0, 4), (1, 3), (2, 5)):
            c = abs(b[i, j]) / np.sqrt(d[i] * d[j])
            peak[(i, j)] = max(peak.get((i, j), 0.0), c)
    assert 1.3e-5 < peak[(2, 5)] - 1 < 1.4e-5
    assert peak[(0, 4)] - 1 < 2e-6
    assert peak[(1, 3)] - 1 < 2e-6


def test_passivity_tolerance_boundary_and_domain():
    import numpy as np

    from digitalmodel.hydrodynamics.diffraction.output_validator import (
        PASSIVITY_TOLERANCE,
        _passivity_problem,
    )

    assert PASSIVITY_TOLERANCE == 2e-2
    # [[1, r], [r, 1]] has scaled coupling r.
    assert _passivity_problem(np.array([[1.0, 1.0199], [1.0199, 1.0]])) is None
    assert "1.0201" in _passivity_problem(np.array([[1.0, 1.0201], [1.0201, 1.0]]))
    # Exactly 1 + tolerance passes (strict); 1.02 - 1.0 > 0.02 in binary.
    for tol in (0.02, 0.05, 0.1, 0.25):
        r = 1.0 + tol
        assert _passivity_problem(np.array([[1.0, r], [r, 1.0]]), tolerance=tol) is None
    # A tolerance equal to largest - 1 also passes.
    assert _passivity_problem(np.array([[1.0, 1.0201], [1.0201, 1.0]]),
                              tolerance=1.0201 - 1.0) is None
    # 3-figure rounding of a rank-1 pair: (1 + 0.005) / (1 - 0.005) = 1.01005.
    assert _passivity_problem(np.array([[0.995, 1.005], [1.005, 0.995]])) is None
    tight = np.array([[1.0, 1.0001], [1.0001, 1.0]])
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


AQWA_EXAMPLES = Path(__file__).resolve().parents[3] / "docs" / "domains" / "aqwa" / "examples"


def _aqwa_results(lis):
    from digitalmodel.hydrodynamics.diffraction.aqwa_converter import AQWAConverter

    return AQWAConverter(lis.parent, lis.stem, lis_file=lis).convert_to_unified_schema(water_depth=100.0)


@pytest.mark.parametrize("workbook,count", [("test01_unit_box", 50), ("L02_OC4_semi_sub", 32)])
def test_orcawave_damping_screen(workbook, count):
    from types import SimpleNamespace

    import numpy as np

    from digitalmodel.hydrodynamics.hull_library.rao_extractor import xlsx_to_hydro_coefficients
    from tests.hydrodynamics.diffraction.test_orcawave_runner_units_boundary import _runner

    path = Path(__file__).resolve().parents[2] / "fixtures" / "solver" / f"{workbook}.xlsx"
    data = xlsx_to_hydro_coefficients(path)
    # Feed the workbook matrices through the runner with synthetic nonzero RAOs.
    native = SimpleNamespace(
        frequencies=data.frequencies / (2 * np.pi), headings=[0, 90],
        addedMass=data.added_mass, damping=data.damping,
        displacementRAOs=np.full((2, count, 6), 0.01 + 0j),
    )
    results = _runner()._build_results_from_object(native, [workbook])
    assert len(results.damping.matrices) == count
    errors = run_validation(results, None, workbook).report["data_integrity"]["errors"]
    if workbook == "test01_unit_box":
        # At 3.6 rad/s the symmetric surge-pitch block gives
        # 0.006059675 / sqrt(2.451139 * 1.282604e-5) = 1.08073 > 1.02.
        assert len(errors) == 2
        assert "1.04406" in errors[0] and "3.5 rad/s" in errors[0]
        assert "1.08073" in errors[1] and "3.6 rad/s" in errors[1]
    else:
        assert errors == []


@pytest.mark.parametrize("listing,count", [
    ("L02_barge_benchmark/source_data/aqwa/WRK-031_3WAY_BENCHMARK.LIS", 19),
    ("L03_ship_benchmark/source_data/aqwa/001_SHIP_RAOS_REV2.LIS", 10),
])
def test_aqwa_benchmark_damping_screen(listing, count):
    results = _aqwa_results(AQWA_EXAMPLES.parents[1] / "orcawave" / listing)
    assert len(results.damping.matrices) == count
    assert run_validation(results, None, "case").report["data_integrity"]["errors"] == []


def test_aqwa_spar_damping_is_not_negative_dissipation():
    # SIMPLE.LIS summary row at 0.384 rad/s (3 significant figures):
    # B22 = 9.85e5, B44 = 4.57e8, B24 = -2.12e7, so the sway-roll coupling is
    # 2.12e7 / sqrt(9.85e5 * 4.57e8) = 0.99922. The converter flips B24/B42
    # alone, which is not a congruence; the pairwise test is unchanged by it.
    import numpy as np

    from digitalmodel.hydrodynamics.diffraction.output_validator import _passivity_problem

    results = _aqwa_results(AQWA_EXAMPLES / "spar-example" / "SIMPLE.LIS")
    for m in results.damping.matrices:
        flipped = np.array(m.matrix)
        flipped[1, 3] = -flipped[1, 3]
        flipped[3, 1] = -flipped[3, 1]
        assert _passivity_problem(m.matrix) is None
        assert _passivity_problem(flipped) is None
    outcome = run_validation(results, None, "case")
    assert outcome.verdict != "FAIL", outcome.report["data_integrity"]


def test_aqwa_ship_low_frequency_damping_fails():
    # 001_SHIP_RAOS.LIS at 0.1 rad/s prints B22 = 427, B44 = 426, B24 = 462:
    # 462 / sqrt(427 * 426) = 1.0832, beyond the 1.01005 that 3-figure
    # rounding can reach, so AQWA's own printed matrix is not passive there.
    results = _aqwa_results(AQWA_EXAMPLES / "03_dat" / "001_ship_raos" / "001_SHIP_RAOS.LIS")
    outcome = run_validation(results, None, "case")
    assert outcome.verdict == "FAIL"
    errors = outcome.report["data_integrity"]["errors"]
    assert any("1.08324" in e and "at 0.1 rad/s" in e for e in errors), errors


def test_passivity_extreme_magnitudes_do_not_overflow():
    import warnings

    import numpy as np

    from digitalmodel.hydrodynamics.diffraction.output_validator import _passivity_problem

    with warnings.catch_warnings():
        warnings.simplefilter("error")
        assert _passivity_problem(np.diag([1e308] * 6)) is None
        assert _passivity_problem(np.diag([5e-324] * 6)) is None


def test_screening_note_does_not_assert_cause(dense_diffraction_results):
    # B = 1000 I with B12 = B21 = 1015: scaled coupling 1.015, inside the
    # assumed 2e-2 screen, yet v = (1, -1, 0, 0, 0, 0) dissipates
    # 1000 + 1000 - 2 * 1015 = -30. The note must not attribute it to printing.
    import numpy as np

    b = 1000 * np.eye(6)
    b[0, 1] = b[1, 0] = 1015
    v = np.array([1, -1, 0, 0, 0, 0])
    assert v @ b @ v == pytest.approx(-30)
    dense_diffraction_results.damping.matrices[0].matrix = b
    outcome = run_validation(dense_diffraction_results, None, "case")
    notes = outcome.report["data_integrity"]["passivity_notes"]
    assert len(notes) == 1 and "1.015" in notes[0]
    assert "cause is not established" in notes[0]
    assert "print tolerance" not in notes[0] and "not a failure" not in notes[0]
