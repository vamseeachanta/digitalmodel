#!/usr/bin/env python3
"""
ABOUTME: Unit tests for the fail-closed OpenFOAM solver runner. OpenFOAM is not
required: these cover case validation, solver detection from controlDict, the
fail-closed DRY_RUN path when no install is present, and the staged execution
path with subprocess mocked.
"""

from __future__ import annotations

import subprocess
from pathlib import Path

import pytest

from digitalmodel.solvers.openfoam.runner import (
    OpenFOAMRunConfig,
    OpenFOAMRunner,
    OpenFOAMRunStatus,
)


# ---------------------------------------------------------------------------
# helpers
# ---------------------------------------------------------------------------
def _make_case(root: Path, *, application: str = "interFoam") -> Path:
    """Create a minimal but structurally-valid OpenFOAM case directory."""
    case = root / "case"
    for sub in ("system", "constant", "0"):
        (case / sub).mkdir(parents=True)
    (case / "system" / "controlDict").write_text(
        "FoamFile { object controlDict; }\n"
        f"application     {application};\n"
        "startTime       0;\n"
    )
    return case


# ---------------------------------------------------------------------------
# case validation (no OpenFOAM needed)
# ---------------------------------------------------------------------------
class TestCaseValidation:
    def test_missing_case_dir_fails_closed(self, tmp_path: Path):
        result = OpenFOAMRunner().run(tmp_path / "does_not_exist")
        assert result.status is OpenFOAMRunStatus.FAILED
        assert "not found" in result.error_message

    def test_missing_required_subdir_fails(self, tmp_path: Path):
        case = tmp_path / "case"
        (case / "system").mkdir(parents=True)
        (case / "system" / "controlDict").write_text("application interFoam;")
        # constant/ and 0/ are absent
        result = OpenFOAMRunner().run(case)
        assert result.status is OpenFOAMRunStatus.FAILED
        assert "constant" in result.error_message

    def test_missing_control_dict_fails(self, tmp_path: Path):
        case = tmp_path / "case"
        for sub in ("system", "constant", "0"):
            (case / sub).mkdir(parents=True)
        result = OpenFOAMRunner().run(case)
        assert result.status is OpenFOAMRunStatus.FAILED
        assert "controlDict" in result.error_message


# ---------------------------------------------------------------------------
# solver detection
# ---------------------------------------------------------------------------
class TestSolverDetection:
    def test_reads_application_from_control_dict(self, tmp_path: Path):
        case = _make_case(tmp_path, application="simpleFoam")
        # dry-run avoids needing an install; solver is still resolved.
        result = OpenFOAMRunner(OpenFOAMRunConfig(dry_run=True)).run(case)
        assert result.solver == "simpleFoam"
        assert result.status is OpenFOAMRunStatus.DRY_RUN

    def test_explicit_solver_overrides_control_dict(self, tmp_path: Path):
        case = _make_case(tmp_path, application="interFoam")
        cfg = OpenFOAMRunConfig(solver="pimpleFoam", dry_run=True)
        result = OpenFOAMRunner(cfg).run(case)
        assert result.solver == "pimpleFoam"

    def test_unresolvable_solver_fails(self, tmp_path: Path):
        case = tmp_path / "case"
        for sub in ("system", "constant", "0"):
            (case / sub).mkdir(parents=True)
        (case / "system" / "controlDict").write_text("startTime 0;\n")  # no application
        result = OpenFOAMRunner().run(case)
        assert result.status is OpenFOAMRunStatus.FAILED
        assert "solver" in result.error_message.lower()


# ---------------------------------------------------------------------------
# fail-closed when OpenFOAM is absent
# ---------------------------------------------------------------------------
class TestFailClosed:
    def test_no_install_falls_back_to_dry_run(self, tmp_path: Path, monkeypatch):
        case = _make_case(tmp_path)
        # Force "no OpenFOAM on PATH".
        monkeypatch.setattr(
            "digitalmodel.solvers.openfoam.runner.shutil.which", lambda _, **kwargs: None
        )
        result = OpenFOAMRunner().run(case)
        assert result.status is OpenFOAMRunStatus.DRY_RUN
        assert "No OpenFOAM" in result.error_message
        assert result.stages == []  # nothing executed


# ---------------------------------------------------------------------------
# staged execution (subprocess mocked — no OpenFOAM needed)
# ---------------------------------------------------------------------------

def _failing_stage(result):
    """The stage that actually failed.

    These assertions used to read ``result.stages[0]`` -- the MESH stage --
    which encoded a defect: divergence markers were being applied to mesh
    utilities, where "bounding" means ``boundingBox:`` and every successful
    blockMesh trips it. Divergence is solver vocabulary, so the failure now
    lands on the solver stage, which is where it always belonged.
    """
    return next(s for s in result.stages if not s.ok)


@pytest.mark.usefixtures("foam_install")
class TestStagedExecution:
    def _patch(self, monkeypatch, *, returncode=0, stdout="End\n", stderr: str = ""):
        monkeypatch.setattr(
            "digitalmodel.solvers.openfoam.runner.shutil.which",
            lambda name, **kwargs: f"/usr/bin/{name}",
        )

        def fake_run(argv, **kwargs):
            return subprocess.CompletedProcess(
                argv, returncode, stdout=stdout, stderr=stderr
            )

        monkeypatch.setattr(
            "digitalmodel.solvers.openfoam.runner.subprocess.run", fake_run
        )

    def test_happy_path_runs_mesh_solve_vtk(self, tmp_path: Path, monkeypatch):
        case = _make_case(tmp_path, application="interFoam")
        self._patch(monkeypatch)
        result = OpenFOAMRunner().run(case)
        assert result.status is OpenFOAMRunStatus.COMPLETED
        names = [s.name for s in result.stages]
        assert names == ["blockMesh", "interFoam", "foamToVTK"]
        assert all(s.ok for s in result.stages)
        # logs were written
        assert (case / "log.blockMesh").is_file()
        assert (case / "log.interFoam").is_file()

    def test_set_fields_inserted_before_solver(self, tmp_path: Path, monkeypatch):
        case = _make_case(tmp_path, application="interFoam")
        self._patch(monkeypatch)
        cfg = OpenFOAMRunConfig(run_set_fields=True, to_vtk=False)
        result = OpenFOAMRunner(cfg).run(case)
        names = [s.name for s in result.stages]
        assert names == ["blockMesh", "setFields", "interFoam"]

    def test_topo_set_and_subset_mesh_stages(self, tmp_path: Path, monkeypatch):
        case = _make_case(tmp_path, application="interFoam")
        self._patch(monkeypatch)
        cfg = OpenFOAMRunConfig(
            run_topo_set=True,
            subset_mesh_set="c0",
            subset_mesh_patch="floatingObject",
            run_set_fields=True,
            to_vtk=False,
        )
        result = OpenFOAMRunner(cfg).run(case)
        names = [s.name for s in result.stages]
        assert names == [
            "blockMesh", "topoSet", "subsetMesh", "setFields", "interFoam",
        ]

    def test_merge_meshes_inserted_before_topo_set(
        self, tmp_path: Path, monkeypatch
    ):
        case = _make_case(tmp_path, application="overInterDyMFoam")
        self._patch(monkeypatch)
        cfg = OpenFOAMRunConfig(
            merge_meshes_source="../body",
            run_topo_set=True,
            run_set_fields=True,
            to_vtk=False,
        )
        result = OpenFOAMRunner(cfg).run(case)
        names = [s.name for s in result.stages]
        assert names == [
            "blockMesh", "mergeMeshes", "topoSet", "setFields",
            "overInterDyMFoam",
        ]

    def test_run_solver_false_is_mesh_prep_only(
        self, tmp_path: Path, monkeypatch
    ):
        case = _make_case(tmp_path, application="blockMesh")
        self._patch(monkeypatch)
        cfg = OpenFOAMRunConfig(
            run_topo_set=True,
            subset_mesh_set="c0",
            subset_mesh_patch="floatingObject",
            run_solver=False,
        )
        result = OpenFOAMRunner(cfg).run(case)
        assert result.status is OpenFOAMRunStatus.COMPLETED
        names = [s.name for s in result.stages]
        # no solver, and to_vtk (default True) is ignored without a solve
        assert names == ["blockMesh", "topoSet", "subsetMesh"]

    def test_subset_mesh_requires_both_set_and_patch(
        self, tmp_path: Path, monkeypatch
    ):
        case = _make_case(tmp_path, application="interFoam")
        self._patch(monkeypatch)
        cfg = OpenFOAMRunConfig(subset_mesh_set="c0", to_vtk=False)
        result = OpenFOAMRunner(cfg).run(case)
        assert result.status is OpenFOAMRunStatus.FAILED
        assert "together" in result.error_message

    def test_snappy_inserted_after_blockmesh(self, tmp_path: Path, monkeypatch):
        case = _make_case(tmp_path, application="simpleFoam")
        self._patch(monkeypatch)
        cfg = OpenFOAMRunConfig(run_snappy=True, to_vtk=False)
        result = OpenFOAMRunner(cfg).run(case)
        names = [s.name for s in result.stages]
        assert names == ["blockMesh", "snappyHexMesh", "simpleFoam"]

    def test_nonzero_return_code_fails_and_stops(self, tmp_path: Path, monkeypatch):
        case = _make_case(tmp_path)
        self._patch(monkeypatch, returncode=1)
        result = OpenFOAMRunner().run(case)
        assert result.status is OpenFOAMRunStatus.FAILED
        # stops at the first failing stage (blockMesh) — no solver stage
        assert len(result.stages) == 1
        assert result.stages[0].name == "blockMesh"

    def test_fatal_error_in_log_detected_despite_rc_zero(
        self, tmp_path: Path, monkeypatch
    ):
        case = _make_case(tmp_path)
        self._patch(monkeypatch, returncode=0, stdout="--> FOAM FATAL ERROR\n")
        result = OpenFOAMRunner().run(case)
        assert result.status is OpenFOAMRunStatus.FAILED
        assert "FOAM FATAL ERROR" in result.stages[0].error_message

    def test_divergence_marker_detected_despite_rc_zero(
        self, tmp_path: Path, monkeypatch
    ):
        case = _make_case(tmp_path)
        self._patch(
            monkeypatch,
            returncode=0,
            stdout="Time = 0.2\ndivergence detected in matrix solve\nEnd\n",
        )
        result = OpenFOAMRunner().run(case)
        assert result.status is OpenFOAMRunStatus.FAILED
        assert "divergence" in _failing_stage(result).error_message.lower()

    def test_bounding_divergence_detected_despite_rc_zero(
        self, tmp_path: Path, monkeypatch
    ):
        case = _make_case(tmp_path)
        self._patch(
            monkeypatch,
            returncode=0,
            stdout="Time = 0.1\nbounding alpha.water, min: -0.1 max: 1.1\nEnd\n",
        )
        result = OpenFOAMRunner().run(case)
        assert result.status is OpenFOAMRunStatus.FAILED
        assert "bounding" in _failing_stage(result).error_message.lower()

    def test_iteration_limit_divergence_detected_despite_rc_zero(
        self, tmp_path: Path, monkeypatch
    ):
        case = _make_case(tmp_path)
        self._patch(
            monkeypatch,
            returncode=0,
            stdout="Maximum number of iterations exceeded\nEnd\n",
        )
        result = OpenFOAMRunner().run(case)
        assert result.status is OpenFOAMRunStatus.FAILED
        assert (
            "maximum number of iterations exceeded"
            in _failing_stage(result).error_message.lower()
        )

    def test_fatal_on_stderr_detected_despite_rc_zero(
        self, tmp_path: Path, monkeypatch
    ):
        case = _make_case(tmp_path)
        self._patch(
            monkeypatch,
            returncode=0,
            stdout="End\n",
            stderr="--> FOAM FATAL ERROR\n",
        )
        result = OpenFOAMRunner().run(case)
        assert result.status is OpenFOAMRunStatus.FAILED
        assert "FOAM FATAL ERROR" in result.stages[0].error_message
        assert "FOAM FATAL ERROR" in (case / "log.blockMesh").read_text()

    def test_benign_sigfpe_banner_is_not_an_error(self, tmp_path: Path, monkeypatch):
        """Regression: OpenFOAM prints the FPE-trapping banner on EVERY successful
        run; a substring match on 'Floating point exception' false-positived every
        solve. rc=0 + banner must be COMPLETED, not FAILED."""
        case = _make_case(tmp_path, application="simpleFoam")
        # The exact line real blockMesh/solvers emit at startup.
        banner = (
            "Create time\n\n"
            "trapFpe: Floating point exception trapping enabled (FOAM_SIGFPE).\n"
            "...\nEnd\n"
        )
        self._patch(monkeypatch, returncode=0, stdout=banner)
        result = OpenFOAMRunner().run(case)
        assert result.status is OpenFOAMRunStatus.COMPLETED, result.error_message
        assert all(s.ok for s in result.stages)

    def test_real_fpe_crash_caught_by_return_code(self, tmp_path: Path, monkeypatch):
        """A genuine FPE crash aborts with a non-zero rc — still caught."""
        case = _make_case(tmp_path)
        self._patch(
            monkeypatch,
            returncode=136,  # 128 + SIGFPE(8)
            stdout="trapFpe: Floating point exception trapping enabled (FOAM_SIGFPE).\n",
        )
        result = OpenFOAMRunner().run(case)
        assert result.status is OpenFOAMRunStatus.FAILED
        assert "136" in result.stages[0].error_message
