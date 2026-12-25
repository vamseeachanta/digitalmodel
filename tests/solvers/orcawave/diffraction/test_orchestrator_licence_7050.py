"""OrcaWave orchestrator phase 2 classes a licence denial (#7050, C3).

No licensed solver runs: ``subprocess.run`` is replaced by synthetic output.
"""

import subprocess
import sys

import pytest

from digitalmodel.solvers.orcawave.diffraction.orchestrator import (
    OrcaWaveOrchestrator,
)

DENIAL = "ERROR: Failed to obtain licence: licence denied by server"


@pytest.fixture
def workflow(tmp_path, monkeypatch):
    config = tmp_path / "config.yml"
    config.write_text("analysis: {}\n", encoding="utf-8")
    run = OrcaWaveOrchestrator(config_path=str(config))
    run.scripts_dir = tmp_path
    (tmp_path / "run_diffraction_analysis.bat").write_text("", encoding="utf-8")
    return run


def _fake_run(monkeypatch, returncode, stdout="", stderr=""):
    def fake(args, **kwargs):
        return subprocess.CompletedProcess(args, returncode, stdout, stderr)

    module = sys.modules[OrcaWaveOrchestrator.__module__]
    monkeypatch.setattr(module.subprocess, "run", fake)


@pytest.mark.parametrize("where", ["stdout", "stderr"])
def test_licence_denial_with_exit_zero_fails_closed(workflow, monkeypatch, where):
    _fake_run(monkeypatch, 0, **{where: f"start\n{DENIAL}\n"})
    assert workflow._phase2_orcawave_execution() is False
    assert workflow.workflow_state["orcawave_executed"] is False
    assert workflow.failure_kind == "license"


def test_licence_denial_outranks_nonzero_exit(workflow, monkeypatch):
    _fake_run(monkeypatch, 3, stderr=DENIAL)
    assert workflow._phase2_orcawave_execution() is False
    assert workflow.failure_kind == "license"


def test_nonzero_exit_without_licence_text_is_solver_error(workflow, monkeypatch):
    _fake_run(monkeypatch, 1, stderr="mesh panel 12 is degenerate")
    assert workflow._phase2_orcawave_execution() is False
    assert workflow.failure_kind == "solver_error"


@pytest.mark.parametrize("stdout", ["", None, "Analysis complete\n"])
def test_clean_run_passes_without_failure_kind(workflow, monkeypatch, stdout):
    _fake_run(monkeypatch, 0, stdout=stdout, stderr=None)
    assert workflow._phase2_orcawave_execution() is True
    assert workflow.workflow_state["orcawave_executed"] is True
    assert workflow.failure_kind is None


def test_non_text_stream_fails_closed(workflow, monkeypatch):
    """bytes output cannot be scanned for a denial, so the run is not passed."""
    _fake_run(monkeypatch, 0, stdout=b"licence denied")
    assert workflow._phase2_orcawave_execution() is False
    assert workflow.failure_kind == "invocation"


def test_error_state_records_failure_kind(workflow, monkeypatch, tmp_path):
    import json

    workflow.results_dir = tmp_path
    workflow.failure_kind = "license"
    workflow._save_error_state("licence denied")
    saved = json.loads(next(tmp_path.glob("error_*.json")).read_text())
    assert saved["failure_kind"] == "license"


def test_launch_exception_is_invocation(workflow, monkeypatch):
    def boom(args, **kwargs):
        raise OSError("cannot start")

    module = sys.modules[OrcaWaveOrchestrator.__module__]
    monkeypatch.setattr(module.subprocess, "run", boom)
    assert workflow._phase2_orcawave_execution() is False
    assert workflow.failure_kind == "invocation"


def test_rerun_clears_stale_failure_kind(workflow, monkeypatch):
    _fake_run(monkeypatch, 0, stdout=DENIAL)
    assert workflow._phase2_orcawave_execution() is False
    _fake_run(monkeypatch, 0, stdout="Analysis complete")
    assert workflow._phase2_orcawave_execution() is True
    assert workflow.failure_kind is None
