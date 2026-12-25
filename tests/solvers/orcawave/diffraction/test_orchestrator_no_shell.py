"""OrcaWave orchestrator calls its batch script without shell=True (Bandit B602, #2453).

These tests check only the call arguments. On Windows cmd.exe still parses a
.bat command line, so they do not show that a path with % or & is safe.
"""

import subprocess
from pathlib import Path
from types import SimpleNamespace

from digitalmodel.solvers.orcawave.diffraction.orchestrator import OrcaWaveOrchestrator


def _orchestrator(tmp_path: Path) -> OrcaWaveOrchestrator:
    orch = OrcaWaveOrchestrator.__new__(OrcaWaveOrchestrator)
    orch.scripts_dir = tmp_path
    orch.config_path = tmp_path / "config with space.yml"
    orch.dry_run = False
    orch.workflow_state = {"orcawave_executed": False}
    (tmp_path / "run_diffraction_analysis.bat").write_text("@echo off\n")
    return orch


def test_batch_script_runs_without_shell(tmp_path, monkeypatch):
    calls = []

    def fake_run(args, **kwargs):
        calls.append((args, kwargs))
        return SimpleNamespace(returncode=0, stdout="", stderr="")

    monkeypatch.setattr(subprocess, "run", fake_run)
    orch = _orchestrator(tmp_path)

    assert orch._phase2_orcawave_execution() is True
    assert len(calls) == 1
    args, kwargs = calls[0]
    assert kwargs.get("shell", False) is False
    assert args == [
        str(tmp_path / "run_diffraction_analysis.bat"),
        str(orch.config_path),
    ]
    assert kwargs["cwd"] == str(tmp_path)
    assert orch.workflow_state["orcawave_executed"] is True


def test_failed_batch_script_reports_false(tmp_path, monkeypatch):
    monkeypatch.setattr(
        subprocess,
        "run",
        lambda args, **kw: SimpleNamespace(returncode=1, stdout="", stderr="boom"),
    )
    orch = _orchestrator(tmp_path)
    assert orch._phase2_orcawave_execution() is False
    assert orch.workflow_state["orcawave_executed"] is False


def test_missing_batch_script_does_not_run(tmp_path, monkeypatch):
    monkeypatch.setattr(subprocess, "run", lambda *a, **k: (_ for _ in ()).throw(AssertionError))
    orch = _orchestrator(tmp_path)
    (tmp_path / "run_diffraction_analysis.bat").unlink()
    assert orch._phase2_orcawave_execution() is False
