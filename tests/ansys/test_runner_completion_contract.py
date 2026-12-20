"""Positive-completion and launcher-provenance contract (digitalmodel #1524).

Offline: every launcher is a synthetic file that is never executed, and every
solver process is a stub that writes synthetic evidence.
"""

from __future__ import annotations

import os
import subprocess
from pathlib import Path
from types import SimpleNamespace

import pytest

from digitalmodel.ansys import runner as module
from digitalmodel.ansys.cylinder_results_native_status import CONFIG_LINES
from digitalmodel.ansys.runner import (
    ANSYSRunConfig,
    ANSYSRunner,
    ANSYSRunStatus,
    run_ansys,
)
from digitalmodel.ansys.workflow import AnsysWorkflow
from tests.ansys.mapdl_log_fixture import NORMAL_END

ENV_NAMES = ("ANSYS_MAPDL_PATH", "MAPDL_PATH", "ANSYS_EXECUTABLE")
_REAL_PATH_SCAN = module._versioned_path_launchers


@pytest.fixture(autouse=True)
def isolated_discovery(monkeypatch):
    for name in ENV_NAMES:
        monkeypatch.delenv(name, raising=False)
    monkeypatch.setattr(module.platform, "system", lambda: "Linux")
    monkeypatch.setattr(module.shutil, "which", lambda name: None)
    monkeypatch.setattr(module, "_versioned_path_launchers", lambda: [])


def _script(tmp_path: Path) -> Path:
    script = tmp_path / "model.inp"
    script.write_text("FINISH\n", encoding="utf-8")
    return script


def _launcher(path: Path) -> Path:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text("synthetic launcher; never executed", encoding="utf-8")
    return path


def _solve(monkeypatch, *, log=NORMAL_END, rc=0, stdout="", stderr="", raises=None):
    """Stub the solver process; ``log=None`` writes no output log."""
    calls = []

    def simulate(argv, **kwargs):
        calls.append(argv)
        if log is not None:
            (Path(kwargs["cwd"]) / "model.out").write_text(log, encoding="utf-8")
        if raises is not None:
            raise raises
        return SimpleNamespace(returncode=rc, stdout=stdout, stderr=stderr)

    monkeypatch.setattr(module, "_run_solver_process", simulate)
    return calls


def _run(tmp_path, exe, **config):
    cfg = ANSYSRunConfig(output_dir=tmp_path / "out", executable_path=exe, **config)
    return ANSYSRunner(cfg).run(_script(tmp_path))


@pytest.fixture
def exe(tmp_path):
    return _launcher(tmp_path / "ansys_inc" / "v261" / "ansys" / "bin" / "ansys261")


# --- positive completion -------------------------------------------------------


def test_verified_positive_completion_records_redacted_provenance(tmp_path, monkeypatch, exe):
    _solve(monkeypatch, stdout="solver started\n")
    result = _run(tmp_path, exe, require_known_release=True)
    assert result.status == ANSYSRunStatus.COMPLETED
    assert result.failure_kind is None and result.error_message is None
    assert (result.launcher_name, result.discovery_source, result.release) == (
        "ansys261", "config", "261",
    )
    for value in (result.launcher_name, result.discovery_source, result.release):
        assert os.sep not in value and str(tmp_path) not in value


def test_benign_licence_configuration_lines_do_not_fail(tmp_path, monkeypatch, exe):
    """Observed 2026 R1 configuration text mentions LICENSE without a failure."""
    log = "\n".join(line.decode() for line in CONFIG_LINES) + "\n" + NORMAL_END
    _solve(monkeypatch, log=log)
    assert _run(tmp_path, exe).status == ANSYSRunStatus.COMPLETED


@pytest.mark.parametrize(
    ("log", "kind"),
    [
        (None, "missing_log"),
        ("", "empty_log"),
        ("   \n\n", "empty_log"),
        ("solution written\n", "no_normal_termination"),
        ("NUMBER OF ERROR   MESSAGES ENCOUNTERED=          2\n", "solver_error"),
        (NORMAL_END + "NUMBER OF ERROR MESSAGES ENCOUNTERED= 1\n", "solver_error"),
        ("*** ERROR ***  element distorted\n" + NORMAL_END, "solver_error"),
        ("*** FATAL ***\n" + NORMAL_END, "solver_error"),
        ("FlexNet Licensing error:-5,147\n" + NORMAL_END, "license"),
        ("Request for license failed: feature unavailable\n" + NORMAL_END, "license"),
    ],
)
def test_missing_or_contrary_log_evidence_fails_closed(tmp_path, monkeypatch, exe, log, kind):
    _solve(monkeypatch, log=log)
    result = _run(tmp_path, exe)
    assert result.status == ANSYSRunStatus.FAILED
    assert result.failure_kind == kind
    assert result.error_message


def test_rc_zero_with_error_text_on_stdout_fails(tmp_path, monkeypatch, exe):
    _solve(monkeypatch, stdout="*** ERROR *** in command\n")
    result = _run(tmp_path, exe)
    assert (result.status, result.failure_kind) == (ANSYSRunStatus.FAILED, "solver_error")
    assert "stdout" in result.error_message


@pytest.mark.parametrize("stream", ["stdout", "stderr"])
def test_licence_denial_on_a_stream_fails(tmp_path, monkeypatch, exe, stream):
    _solve(monkeypatch, **{stream: "No license available for feature ansys\n"})
    result = _run(tmp_path, exe)
    assert (result.status, result.failure_kind) == (ANSYSRunStatus.FAILED, "license")
    assert stream in result.error_message


def test_licence_denial_outranks_nonzero_exit(tmp_path, monkeypatch, exe):
    _solve(monkeypatch, log=None, rc=1, stderr="license checkout denied\n")
    assert _run(tmp_path, exe).failure_kind == "license"


def test_nonzero_exit_fails_even_with_normal_end(tmp_path, monkeypatch, exe):
    _solve(monkeypatch, rc=8)
    result = _run(tmp_path, exe)
    assert (result.status, result.failure_kind) == (ANSYSRunStatus.FAILED, "nonzero_exit")
    assert result.return_code == 8


def test_timeout_fails_with_timeout_class(tmp_path, monkeypatch, exe):
    _solve(monkeypatch, raises=subprocess.TimeoutExpired("synthetic", 5))
    result = _run(tmp_path, exe)
    assert (result.status, result.failure_kind) == (ANSYSRunStatus.FAILED, "timeout")


def test_invocation_exception_fails_with_invocation_class(tmp_path, monkeypatch, exe):
    _solve(monkeypatch, log=None, raises=OSError("synthetic launch failure"))
    result = _run(tmp_path, exe)
    assert (result.status, result.failure_kind) == (ANSYSRunStatus.FAILED, "invocation")


def test_error_total_split_across_bounded_reads_is_found(tmp_path):
    marker = "NUMBER OF ERROR MESSAGES ENCOUNTERED= 3"
    log = tmp_path / "model.out"
    log.write_text("x" * (65536 - 10) + marker + "\n", encoding="utf-8")
    kind, message = ANSYSRunner()._detect_error(0, log)
    assert kind == "solver_error" and "3 error messages" in message


def test_huge_stream_is_scanned_at_head_and_tail_only():
    head = "\nNo license available\n"
    filler = "x" * (3 * module._STREAM_SCAN_CHARS)
    assert module._classify_streams(head + filler, "")[0] == "license"
    assert module._classify_streams(filler + head, "")[0] == "license"
    middle = "y" * (2 * module._STREAM_SCAN_CHARS) + head + "y" * (2 * module._STREAM_SCAN_CHARS)
    assert module._classify_streams(middle, "") is None


# --- release provenance --------------------------------------------------------


def test_unknown_release_is_refused_before_launch(tmp_path, monkeypatch):
    calls = _solve(monkeypatch)
    generic = _launcher(tmp_path / "bin" / "mapdl")
    result = _run(tmp_path, generic, require_known_release=True)
    assert (result.status, result.failure_kind) == (ANSYSRunStatus.FAILED, "unknown_release")
    assert result.launcher_name == "mapdl" and result.release is None
    assert calls == []


def test_unknown_release_is_allowed_when_not_required(tmp_path, monkeypatch):
    _solve(monkeypatch)
    result = _run(tmp_path, _launcher(tmp_path / "bin" / "mapdl"))
    assert result.status == ANSYSRunStatus.COMPLETED and result.release is None


def test_conflicting_release_evidence_is_refused(tmp_path, monkeypatch):
    calls = _solve(monkeypatch)
    mixed = _launcher(tmp_path / "v252" / "ansys" / "bin" / "winx64" / "ANSYS261.exe")
    result = _run(tmp_path, mixed, require_known_release=True)
    assert result.failure_kind == "unknown_release"
    assert "conflicting" in result.error_message
    assert calls == []


def test_environment_source_is_recorded(tmp_path, monkeypatch):
    _solve(monkeypatch)
    launcher = _launcher(tmp_path / "v252" / "ansys" / "bin" / "winx64" / "MAPDL.exe")
    monkeypatch.setenv("MAPDL_PATH", str(launcher))
    result = run_ansys(_script(tmp_path), output_dir=tmp_path / "out", require_known_release=True)
    assert result.status == ANSYSRunStatus.COMPLETED
    assert (result.launcher_name, result.discovery_source, result.release) == (
        "MAPDL.exe", "env:MAPDL_PATH", "252",
    )


@pytest.mark.parametrize(
    ("name", "release"),
    [("ansys261", "261"), ("ANSYS261.exe", "261"), ("ansys", None), ("ansys2611", None)],
)
def test_release_from_launcher_name(name, release):
    assert module._release_evidence(Path("bin") / name) == (release, False)


# --- discovery of versioned launchers ------------------------------------------


@pytest.fixture
def installation_root(tmp_path, monkeypatch):
    root = tmp_path / "installations"
    root.mkdir()

    def synthetic_path(value):
        return root if value == r"C:\Program Files\ANSYS Inc" else Path(value)

    monkeypatch.setattr(module, "Path", synthetic_path)
    monkeypatch.setattr(module.platform, "system", lambda: "Windows")
    return root


def _std(root, release, name):
    return _launcher(root / release / "ansys" / "bin" / "winx64" / name)


def test_versioned_standard_launcher_is_found(installation_root):
    expected = _std(installation_root, "v261", "ANSYS261.exe")
    _std(installation_root, "v252", "MAPDL.exe")
    runner = ANSYSRunner()
    assert runner._detect_executable() == expected
    assert (runner._discovery.source, runner._discovery.release) == ("standard", "261")


def test_generic_standard_launcher_precedes_versioned_in_one_release(installation_root):
    generic = _std(installation_root, "v261", "MAPDL.exe")
    _std(installation_root, "v261", "ANSYS261.exe")
    assert module._standard_paths() == [generic]


def _executable(path: Path) -> Path:
    _launcher(path)
    path.chmod(0o755)
    return path


@pytest.mark.skipif(os.name == "nt", reason="POSIX execute bit")
def test_path_versioned_launchers_newest_first(tmp_path, monkeypatch):
    old_dir, new_dir = tmp_path / "a", tmp_path / "b"
    older = _executable(old_dir / "ansys252")
    newer = _executable(new_dir / "ansys261")
    _launcher(new_dir / "ansys270")  # not executable: ignored
    _executable(new_dir / "ansys26")  # not a three-digit release: ignored
    monkeypatch.setenv("PATH", os.pathsep.join([str(old_dir), str(new_dir)]))
    assert _REAL_PATH_SCAN() == [newer, older]


@pytest.mark.skipif(os.name == "nt", reason="POSIX execute bit")
def test_relative_path_entry_gives_an_absolute_launcher(tmp_path, monkeypatch):
    launcher = _executable(tmp_path / "bin" / "ansys261")
    monkeypatch.chdir(tmp_path)
    monkeypatch.setenv("PATH", "bin")
    found = _REAL_PATH_SCAN()
    assert found == [launcher] and found[0].is_absolute()


def test_versioned_path_launcher_outranks_stale_generic_path(tmp_path, monkeypatch):
    versioned = _launcher(tmp_path / "bin" / "ansys261")
    monkeypatch.setattr(module, "_versioned_path_launchers", lambda: [versioned])
    monkeypatch.setattr(module.shutil, "which", lambda name: pytest.fail("generic probed"))
    runner = ANSYSRunner()
    assert runner._detect_executable() == versioned
    assert (runner._discovery.source, runner._discovery.release) == ("path", "261")


# --- workflow ------------------------------------------------------------------


def test_workflow_requires_a_known_release_by_default(tmp_path, monkeypatch):
    calls = _solve(monkeypatch)
    generic = _launcher(tmp_path / "bin" / "mapdl")
    cfg = {
        "basename": "ansys",
        "_config_dir_path": str(tmp_path),
        "ansys": {"script": "model.inp", "output_directory": "out",
                  "dry_run": False, "executable_path": str(generic)},
    }
    _script(tmp_path)
    with pytest.raises(RuntimeError, match="known release"):
        AnsysWorkflow().router(cfg)
    outputs = cfg["ansys"]["outputs"]
    assert (outputs["failure_kind"], outputs["launcher_name"], outputs["release"]) == (
        "unknown_release", "mapdl", None,
    )
    assert calls == []
