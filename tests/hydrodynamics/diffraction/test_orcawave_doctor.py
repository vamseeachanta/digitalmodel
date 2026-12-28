"""OrcaWave doctor diagnostics (#613).

Covers the unlicensed-Linux behavior (real on this host) and mocked-OrcFxAPI
behavior, plus the documented exit-code policy.
"""

from __future__ import annotations

from pathlib import Path
from unittest.mock import patch

import pytest
from click.testing import CliRunner

from digitalmodel.hydrodynamics.diffraction import orcawave_doctor, orcawave_runner
from digitalmodel.hydrodynamics.diffraction.cli import cli
from digitalmodel.hydrodynamics.diffraction.orcawave_doctor import run_doctor


@pytest.fixture(autouse=True)
def _no_host_orcina_install(monkeypatch):
    """Keep results independent of a combined OrcaFlex install on the host."""
    monkeypatch.setattr(
        orcawave_runner, "_COMBINED_INSTALL_ROOTS", [], raising=False
    )


def _by_name(checks, name):
    return next(c for c in checks if c.name == name)


class TestRunDoctorCombinedInstall:
    def test_finds_orcawave_in_combined_orcaflex_folder(
        self, tmp_path, monkeypatch
    ):
        """#4181: OrcaWave64.exe under <root>/<version>/ without ORCAWAVE_PATH."""
        monkeypatch.delenv("ORCAWAVE_PATH", raising=False)
        root = tmp_path / "Orcina" / "OrcaFlex"
        (root / "11.6").mkdir(parents=True)
        (root / "11.6" / "OrcaWave.exe").touch()
        (root / "11.6" / "OrcaWave64.exe").touch()
        (root / "11.6" / "OrcaWave64.exe").chmod(0o755)
        monkeypatch.setattr(
            orcawave_runner, "_COMBINED_INSTALL_ROOTS", [root], raising=False
        )
        monkeypatch.setattr(orcawave_runner, "_STANDARD_PATHS", [])
        monkeypatch.setattr(
            orcawave_doctor, "_orcfxapi_info", lambda: (False, "not importable")
        )
        checks, capability = run_doctor(output_dir=tmp_path / "out")
        exe = _by_name(checks, "OrcaWave executable")
        assert exe.status == "PASS"
        assert str(root / "11.6" / "OrcaWave64.exe") in exe.detail
        assert capability == "subprocess-solve"


class TestRunDoctorUnlicensedHost:
    """Real behavior on this Linux box (no OrcFxAPI, no OrcaWave.exe)."""

    def test_no_stack_trace_and_dry_run_capability(self, tmp_path, monkeypatch):
        monkeypatch.delenv("ORCAWAVE_PATH", raising=False)
        checks, capability = run_doctor(output_dir=tmp_path)
        assert capability == "dry-run-only"
        api = _by_name(checks, "OrcFxAPI binding")
        assert api.status == "WARN"
        assert "not importable" in api.detail

    def test_capability_check_mentions_dry_run(self, tmp_path, monkeypatch):
        monkeypatch.delenv("ORCAWAVE_PATH", raising=False)
        checks, _ = run_doctor(output_dir=tmp_path)
        host = _by_name(checks, "Host capability")
        assert host.status == "WARN"
        assert "dry-run only" in host.detail

    def test_output_dir_writable_pass(self, tmp_path):
        checks, _ = run_doctor(output_dir=tmp_path / "new")
        assert _by_name(checks, "Output directory").status == "PASS"

    def test_orcawave_path_env_reported(self, tmp_path, monkeypatch):
        exe = tmp_path / "orcawave"
        exe.write_text("")
        exe.chmod(0o755)
        monkeypatch.setenv("ORCAWAVE_PATH", str(exe))
        checks, capability = run_doctor(output_dir=tmp_path)
        env = _by_name(checks, "ORCAWAVE_PATH")
        assert env.status == "PASS"
        assert str(exe) in env.detail
        assert capability == "subprocess-solve"

    def test_explicit_executable_missing_is_fail(self, tmp_path):
        checks, _ = run_doctor(
            output_dir=tmp_path, executable=tmp_path / "nope.exe"
        )
        assert _by_name(checks, "Explicit executable").status == "FAIL"


class TestRunDoctorMockedApi:
    def test_api_present_gives_api_solve(self, tmp_path, monkeypatch):
        monkeypatch.delenv("ORCAWAVE_PATH", raising=False)
        with patch.object(
            orcawave_doctor,
            "_orcfxapi_info",
            return_value=(True, "OrcFxAPI importable (DLL version 11.6)"),
        ):
            checks, capability = run_doctor(output_dir=tmp_path)
        assert capability == "api-solve"
        assert _by_name(checks, "OrcFxAPI binding").status == "PASS"
        license_check = _by_name(checks, "OrcaWave license")
        assert "solve time" in license_check.detail


class TestCliExitPolicy:
    def test_default_exit_zero_on_dry_run_host(self, tmp_path, monkeypatch):
        monkeypatch.delenv("ORCAWAVE_PATH", raising=False)
        result = CliRunner().invoke(
            cli, ["orcawave-doctor", "-o", str(tmp_path)]
        )
        assert result.exit_code == 0, result.output
        assert "dry-run only" in result.output
        assert "[OK] Host usable (dry-run-only)" in result.output

    def test_require_solver_exits_nonzero_on_dry_run_host(
        self, tmp_path, monkeypatch
    ):
        monkeypatch.delenv("ORCAWAVE_PATH", raising=False)
        result = CliRunner().invoke(
            cli, ["orcawave-doctor", "-o", str(tmp_path), "--require-solver"]
        )
        assert result.exit_code == 1
        assert "--require-solver" in result.output

    def test_explicit_missing_executable_exits_nonzero(self, tmp_path):
        result = CliRunner().invoke(
            cli,
            [
                "orcawave-doctor",
                "-o",
                str(tmp_path),
                "--executable",
                str(tmp_path / "nope.exe"),
            ],
        )
        assert result.exit_code == 1
        assert "Hard failures" in result.output


def test_directory_is_not_a_solver(tmp_path, monkeypatch):
    monkeypatch.setattr(orcawave_doctor, "_orcfxapi_info", lambda: (False, "missing"))
    checks, capability = run_doctor(executable=tmp_path)
    assert _by_name(checks, "Explicit executable").status == "FAIL"
    assert capability == "dry-run-only"


@pytest.mark.parametrize("name", ["brief.txt", "brief.exe"])
@pytest.mark.parametrize("explicit", [True, False])
def test_windows_rejects_ordinary_files(tmp_path, monkeypatch, name, explicit):
    import ctypes
    from unittest.mock import MagicMock

    file = tmp_path / name
    file.write_text("ordinary text")
    monkeypatch.setattr(orcawave_doctor, "_orcfxapi_info", lambda: (False, "missing"))
    monkeypatch.setattr(orcawave_doctor.platform, "system", lambda: "Windows")
    monkeypatch.setattr(orcawave_doctor.os, "access", lambda *args: True)
    monkeypatch.setenv("ORCAWAVE_PATH", str(file))
    windows = MagicMock()
    windows.kernel32.GetBinaryTypeW.return_value = 0
    monkeypatch.setattr(ctypes, "windll", windows, raising=False)
    checks, capability = run_doctor(tmp_path, file if explicit else None)
    check = "Explicit executable" if explicit else "OrcaWave executable"
    assert _by_name(checks, check).status == ("FAIL" if explicit else "WARN")
    assert capability == "dry-run-only"


@pytest.mark.parametrize("kind", [0, 6])
def test_windows_native_binary(tmp_path, monkeypatch, kind):
    import ctypes
    from unittest.mock import MagicMock

    file = tmp_path / "driver.exe"
    file.touch()
    monkeypatch.setattr(orcawave_doctor, "_orcfxapi_info", lambda: (False, "missing"))
    monkeypatch.setattr(orcawave_doctor.platform, "system", lambda: "Windows")

    def get_type(path, result):
        assert path == str(file.resolve())
        result._obj.value = kind
        return 1

    windows = MagicMock()
    windows.kernel32.GetBinaryTypeW.side_effect = get_type
    monkeypatch.setattr(ctypes, "windll", windows, raising=False)
    checks, capability = run_doctor(tmp_path, file)
    assert _by_name(checks, "Explicit executable").status == "PASS"
    assert capability == "subprocess-solve"
