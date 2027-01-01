"""OrcaWave runner classes a licence denial as its own failure kind (#7050).

Solver output and OrcFxAPI errors here are synthetic; no licensed solver is run.
"""

from __future__ import annotations

from pathlib import Path
from unittest.mock import MagicMock, patch

import pytest

from digitalmodel.hydrodynamics.diffraction.input_schemas import DiffractionSpec
from digitalmodel.hydrodynamics.diffraction.orcawave_runner import (
    OrcaWaveRunner,
    RunConfig,
    RunResult,
    RunStatus,
)


def _runner(spec_path: Path, tmp_path: Path, use_api: bool) -> OrcaWaveRunner:
    runner = OrcaWaveRunner(
        RunConfig(
            output_dir=tmp_path,
            executable_path=Path("orcawave.exe"),
            dry_run=False,
            use_api=use_api,
        )
    )
    runner.prepare(DiffractionSpec.from_yaml(spec_path))
    return runner


def _execute_subprocess(spec_path, tmp_path, rc, out, err):
    runner = _runner(spec_path, tmp_path, use_api=False)
    proc = MagicMock(returncode=rc, stdout=out, stderr=err)
    with patch.object(runner, "_detect_executable", return_value=Path("orcawave.exe")):
        def calculate(cmd, **kwargs):
            Path(cmd[1]).with_suffix(".owr").write_bytes(b"results")
            return proc
        with patch("subprocess.run", side_effect=calculate):
            return runner.execute()


def _execute_api(spec_path, tmp_path, exc):
    runner = _runner(spec_path, tmp_path, use_api=True)
    fake_module = MagicMock()
    fake_module.Diffraction.side_effect = exc
    with patch.object(OrcaWaveRunner, "_check_api_available", return_value=True), \
            patch.dict("sys.modules", {"OrcFxAPI": fake_module}):
        return runner.execute()


@pytest.mark.parametrize(
    "rc, out, err",
    [
        (1, "", "License error"),  # denial with a nonzero exit
        (0, "Licence checkout denied\n", ""),  # rc=0, stdout only
        (0, "", "Could not obtain a licence for OrcaWave\n"),  # rc=0, stderr
        (3, "", "FlexNet Licensing error:-15,10\n"),
    ],
)
def test_subprocess_licence_denial_is_its_own_failure_kind(
    ship_raos_spec_path, tmp_path, rc, out, err
):
    result = _execute_subprocess(ship_raos_spec_path, tmp_path, rc, out, err)
    assert result.status == RunStatus.FAILED
    assert result.failure_kind == "license"
    assert "licence failure" in result.error_message
    assert result.validation_verdict == "SKIPPED"


@pytest.mark.parametrize(
    "rc, out, err",
    [
        (1, "", "Segmentation fault"),
        (2, "", ""),
        (-1, "", "Timeout after 10 seconds"),
    ],
)
def test_subprocess_other_failures_are_solver_errors(
    ship_raos_spec_path, tmp_path, rc, out, err
):
    result = _execute_subprocess(ship_raos_spec_path, tmp_path, rc, out, err)
    assert result.status == RunStatus.FAILED
    assert result.failure_kind == "solver_error"


def test_subprocess_success_has_no_failure_kind(ship_raos_spec_path, tmp_path):
    result = _execute_subprocess(ship_raos_spec_path, tmp_path, 0, "done", "")
    assert result.status == RunStatus.COMPLETED
    assert result.failure_kind is None


def test_api_licence_denial_is_its_own_failure_kind(ship_raos_spec_path, tmp_path):
    result = _execute_api(
        ship_raos_spec_path, tmp_path, RuntimeError("Unable to obtain a licence")
    )
    assert result.status == RunStatus.FAILED
    assert result.failure_kind == "license"
    assert "licence failure" in result.error_message
    assert result.validation_verdict == "SKIPPED"


def test_api_other_error_is_solver_error(ship_raos_spec_path, tmp_path):
    result = _execute_api(
        ship_raos_spec_path, tmp_path, RuntimeError("Mesh panel 12 is degenerate")
    )
    assert result.status == RunStatus.FAILED
    assert result.failure_kind == "solver_error"
    assert result.error_message == "Mesh panel 12 is degenerate"


def test_failure_kind_defaults_to_none():
    assert RunResult(status=RunStatus.PENDING).failure_kind is None


def test_dry_run_has_no_failure_kind(ship_raos_spec_path, tmp_path):
    runner = OrcaWaveRunner(RunConfig(output_dir=tmp_path, dry_run=True))
    result = runner.run(DiffractionSpec.from_yaml(ship_raos_spec_path))
    assert result.status == RunStatus.DRY_RUN
    assert result.failure_kind is None


@pytest.mark.parametrize("bad", [b"License error", 1, True, float("nan"), 1j])
def test_licence_detector_refuses_non_text(bad):
    with pytest.raises(TypeError):
        OrcaWaveRunner._detect_licence_failure(bad, "")
    with pytest.raises(TypeError):
        OrcaWaveRunner._detect_licence_failure("", bad)


def test_licence_detector_reads_none_as_empty():
    assert OrcaWaveRunner._detect_licence_failure(None, None) is None
