"""AQWA runner classes a licence denial as its own failure kind (#7050).

Solver output here is synthetic; no licensed solver is run.
"""

from __future__ import annotations

from pathlib import Path
from unittest.mock import MagicMock, patch

import pytest

from digitalmodel.ansys.runner import license_failure_excerpt
from digitalmodel.hydrodynamics.diffraction.aqwa_runner import (
    AQWARunConfig,
    AQWARunner,
    AQWARunResult,
    AQWARunStatus,
)
from digitalmodel.hydrodynamics.diffraction.input_schemas import DiffractionSpec


def _execute(spec_path: Path, tmp_path: Path, rc: int, out: str, err: str, lis: str | None):
    runner = AQWARunner(
        AQWARunConfig(output_dir=tmp_path, executable_path=Path("aqwa.exe"), dry_run=False)
    )
    runner.prepare(DiffractionSpec.from_yaml(spec_path))
    proc = MagicMock(returncode=rc, stdout=out, stderr=err)

    def _run(cmd, *args, cwd=None, **kwargs):
        if lis is not None:
            Path(cwd, f"{Path(cmd[-1]).stem}.LIS").write_text(lis, encoding="utf-8")
        return proc

    with patch.object(runner, "_detect_executable", return_value=Path("aqwa.exe")):
        with patch("subprocess.run", side_effect=_run):
            return runner.execute()


@pytest.mark.parametrize(
    "rc, out, err, lis",
    [
        (1, "", "License error", None),  # denial with a nonzero exit
        (0, " LICENSE ERROR: checkout denied\n", "", ""),  # rc=0, stdout
        (0, "", "", " *** Unable to obtain a licence for AQWA\n"),  # rc=0, LIS only
        (0, "", "FlexNet Licensing error:-15,10\n", ""),  # stderr only
    ],
)
def test_licence_denial_is_its_own_failure_kind(ship_raos_spec_path, tmp_path, rc, out, err, lis):
    result = _execute(ship_raos_spec_path, tmp_path, rc, out, err, lis)
    assert result.status == AQWARunStatus.FAILED
    assert result.failure_kind == "license"
    assert "licen" in result.error_message.lower()
    assert result.validation_verdict == "SKIPPED"


@pytest.mark.parametrize(
    "rc, out, err, lis",
    [
        (1, "", "Segmentation fault", None),
        (0, " **** ERROR **** IN DECK 2\n", "", ""),
        (0, "", "", None),  # no current .LIS listing
    ],
)
def test_other_failures_are_solver_errors(ship_raos_spec_path, tmp_path, rc, out, err, lis):
    result = _execute(ship_raos_spec_path, tmp_path, rc, out, err, lis)
    assert result.status == AQWARunStatus.FAILED
    assert result.failure_kind == "solver_error"


def test_failure_kind_defaults_to_none():
    assert AQWARunResult(status=AQWARunStatus.PENDING).failure_kind is None


def test_dry_run_has_no_failure_kind(ship_raos_spec_path, tmp_path):
    runner = AQWARunner(AQWARunConfig(output_dir=tmp_path, dry_run=True))
    result = runner.run(DiffractionSpec.from_yaml(ship_raos_spec_path))
    assert result.status == AQWARunStatus.DRY_RUN
    assert result.failure_kind is None


@pytest.mark.parametrize(
    "text, found",
    [
        ("License checkout denied", True),
        ("could not obtain licenses", True),
        ("FLEXlm error -15", True),
        ("Analysis complete; licence returned", False),
        ("", False),
    ],
)
def test_license_failure_excerpt(text, found):
    assert (license_failure_excerpt(text) is not None) is found


@pytest.mark.parametrize("bad", [None, b"License error", 1, True, float("nan")])
def test_license_failure_excerpt_refuses_non_text(bad):
    with pytest.raises(TypeError):
        license_failure_excerpt(bad)
