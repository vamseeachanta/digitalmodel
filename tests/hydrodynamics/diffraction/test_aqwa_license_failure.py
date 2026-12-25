"""AQWA runner classes a licence denial as its own failure kind (#7050).

Solver output here is synthetic; no licensed solver is run.
"""

from __future__ import annotations

from datetime import datetime, timedelta
from pathlib import Path
from unittest.mock import MagicMock, patch

import numpy as np
import pytest

from digitalmodel.ansys.runner import (
    aqwa_license_failure_excerpt,
    license_failure_excerpt,
)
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


# --- #7078 after-merge read: AQWA's serial fall-back is not a licence denial ---

# Message strings held in Aqwa.exe (v181, v261), as quoted by the second reader.
SERIAL_FALLBACK = "I? No parallel licenses available - Continue in serial"
REAL_DENIALS = (
    "E!THERE IS NO LICENCE AVAILABLE FOR AQWA",
    "E! Licence error - Licence expired.",
    "GINO License Error",
)
SHIP_RAOS_LIS = (
    Path(__file__).resolve().parents[3]
    / "docs/domains/aqwa/examples/03_dat/001_ship_raos/001_SHIP_RAOS.LIS"
)


@pytest.mark.parametrize("where", ["stdout", "lis"])
def test_serial_fallback_line_does_not_fail_a_finished_run(
    ship_raos_spec_path, tmp_path, where
):
    lis = SHIP_RAOS_LIS.read_text(errors="replace")
    out = ""
    if where == "stdout":
        out = f" {SERIAL_FALLBACK}\n"
    else:
        lis = f" {SERIAL_FALLBACK}\n{lis}"
    result = _execute(ship_raos_spec_path, tmp_path, 0, out, "", lis)
    assert result.status == AQWARunStatus.COMPLETED
    assert result.failure_kind is None


@pytest.mark.parametrize("line", REAL_DENIALS)
def test_real_aqwa_denial_in_lis_is_licence_kind(ship_raos_spec_path, tmp_path, line):
    lis = f"{SERIAL_FALLBACK}\n {line}\n" + SHIP_RAOS_LIS.read_text(errors="replace")
    result = _execute(ship_raos_spec_path, tmp_path, 0, "", "", lis)
    assert result.status == AQWARunStatus.FAILED
    assert result.failure_kind == "license"


@pytest.mark.parametrize(
    "text, found",
    [
        (SERIAL_FALLBACK, False),
        (f"  {SERIAL_FALLBACK}\r\n", False),
        ("I? No licence checkout needed for this module", False),
        ("No parallel licenses available - CONTINUE IN SERIAL", False),
        (REAL_DENIALS[0], True),
        (REAL_DENIALS[1], True),
        (REAL_DENIALS[2], True),
        (f"{SERIAL_FALLBACK}\nE! Licence error - Licence expired.", True),
        ("Licence\rdenied", True),  # one line for the shared class, as before
        ("x I? No licence available", True),  # the prefix must lead the line
        ("", False),
    ],
)
def test_aqwa_license_failure_excerpt(text, found):
    assert (aqwa_license_failure_excerpt(text) is not None) is found


BAD_TEXT = [
    None, b"E! Licence error", bytearray(b"x"), 1, True, np.bool_(True),
    np.int64(0), np.timedelta64(1, "s"), float("nan"), np.float64("nan"),
    1j, datetime(2026, 12, 25), timedelta(seconds=1),
    np.ma.masked, ["E! Licence error"],
]


@pytest.mark.parametrize("bad", BAD_TEXT)
def test_aqwa_license_failure_excerpt_refuses_non_text(bad):
    with pytest.raises(TypeError):
        aqwa_license_failure_excerpt(bad)


@pytest.mark.parametrize("position", [0, 1, 2])
@pytest.mark.parametrize("bad", BAD_TEXT)
def test_detect_licence_failure_refuses_non_text(bad, position):
    args = ["", "", ""]
    args[position] = bad
    with pytest.raises(TypeError):
        AQWARunner._detect_licence_failure(*args)


def test_detect_licence_failure_skips_info_lines_in_every_stream():
    assert AQWARunner._detect_licence_failure(
        SERIAL_FALLBACK, SERIAL_FALLBACK, SERIAL_FALLBACK
    ) is None
    message = AQWARunner._detect_licence_failure(
        SERIAL_FALLBACK, "", f"{SERIAL_FALLBACK}\n{REAL_DENIALS[0]}"
    )
    assert message.startswith("AQWA LIS reported a licence failure")
