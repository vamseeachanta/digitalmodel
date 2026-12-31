"""AQWA runner refuses a launch that differs from the approved packet (C1, #7049).

The executable is a stand-in file and ``subprocess.run`` is patched; no licensed
solver is run.
"""

from __future__ import annotations

from pathlib import Path
from unittest.mock import MagicMock, patch

import numpy as np
import pytest

from digitalmodel.hydrodynamics.diffraction.aqwa_runner import (
    AQWARunConfig,
    AQWARunner,
    AQWARunStatus,
)
from digitalmodel.hydrodynamics.diffraction.input_schemas import DiffractionSpec
from digitalmodel.solvers.launch_packet import LaunchPacket


@pytest.fixture
def exe(tmp_path):
    path = tmp_path / "bin" / "aqwa.exe"
    path.parent.mkdir()
    path.write_bytes(b"stand-in solver v1")
    return path


def _runner(spec_path, out, exe, packet=None):
    runner = AQWARunner(
        AQWARunConfig(
            output_dir=out, executable_path=exe, dry_run=False, approved_launch_packet=packet
        )
    )
    runner.prepare(DiffractionSpec.from_yaml(spec_path))
    return runner


def _execute(runner):
    def _run(cmd, *args, cwd=None, **kwargs):
        Path(cwd, f"{Path(cmd[-1]).stem}.LIS").write_text("", encoding="utf-8")
        return MagicMock(returncode=0, stdout="", stderr="")

    with patch("subprocess.run", side_effect=_run) as run:
        return runner.execute(), run


def test_packet_names_staged_inputs_executable_and_argv(ship_raos_spec_path, tmp_path, exe):
    runner = _runner(ship_raos_spec_path, tmp_path / "out", exe)
    packet = runner.launch_packet()
    dat = runner.result.input_file
    assert packet.executable == str(exe.resolve())
    assert packet.argv == (str(exe), "/nowind", dat.name)
    assert dat.name in packet.inputs
    assert set(packet.inputs) == {dat.name, *(m.name for m in runner.result.mesh_files)}


def test_matching_packet_launches_and_is_recorded(ship_raos_spec_path, tmp_path, exe):
    runner = _runner(ship_raos_spec_path, tmp_path / "out", exe)
    approved = runner.launch_packet().to_dict()
    runner = _runner(ship_raos_spec_path, tmp_path / "out", exe, packet=approved)
    result, run = _execute(runner)
    assert run.call_count == 1
    assert result.failure_kind != "launch_packet"
    assert list(run.call_args.args[0]) == approved["argv"]
    assert result.launch_packet == approved


@pytest.mark.parametrize("change", ["deck", "executable", "argv"])
def test_mismatch_refuses_launch(ship_raos_spec_path, tmp_path, exe, change):
    runner = _runner(ship_raos_spec_path, tmp_path / "out", exe)
    runner._config.approved_launch_packet = runner.launch_packet()
    if change == "deck":
        dat = runner.result.input_file
        dat.write_text(dat.read_text() + "* edited after approval\n")
    elif change == "executable":
        exe.write_bytes(b"stand-in solver v2")
    else:
        runner._config.extra_args = ["/extra"]
    result, run = _execute(runner)
    assert run.call_count == 0
    assert result.status == AQWARunStatus.FAILED
    assert result.failure_kind == "launch_packet"
    assert "approved packet" in result.error_message
    assert result.return_code is None
    assert result.validation_verdict == "SKIPPED"


def test_no_packet_keeps_unbound_launch(ship_raos_spec_path, tmp_path, exe):
    result, run = _execute(_runner(ship_raos_spec_path, tmp_path / "out", exe))
    assert run.call_count == 1
    assert result.launch_packet is None


@pytest.mark.parametrize(
    "bad",
    [True, np.bool_(True), 1, np.int32(1), float("nan"), "packet", b"x", [1], {"inputs": {}}],
)
def test_config_refuses_malformed_packet(bad):
    with pytest.raises((TypeError, ValueError, KeyError)):
        AQWARunConfig(approved_launch_packet=bad)


def test_config_accepts_packet_object(tmp_path, exe):
    packet = LaunchPacket({}, str(exe), "0" * 64, (str(exe),))
    assert AQWARunConfig(approved_launch_packet=packet).approved_launch_packet == packet
    assert AQWARunConfig(approved_launch_packet=packet.to_dict()).approved_launch_packet == packet


def test_launch_packet_needs_prepare_and_executable(ship_raos_spec_path, tmp_path):
    with pytest.raises(RuntimeError, match="prepare"):
        AQWARunner(AQWARunConfig(output_dir=tmp_path)).launch_packet()
    runner = _runner(ship_raos_spec_path, tmp_path / "out", tmp_path / "missing.exe")
    with patch.object(runner, "_detect_executable", return_value=None):
        with pytest.raises(RuntimeError, match="executable"):
            runner.launch_packet()
