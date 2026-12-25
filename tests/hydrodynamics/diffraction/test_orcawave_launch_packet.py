"""OrcaWave runner refuses a launch that differs from the approved packet (C1, #7049).

The executable is a stand-in file, the API path is switched off and
``subprocess.run`` is patched; no licensed solver is run.
"""

from __future__ import annotations

from unittest.mock import MagicMock, patch

import numpy as np
import pytest

from digitalmodel.hydrodynamics.diffraction.input_schemas import DiffractionSpec
from digitalmodel.hydrodynamics.diffraction.orcawave_runner import (
    OrcaWaveRunner,
    RunConfig,
    RunStatus,
)
from digitalmodel.solvers.launch_packet import LaunchPacket


@pytest.fixture
def exe(tmp_path):
    path = tmp_path / "bin" / "orcawave"
    path.parent.mkdir()
    path.write_bytes(b"stand-in solver v1")
    return path


def _runner(spec_path, out, exe, packet=None, use_api=False):
    runner = OrcaWaveRunner(
        RunConfig(
            output_dir=out,
            executable_path=exe,
            dry_run=False,
            use_api=use_api,
            approved_launch_packet=packet,
        )
    )
    runner.prepare(DiffractionSpec.from_yaml(spec_path))
    return runner


def _execute(runner):
    ok = MagicMock(returncode=0, stdout="", stderr="")
    with patch("subprocess.run", return_value=ok) as run:
        return runner.execute(), run


def test_packet_names_staged_inputs_executable_and_argv(ship_raos_spec_path, tmp_path, exe):
    runner = _runner(ship_raos_spec_path, tmp_path / "out", exe)
    packet = runner.launch_packet()
    deck = runner.result.input_file
    assert packet.executable == str(exe.resolve())
    assert packet.argv == (str(exe), str(deck))
    assert set(packet.inputs) == {deck.name, *(m.name for m in runner.result.mesh_files)}


def test_matching_packet_launches_and_is_recorded(ship_raos_spec_path, tmp_path, exe):
    runner = _runner(ship_raos_spec_path, tmp_path / "out", exe)
    approved = runner.launch_packet().to_dict()
    runner = _runner(ship_raos_spec_path, tmp_path / "out", exe, packet=approved)
    result, run = _execute(runner)
    assert run.call_count == 1
    assert result.status == RunStatus.COMPLETED
    assert list(run.call_args.args[0]) == approved["argv"]
    assert result.launch_packet == approved


@pytest.mark.parametrize("change", ["deck", "mesh", "executable", "argv"])
def test_mismatch_refuses_launch(ship_raos_spec_path, tmp_path, exe, change):
    runner = _runner(ship_raos_spec_path, tmp_path / "out", exe)
    runner._config.approved_launch_packet = runner.launch_packet()
    if change == "deck":
        deck = runner.result.input_file
        deck.write_text(deck.read_text() + "# edited after approval\n")
    elif change == "mesh":
        mesh = runner.result.mesh_files[0]
        mesh.write_bytes(mesh.read_bytes() + b"\n")
    elif change == "executable":
        exe.write_bytes(b"stand-in solver v2")
    else:
        runner._config.extra_args = ["--extra"]
    result, run = _execute(runner)
    assert run.call_count == 0
    assert result.status == RunStatus.FAILED
    assert result.failure_kind == "launch_packet"
    assert "approved packet" in result.error_message
    assert result.return_code is None
    assert result.validation_verdict == "SKIPPED"


def test_packet_refuses_api_path(ship_raos_spec_path, tmp_path, exe):
    runner = _runner(ship_raos_spec_path, tmp_path / "out", exe)
    approved = runner.launch_packet()
    runner = _runner(ship_raos_spec_path, tmp_path / "out", exe, packet=approved, use_api=True)
    with patch.object(OrcaWaveRunner, "_check_api_available", return_value=True), patch.object(
        OrcaWaveRunner, "_execute_via_api"
    ) as api:
        result, run = _execute(runner)
    assert api.call_count == 0 and run.call_count == 0
    assert result.failure_kind == "launch_packet"
    assert "use_api" in result.error_message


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
        RunConfig(approved_launch_packet=bad)


def test_config_accepts_packet_object(exe):
    packet = LaunchPacket({}, str(exe), "0" * 64, (str(exe),))
    assert RunConfig(approved_launch_packet=packet).approved_launch_packet == packet
    assert RunConfig(approved_launch_packet=packet.to_dict()).approved_launch_packet == packet


def test_launch_packet_needs_prepare_and_executable(ship_raos_spec_path, tmp_path):
    with pytest.raises(RuntimeError, match="prepare"):
        OrcaWaveRunner(RunConfig(output_dir=tmp_path)).launch_packet()
    runner = _runner(ship_raos_spec_path, tmp_path / "out", tmp_path / "missing")
    with pytest.raises(RuntimeError, match="executable"):
        runner.launch_packet()


def test_relative_output_dir_binds_the_same_files(ship_raos_spec_path, tmp_path, exe, monkeypatch):
    monkeypatch.chdir(tmp_path)
    runner = _runner(ship_raos_spec_path, "out", exe)
    approved = runner.launch_packet()
    assert approved.argv[1] == str(runner.result.input_file)
    runner = _runner(ship_raos_spec_path, "out", exe, packet=approved)
    result, run = _execute(runner)
    assert run.call_count == 1
    assert result.launch_packet == approved.to_dict()
