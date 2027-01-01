"""OrcaWave runner refuses a launch that differs from the approved packet (C1, #7049).

The executable is a stand-in file, the API path is switched off and
``subprocess.run`` is patched; no licensed solver is run.
"""

from __future__ import annotations

import sys
from pathlib import Path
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
    def calculate(cmd, **kwargs):
        Path(cmd[1]).with_suffix(".owr").write_bytes(b"results")
        return ok

    with patch("subprocess.run", side_effect=calculate) as run:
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


def _reporting_solver(tmp_path):
    """Stand-in solver that prints its cwd and the SHA-256 of the file it opens."""
    path = tmp_path / "bin" / "reporting_solver"
    path.parent.mkdir(exist_ok=True)
    path.write_text(
        f"#!{sys.executable}\n"
        "import hashlib, os, sys, pathlib\n"
        "pathlib.Path(sys.argv[1]).with_suffix('.owr').write_bytes(b'results')\n"
        "print('cwd=' + os.getcwd())\n"
        "with open(sys.argv[1], 'rb') as f:\n"
        "    print('sha256=' + hashlib.sha256(f.read()).hexdigest())\n"
    )
    path.chmod(0o755)
    return path


@pytest.mark.skipif(sys.platform == "win32", reason="POSIX shebang stand-in solver")
def test_relative_output_dir_binds_the_same_files(ship_raos_spec_path, tmp_path, monkeypatch):
    """#7262 follow-up: the solver opens the deck the packet hashed.

    No patched subprocess: a real stand-in solver reports what it opened. An
    unapproved deck is planted where the relative argv would resolve against
    the solver's cwd (output_dir), so a mismatch shows as a wrong digest.
    """
    monkeypatch.chdir(tmp_path)
    exe = _reporting_solver(tmp_path)
    runner = _runner(ship_raos_spec_path, "out", exe)
    approved = runner.launch_packet()
    deck = runner.result.input_file
    planted = tmp_path / "out" / "out" / deck.name
    planted.parent.mkdir(parents=True, exist_ok=True)
    planted.write_text("unapproved deck\n")
    runner = _runner(ship_raos_spec_path, "out", exe, packet=approved)
    result = runner.execute()
    assert result.status == RunStatus.COMPLETED, result.error_message
    assert result.launch_packet == approved.to_dict()
    opened = dict(line.split("=", 1) for line in result.stdout.split())
    assert opened["sha256"] == approved.inputs[deck.name]
    assert Path(opened["cwd"]).resolve() == (tmp_path / "out").resolve()


@pytest.mark.skipif(sys.platform == "win32", reason="POSIX shebang stand-in solver")
def test_relative_executable_path_binds_the_file_that_was_found(ship_raos_spec_path, tmp_path, monkeypatch):
    """A relative executable_path is found against the process cwd; the packet
    and the launch from cwd=output_dir must name that same file."""
    monkeypatch.chdir(tmp_path)
    exe = _reporting_solver(tmp_path)
    rel = exe.relative_to(tmp_path)
    runner = _runner(ship_raos_spec_path, "out", rel)
    approved = runner.launch_packet()
    assert approved.executable == str(exe.resolve())
    runner = _runner(ship_raos_spec_path, "out", rel, packet=approved)
    result = runner.execute()
    assert result.status == RunStatus.COMPLETED, result.error_message
    opened = dict(line.split("=", 1) for line in result.stdout.split())
    assert opened["sha256"] == approved.inputs[runner.result.input_file.name]
