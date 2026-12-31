"""MAPDL runner and queue refuse a launch that differs from the approved packet (C1, #7049).

Offline: a stand-in shebang solver and synthetic ``lmstat`` text; no licensed solver runs.
"""
import math
import os
import sys
from unittest.mock import Mock

import numpy as np
import pytest

from digitalmodel.ansys.mapdl_queue import MapdlQueue
from digitalmodel.ansys.runner import ANSYSRunConfig, ANSYSRunner, ANSYSRunStatus
from tests.ansys.mapdl_log_fixture import NORMAL_END
from tests.ansys.test_mapdl_queue import FAKE, lmstat


@pytest.fixture
def solver(tmp_path):
    if os.name == "nt":
        pytest.skip("the shebang fake solver cannot be launched on Windows")
    exe = tmp_path / "bin" / "ansys261"
    exe.parent.mkdir()
    exe.write_text(FAKE.format(py=sys.executable, end=NORMAL_END), encoding="utf-8")
    exe.chmod(0o755)
    return exe


@pytest.fixture
def deck(tmp_path):
    path = tmp_path / "job.inp"
    path.write_text("/PREP7\nFINISH\n", encoding="utf-8")
    return path


def _runner(tmp_path, solver, deck, packet=None):
    runner = ANSYSRunner(ANSYSRunConfig(output_dir=tmp_path / "out", executable_path=solver,
                                        approved_launch_packet=packet))
    runner.prepare(deck)
    return runner


def test_packet_names_deck_executable_and_argv(tmp_path, solver, deck):
    packet = _runner(tmp_path, solver, deck).launch_packet()
    out = (tmp_path / "out").resolve()
    assert packet.executable == str(solver.resolve())
    assert packet.argv == (str(solver.resolve()), "-b", "-i", str(deck.resolve()),
                           "-o", str(out / "job.out"), "-smp")
    assert set(packet.inputs) == {"job.inp"}


def test_approved_packet_launches_and_is_recorded(tmp_path, solver, deck):
    packet = _runner(tmp_path, solver, deck).launch_packet()
    result = _runner(tmp_path, solver, deck, packet.to_dict()).execute()
    assert result.status == ANSYSRunStatus.COMPLETED
    assert result.launch_packet == packet.to_dict()


@pytest.mark.parametrize("change", ["deck", "executable", "argv"])
def test_changed_launch_is_refused_before_launch(tmp_path, solver, deck, change):
    packet = _runner(tmp_path, solver, deck).launch_packet()
    if change == "deck":
        deck.write_text("/PREP7\n! edited\nFINISH\n", encoding="utf-8")
    elif change == "executable":
        solver.write_text(solver.read_text(encoding="utf-8") + "# edited\n", encoding="utf-8")
    runner = ANSYSRunner(ANSYSRunConfig(
        output_dir=tmp_path / "out", executable_path=solver, approved_launch_packet=packet,
        extra_args=["-np", "2"] if change == "argv" else []))
    runner.prepare(deck)
    result = runner.execute()
    assert result.status == ANSYSRunStatus.FAILED
    assert result.failure_kind == "launch_packet"
    assert result.return_code is None and result.result_files == []
    assert not (tmp_path / "out" / "job.out").exists()


@pytest.mark.parametrize("bad", [True, np.True_, 1, np.int32(1), math.nan, 1j, "packet", []])
def test_config_refuses_a_packet_that_is_not_a_mapping(bad):
    with pytest.raises(TypeError, match="packet must be a mapping"):
        ANSYSRunConfig(approved_launch_packet=bad)


def test_config_refuses_a_malformed_packet_mapping():
    with pytest.raises(ValueError, match="SHA-256"):
        ANSYSRunConfig(approved_launch_packet={"inputs": {}, "argv": ["x"],
                                               "executable": "x", "executable_sha256": "ab"})


def _queue(tmp_path, solver, decks, **kw):
    return MapdlQueue(decks, output_dir=tmp_path / "q", feature="ansys",
                      machine_role="licensed-solve", lmstat=lmstat(1),
                      executable_path=solver, poll_seconds=0.01, **kw)


def test_queue_launches_only_decks_matching_their_packet(tmp_path, solver, deck):
    other = tmp_path / "two.inp"
    other.write_text("/PREP7\nFINISH\n", encoding="utf-8")
    packets = _queue(tmp_path, solver, [deck, other]).launch_packets()
    assert set(packets) == {"job.inp", "two.inp"}
    other.write_text("/PREP7\n! edited after approval\nFINISH\n", encoding="utf-8")
    result = _queue(tmp_path, solver, [deck, other], approved_launch_packets=packets).run()
    kinds = {r["deck"]: (r["status"], r["failure_kind"]) for r in result.receipts}
    assert kinds == {"job.inp": ("completed", None), "two.inp": ("failed", "launch_packet")}


def test_queue_refuses_missing_packets_duplicate_names_and_custom_run_job(tmp_path, solver, deck):
    packet = _queue(tmp_path, solver, [deck]).launch_packets()["job.inp"]
    other = tmp_path / "two.inp"
    other.write_text("x\n", encoding="utf-8")
    with pytest.raises(ValueError, match="two.inp"):
        _queue(tmp_path, solver, [deck, other], approved_launch_packets={"job.inp": packet})
    twin = tmp_path / "sub" / "job.inp"
    twin.parent.mkdir()
    twin.write_text("x\n", encoding="utf-8")
    with pytest.raises(ValueError, match="unique"):
        _queue(tmp_path, solver, [deck, twin], approved_launch_packets={"job.inp": packet})
    with pytest.raises(ValueError, match="run_job"):
        _queue(tmp_path, solver, [deck], approved_launch_packets={"job.inp": packet},
               run_job=lambda *a: None)
    for bad in (True, ["job.inp"], "job.inp"):
        with pytest.raises(TypeError, match="approved_launch_packets"):
            _queue(tmp_path, solver, [deck], approved_launch_packets=bad)


def test_verified_argv_survives_mutation_during_result_scan(tmp_path, deck, monkeypatch):
    args = ["-np", "2"]
    config = ANSYSRunConfig(output_dir=tmp_path / "out", executable_path=deck, extra_args=args)
    runner = ANSYSRunner(config)
    runner.prepare(deck)
    config.approved_launch_packet = runner.launch_packet()

    def scan(directory):
        args[-1] = "8"
        return {}

    monkeypatch.setattr(runner, "_snapshot_result_files", scan)
    launch = Mock(return_value=Mock(returncode=0, stdout="", stderr=""))
    monkeypatch.setattr("digitalmodel.ansys.runner._run_solver_process", launch)
    result = runner.execute()
    assert launch.call_args.args[0] == result.launch_packet["argv"]
    assert launch.call_args.args[0][-2:] == ["-np", "2"]


def test_relative_launcher_is_bound_to_parent_directory(tmp_path, deck, monkeypatch):
    monkeypatch.chdir(tmp_path)
    monkeypatch.setenv("ANSYS_MAPDL_PATH", "bin/ansys261.exe")
    out = tmp_path / "out"
    for root in (tmp_path, out):
        (root / "bin").mkdir(parents=True)
        (root / "bin/ansys261.exe").write_bytes(b"synthetic")
    launcher = tmp_path / "bin/ansys261.exe"
    config = ANSYSRunConfig(output_dir=out)
    runner = ANSYSRunner(config)
    runner.prepare(deck)
    packet = config.approved_launch_packet = runner.launch_packet()
    launcher.write_bytes(b"changed")
    launch = Mock(return_value=Mock(returncode=0, stdout="", stderr=""))
    monkeypatch.setattr("digitalmodel.ansys.runner._run_solver_process", launch)
    result = runner.execute()
    launch.assert_not_called()
    assert result.failure_kind == "launch_packet"
    assert packet.executable == packet.argv[0] == str(launcher.resolve())


@pytest.mark.parametrize("source", ["env:ANSYS_MAPDL_PATH", "path"])
def test_relative_launcher_cannot_inherit_departed_release(tmp_path, deck, monkeypatch, source):
    work = tmp_path / "v261"
    work.mkdir()
    launcher = tmp_path / "shared" / "MAPDL.exe"
    launcher.parent.mkdir()
    launcher.write_bytes(b"synthetic")
    launcher.chmod(0o755)
    monkeypatch.chdir(work)
    for name in ("ANSYS_MAPDL_PATH", "MAPDL_PATH", "ANSYS_EXECUTABLE"):
        monkeypatch.delenv(name, raising=False)
    monkeypatch.setenv("PATH", "../shared")
    monkeypatch.setattr("digitalmodel.ansys.runner._standard_paths", lambda: [])
    if source == "env:ANSYS_MAPDL_PATH":
        monkeypatch.setenv("ANSYS_MAPDL_PATH", "../shared/MAPDL.exe")
    launch = Mock(return_value=Mock(returncode=0, stdout="", stderr=""))
    monkeypatch.setattr("digitalmodel.ansys.runner._run_solver_process", launch)

    runner = ANSYSRunner(ANSYSRunConfig(output_dir=tmp_path / "out", require_known_release=True))
    runner.prepare(deck)
    result = runner.execute()
    assert result.discovery_source == source
    assert result.release is None
    assert (result.status, result.failure_kind) == (ANSYSRunStatus.FAILED, "unknown_release")
    launch.assert_not_called()
