"""Tests for the approved launch packet check (#7049, control C1)."""

import hashlib
import sys

import numpy as np
import pytest

from digitalmodel.solvers.launch_packet import (
    LaunchPacket,
    LaunchPacketMismatch,
    record_launch_packet,
    verify_launch_packet,
)


@pytest.fixture()
def staged(tmp_path):
    exe = tmp_path / "solver.exe"
    exe.write_bytes(b"solver build 1")
    deck = tmp_path / "model.dat"
    deck.write_bytes(b"deck v1")
    return tmp_path, exe, deck


def test_record_binds_input_executable_and_argv(staged):
    root, exe, deck = staged
    packet = record_launch_packet([str(exe), "/nowind", "model.dat"], {"deck": deck})
    assert packet.inputs == {"deck": hashlib.sha256(b"deck v1").hexdigest()}
    assert packet.executable == str(exe.resolve())
    assert packet.executable_sha256 == hashlib.sha256(b"solver build 1").hexdigest()
    assert packet.argv == (str(exe), "/nowind", "model.dat")


def test_verify_passes_when_nothing_changed(staged):
    root, exe, deck = staged
    argv = [str(exe), "model.dat"]
    approved = record_launch_packet(argv, {"deck": deck})
    restored = LaunchPacket.from_dict(approved.to_dict())
    assert verify_launch_packet(restored, argv, {"deck": deck}) == approved


@pytest.mark.parametrize("change", ["deck", "executable", "argv", "extra_input"])
def test_verify_refuses_each_kind_of_drift(staged, change):
    root, exe, deck = staged
    argv = [str(exe), "model.dat"]
    inputs = {"deck": deck}
    approved = record_launch_packet(argv, inputs)
    if change == "deck":
        deck.write_bytes(b"deck v2")
    elif change == "executable":
        exe.write_bytes(b"solver build 2")
    elif change == "argv":
        argv = [*argv, "/extra"]
    else:
        other = root / "mesh.gdf"
        other.write_bytes(b"mesh")
        inputs = {"deck": deck, "mesh": other}
    with pytest.raises(LaunchPacketMismatch, match="differs from the approved packet"):
        verify_launch_packet(approved, argv, inputs)


def test_bare_command_resolves_on_path():
    packet = record_launch_packet([sys.executable, "-c", "pass"], {})
    assert packet.executable_sha256 == LaunchPacket.from_dict(packet.to_dict()).executable_sha256


@pytest.mark.parametrize(
    "argv",
    ["solver.exe model.dat", [], [None], [True], [np.int32(1)], [b"solver"], ["solver\x00"], ["no-such-exe-7049"]],
)
def test_record_refuses_malformed_argv(staged, argv):
    with pytest.raises((TypeError, ValueError)):
        record_launch_packet(argv, {})


@pytest.mark.parametrize(
    "inputs",
    [
        None,
        {"deck": None},
        {"deck": 1.5},
        {"deck": np.nan},
        {True: "model.dat"},
        {"": "model.dat"},
        {"deck": "missing.dat"},
        {"deck": "."},
    ],
)
def test_record_refuses_malformed_inputs(staged, inputs):
    root, exe, deck = staged
    with pytest.raises((TypeError, ValueError)):
        record_launch_packet([str(exe)], inputs, cwd=root)


@pytest.mark.parametrize(
    "field, value",
    [("executable_sha256", "abc"), ("executable_sha256", None), ("inputs", {"deck": "G" * 64}), ("argv", "x")],
)
def test_from_dict_refuses_malformed_packet(staged, field, value):
    root, exe, deck = staged
    data = record_launch_packet([str(exe)], {"deck": deck}).to_dict()
    data[field] = value
    with pytest.raises((TypeError, ValueError)):
        LaunchPacket.from_dict(data)
