"""Go-by-folder checkpoints are JSON only: no pickle is written or read (#2453)."""

import json
import pickle

import numpy as np
import pytest

from digitalmodel.workflows.automation.go_by_folder.checkpoint import (
    CheckpointManager,
    CheckpointState,
)


@pytest.fixture
def manager(tmp_path):
    mgr = CheckpointManager(tmp_path / "target")
    mgr.initialize(tmp_path / "source", {"mode": "test"})
    mgr.update_progress(phase="scanning", processed_file="a.txt")
    assert mgr.save(force=True) is True
    return mgr


def _plant_pickle(path):
    # A stand-in for an untrusted pickle left in the folder by an earlier run.
    with open(path, "wb") as handle:
        pickle.dump(CheckpointState(current_phase="from_pickle"), handle)


def test_save_writes_no_pickle_files(manager):
    manager.save(force=True)  # a second save also rotates the backup
    names = sorted(p.name for p in manager.checkpoint_dir.iterdir())
    assert "state.pkl" not in names
    assert "state.backup" not in names


def test_load_ignores_leftover_state_pickle(manager):
    _plant_pickle(manager.checkpoint_dir / "state.pkl")
    state = CheckpointManager(manager.target_path).load()
    assert state.current_phase == "scanning"
    assert state.processed_files == ["a.txt"]


def test_backup_load_ignores_leftover_state_pickle(manager):
    manager.save(force=True)  # checkpoint.backup now holds the "scanning" state
    _plant_pickle(manager.checkpoint_dir / "state.backup")
    (manager.checkpoint_dir / "checkpoint.sha256").write_text("0" * 64)
    state = CheckpointManager(manager.target_path).load()
    assert state.current_phase == "scanning"


@pytest.mark.parametrize(
    "value",
    [{1, 2}, float("nan"), float("inf"), np.int32(3), 1 + 2j, b"x",
     np.int64(3), np.float32(1.5), np.bool_(True), np.float64("nan")],
    ids=["set", "nan", "inf", "int32", "complex", "bytes",
         "int64", "float32", "np-bool", "np-nan"],
)
def test_save_refuses_values_json_cannot_hold_and_keeps_checkpoint(manager, value):
    checkpoint = manager.checkpoint_dir / "checkpoint.json"
    before = checkpoint.read_bytes()
    manager.state.progress["bad"] = value
    assert manager.save(force=True) is False
    assert checkpoint.read_bytes() == before
    assert json.loads(before)["progress"].get("bad") is None


def test_round_trip_keeps_plain_json_state(manager):
    manager.update_phase_progress("copying", copied=2, ratio=0.5, note=None)
    assert manager.save(force=True) is True
    state = CheckpointManager(manager.target_path).load()
    assert state.phase_progress == {"copying": {"copied": 2, "ratio": 0.5, "note": None}}
    assert state.config == {"mode": "test"}


# Follow-up to #6716: json.dumps encodes these, but resume would return a
# different value (a tuple as a list, a non-str key as a str), so save refuses.
@pytest.mark.parametrize(
    "value",
    [
        (1, 2),
        {"a": [(1,)]},
        {1: "a"},
        {True: "a"},
        {None: "a"},
        {1.5: "a"},
        {np.float64(1.5): "a"},
        {np.int64(1): "a"},
        {1: "a", "1": "b"},
    ],
    ids=[
        "tuple", "nested-tuple", "int-key", "bool-key", "none-key",
        "float-key", "np-float64-key", "np-int64-key", "colliding-keys",
    ],
)
def test_save_refuses_values_json_would_change(manager, value):
    checkpoint = manager.checkpoint_dir / "checkpoint.json"
    before = checkpoint.read_bytes()
    manager.state.progress["bad"] = value
    assert manager.save(force=True) is False
    assert checkpoint.read_bytes() == before


def test_save_refuses_tuple_in_phase_progress(manager):
    checkpoint = manager.checkpoint_dir / "checkpoint.json"
    before = checkpoint.read_bytes()
    manager.state.phase_progress = {"p": {"k": (1, 2)}}
    assert manager.save(force=True) is False
    assert checkpoint.read_bytes() == before


@pytest.mark.parametrize(
    "value",
    [np.float64(1.5), 10**400, -0.0, 5e-324, "\ud800", {}, [], ""],
    ids=["np-float64", "big-int", "neg-zero", "subnormal", "surrogate",
         "empty-dict", "empty-list", "empty-str"],
)
def test_save_keeps_values_json_holds_exactly(manager, value):
    manager.state.progress["ok"] = value
    assert manager.save(force=True) is True
    loaded = CheckpointManager(manager.target_path).load().progress["ok"]
    assert loaded == value and type(loaded) in (type(value), float)


def _manager_with_unsaveable_phase(manager):
    # Saved on disk: phase "scanning". Phase "a" holds a set, which no
    # save can write; rolling back to "a" must therefore fail.
    manager.update_phase_progress("a", x={1})
    manager.update_phase_progress("b", x=2)
    return manager


@pytest.mark.parametrize("to_phase", [None, "a"], ids=["previous", "named"])
def test_rollback_returns_false_when_save_refused(manager, to_phase):
    mgr = _manager_with_unsaveable_phase(manager)
    checkpoint = mgr.checkpoint_dir / "checkpoint.json"
    before = checkpoint.read_bytes()
    assert mgr.rollback(to_phase) is False
    assert checkpoint.read_bytes() == before
    assert CheckpointManager(mgr.target_path).load().current_phase == "scanning"
    # The in-memory state matches the disk's phases, not the rolled-back one.
    assert mgr.state.current_phase == "b"
    assert list(mgr.state.phase_progress) == ["a", "b"]


def test_rollback_saves_and_returns_true(manager):
    manager.update_phase_progress("a", x=1)
    manager.update_phase_progress("b", x=2)
    assert manager.rollback() is True
    state = CheckpointManager(manager.target_path).load()
    assert state.current_phase == "a"
    assert state.phase_progress == {"a": {"x": 1}}
