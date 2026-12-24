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
    [{1, 2}, float("nan"), float("inf"), np.int32(3), 1 + 2j, b"x"],
    ids=["set", "nan", "inf", "int32", "complex", "bytes"],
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
