"""Checkpoint state is JSON only; planted pickle files are never loaded (#2453)."""

import json
import logging
import pickle
from pathlib import Path

from digitalmodel.workflows.automation.go_by_folder.checkpoint import (
    CheckpointManager,
)


class _Exploding:
    """Unpickling this object records that pickle.load ran."""

    def __reduce__(self):
        return (Path.touch, (Path(_Exploding.marker),))


def _plant(path: Path, marker: Path) -> None:
    _Exploding.marker = str(marker)
    path.write_bytes(pickle.dumps(_Exploding()))


def test_save_writes_no_pickle(tmp_path):
    manager = CheckpointManager(tmp_path, enable_backup=True)
    manager.initialize(tmp_path / "src", {"a": 1})
    manager.save(force=True)
    manager.save(force=True)  # second write also creates the backup

    names = {p.name for p in manager.checkpoint_dir.iterdir()}
    assert "checkpoint.json" in names and "checkpoint.backup" in names
    assert not names & {"state.pkl", "state.backup"}


def test_load_ignores_planted_state_pickle(tmp_path, caplog):
    manager = CheckpointManager(tmp_path)
    manager.initialize(tmp_path / "src", {"a": 1})
    manager.update_progress(phase="scan", processed_file="x.txt")
    manager.save(force=True)

    marker = tmp_path / "pickle_ran"
    _plant(manager.checkpoint_dir / "state.pkl", marker)

    with caplog.at_level(logging.WARNING):
        state = CheckpointManager(tmp_path).load()

    assert not marker.exists()
    assert state.current_phase == "scan"
    assert state.processed_files == ["x.txt"]
    assert "Ignoring legacy pickle state" in caplog.text


def test_backup_load_ignores_planted_pickle(tmp_path):
    manager = CheckpointManager(tmp_path, enable_backup=True)
    manager.initialize(tmp_path / "src", {"a": 1})
    manager.save(force=True)
    manager.update_progress(phase="scan")
    manager.save(force=True)  # backup holds the initialization checkpoint

    marker = tmp_path / "pickle_ran"
    _plant(manager.checkpoint_dir / "state.backup", marker)
    # A corrupt primary checkpoint fails the checksum and routes to backup.
    (manager.checkpoint_dir / "checkpoint.json").write_text(json.dumps({}))

    state = CheckpointManager(tmp_path, enable_backup=True).load()

    assert not marker.exists()
    assert state is not None
    assert state.current_phase == "initialization"

