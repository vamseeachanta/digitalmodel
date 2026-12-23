"""JSON checkpoints never merge or retype keys silently (PR #5852 review)."""

import hashlib
import json

from digitalmodel.workflows.automation.go_by_folder.checkpoint import (
    CheckpointManager,
)


def _good_checkpoint(manager):
    manager.initialize(manager.target_path / "src", {"a": 1})
    manager.update_progress(phase="scan")
    assert manager.save(force=True)


def _write_with_checksum(manager, name, text):
    path = manager.checkpoint_dir / name
    path.write_text(text, encoding="utf-8")
    if name == "checkpoint.json":
        digest = hashlib.sha256(path.read_bytes()).hexdigest()
        (manager.checkpoint_dir / "checkpoint.sha256").write_text(digest)


def _duplicate_config_json(manager):
    """Checkpoint text whose config repeats the name "1" (lossy on load)."""
    data = {"checkpoint_format": 2, **manager.state.to_dict()}
    data["config"] = "@CONFIG@"
    body = json.dumps(data, indent=2)
    body = body.replace('"@CONFIG@"', '{"1": "first", "1": "second"}')
    assert body.count('"1":') == 2
    return body


def test_save_refuses_keys_that_collide_and_keeps_files(tmp_path):
    manager = CheckpointManager(tmp_path, enable_backup=True)
    _good_checkpoint(manager)
    assert manager.save(force=True)  # backup now exists too
    primary = (manager.checkpoint_dir / "checkpoint.json").read_bytes()
    backup = (manager.checkpoint_dir / "checkpoint.backup").read_bytes()

    manager.state.config = {1: "first", "1": "second"}
    assert manager.save(force=True) is False

    assert (manager.checkpoint_dir / "checkpoint.json").read_bytes() == primary
    assert (manager.checkpoint_dir / "checkpoint.backup").read_bytes() == backup


def test_save_refuses_nested_non_string_key(tmp_path):
    manager = CheckpointManager(tmp_path)
    _good_checkpoint(manager)
    manager.state.phase_progress = {"scan": {"counts": {7: "files"}}}
    assert manager.save(force=True) is False


def test_primary_with_repeated_names_is_refused(tmp_path):
    manager = CheckpointManager(tmp_path, enable_backup=False)
    _good_checkpoint(manager)
    _write_with_checksum(manager, "checkpoint.json", _duplicate_config_json(manager))

    assert CheckpointManager(tmp_path, enable_backup=False).load() is None


def test_primary_with_repeated_names_falls_back_to_backup(tmp_path):
    manager = CheckpointManager(tmp_path, enable_backup=True)
    _good_checkpoint(manager)
    assert manager.save(force=True)  # backup holds a clean copy
    _write_with_checksum(manager, "checkpoint.json", _duplicate_config_json(manager))

    state = CheckpointManager(tmp_path, enable_backup=True).load()
    assert state is not None
    assert state.config == {"a": 1}


def test_backup_with_repeated_names_is_refused(tmp_path):
    manager = CheckpointManager(tmp_path, enable_backup=True)
    _good_checkpoint(manager)
    _write_with_checksum(manager, "checkpoint.backup", _duplicate_config_json(manager))
    (manager.checkpoint_dir / "checkpoint.json").write_text("{}")  # bad checksum

    assert CheckpointManager(tmp_path, enable_backup=True).load() is None
