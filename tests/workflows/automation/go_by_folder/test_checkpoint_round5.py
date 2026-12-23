"""Checkpoint fixes from PR #5852 review, round 5."""

import hashlib
import json
import logging
import pickle
from dataclasses import asdict
from pathlib import Path

import pytest

from digitalmodel.workflows.automation.go_by_folder.checkpoint import (
    CheckpointManager,
    CheckpointState,
)


def _old_writer(target: Path, config) -> None:
    """Write checkpoint files the way the pre-#2453 code did.

    The old save used ``json.dump(asdict(state), f, indent=2, default=str)``
    beside a pickle, copied the primary to the backup and hashed the primary.
    """
    d = target / CheckpointManager.CHECKPOINT_DIR
    d.mkdir(parents=True)
    state = CheckpointState(source_path=str(target / "src"),
                            target_path=str(target), config=config)
    text = json.dumps(asdict(state), indent=2, default=str)
    (d / "checkpoint.json").write_text(text, encoding="utf-8")
    (d / "checkpoint.backup").write_text(text, encoding="utf-8")
    digest = hashlib.sha256((d / "checkpoint.json").read_bytes()).hexdigest()
    (d / "checkpoint.sha256").write_text(digest)
    (d / "state.pkl").write_bytes(pickle.dumps({"exclude": set()}))


# Point 1: JSON from the old writer is ambiguous ({"exclude": set()} and
# {"exclude": "set()"} give the same text), so it is not resumed.
@pytest.mark.parametrize("corrupt_primary", [False, True])
def test_legacy_checkpoint_is_not_resumed(tmp_path, caplog, corrupt_primary):
    _old_writer(tmp_path, {"exclude": set(), "pair": (1, 2), "counts": {7: "x"}})
    if corrupt_primary:  # fails the checksum, so the backup is tried
        (tmp_path / ".go_by_checkpoint" / "checkpoint.json").write_text("{}")

    with caplog.at_level(logging.WARNING):
        state = CheckpointManager(tmp_path).load()

    assert state is None
    assert "earlier version" in caplog.text
    assert "Ignoring legacy pickle state" in caplog.text


def test_fresh_start_after_legacy_checkpoint_resumes(tmp_path):
    _old_writer(tmp_path, {"exclude": "set()"})
    m = CheckpointManager(tmp_path)
    assert m.load() is None
    m.initialize(tmp_path / "src", {"exclude": []})
    assert m.save(force=True)

    state = CheckpointManager(tmp_path).load()
    assert state is not None and state.config == {"exclude": []}


# Point 2: a value that fails while encoding must not touch either file.
@pytest.mark.parametrize("backup", [True, False])
def test_failed_completion_retries_keep_checkpoint(tmp_path, backup):
    m = CheckpointManager(tmp_path, enable_backup=backup)
    m.initialize(tmp_path / "src", {})
    m.update_phase_progress("copy", files=2)
    assert m.save(force=True)
    d = m.checkpoint_dir
    before = {p.name: p.read_bytes() for p in d.iterdir()}

    # 10**4300 has 4,301 digits, one over Python's default int-to-str limit.
    m.update_progress(n=10**4300)
    for _ in range(2):
        assert m.mark_complete() is False
        assert m.state.current_phase == "copy"
        assert {p.name: p.read_bytes() for p in d.iterdir()} == before
        fresh = CheckpointManager(tmp_path, enable_backup=backup).load()
        assert fresh is not None and fresh.current_phase == "copy"

    primary = (d / "checkpoint.json").read_bytes()
    assert (d / "checkpoint.sha256").read_text() == hashlib.sha256(primary).hexdigest()


@pytest.mark.parametrize("value", [float("nan"), float("inf"), -float("inf")])
def test_nonfinite_float_is_refused_and_files_kept(tmp_path, value):
    m = CheckpointManager(tmp_path)
    m.initialize(tmp_path / "src", {})
    assert m.save(force=True)
    before = {p.name: p.read_bytes() for p in m.checkpoint_dir.iterdir()}

    m.state.config = {"x": value}
    assert m.save(force=True) is False
    assert {p.name: p.read_bytes() for p in m.checkpoint_dir.iterdir()} == before


def test_damaged_primary_is_not_rotated_over_good_backup(tmp_path):
    m = CheckpointManager(tmp_path)
    m.initialize(tmp_path / "src", {})
    m.update_phase_progress("copy", files=2)
    assert m.save(force=True)
    assert m.save(force=True)  # backup now holds the "copy" generation
    backup = m.checkpoint_dir / "checkpoint.backup"
    good = backup.read_bytes()

    (m.checkpoint_dir / "checkpoint.json").write_text('{"cut": ')  # fails checksum
    m.update_phase_progress("scan")
    assert m.save(force=True)

    assert backup.read_bytes() == good
    assert CheckpointManager(tmp_path).load().current_phase == "scan"
