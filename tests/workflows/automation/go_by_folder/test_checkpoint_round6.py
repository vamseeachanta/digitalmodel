"""Checkpoint fixes from PR #5852 review, round 6: staged, all-or-nothing saves."""

import os
from pathlib import Path
from unittest.mock import patch

import pytest

from digitalmodel.workflows.automation.go_by_folder.checkpoint import (
    CheckpointManager,
)


def _saved(target: Path, backup: bool = True) -> CheckpointManager:
    """Two saved generations: backup holds "scan", primary holds "copy"."""
    m = CheckpointManager(target, enable_backup=backup)
    m.initialize(target / "src", {"remove_checkpoint_on_success": False})
    for phase in ("scan", "copy"):
        m.update_phase_progress(phase, files=1)
        assert m.save(force=True)
    return m


def _files(d: Path) -> dict:
    return {f.name: f.read_bytes() for f in d.iterdir()}


def _fail_replace_onto(name: str):
    """Patch os.replace to fail only when its target is ``name``."""
    real = os.replace

    def replace(src, dst, *a, **k):
        if Path(dst).name == name:
            raise PermissionError(f"busy: {name}")
        return real(src, dst, *a, **k)

    return patch.object(os, "replace", side_effect=replace)


# Point 1, reviewer's case: a primary the reader refuses (no checksum, no
# format marker) must not be rotated over the good backup, and a failed
# replace must leave every file as it was.
def test_refused_primary_not_rotated_and_failed_replace_keeps_files(tmp_path):
    d = _saved(tmp_path).checkpoint_dir
    (d / "checkpoint.json").write_text("{}")
    (d / "checkpoint.sha256").unlink()
    m = CheckpointManager(tmp_path)
    assert m.load().current_phase == "scan"
    before = _files(d)

    with patch.object(os, "replace", side_effect=PermissionError("busy")):
        assert m.mark_complete() is False

    fresh = CheckpointManager(tmp_path).load()
    assert fresh is not None and fresh.current_phase == "scan"
    assert _files(d) == before


# Point 1, undamaged variant: the backup keeps "scan" when the save fails.
def test_failed_replace_keeps_backup_generation(tmp_path):
    m = _saved(tmp_path)
    before = _files(m.checkpoint_dir)

    with patch.object(os, "replace", side_effect=PermissionError("busy")):
        assert m.mark_complete() is False

    assert _files(m.checkpoint_dir) == before
    assert CheckpointManager(tmp_path).load().current_phase == "copy"


# Point 1: a primary without its checksum is not a valid generation, so a
# successful save does not copy it over the backup either.
def test_primary_without_checksum_is_not_rotated(tmp_path):
    m = _saved(tmp_path)
    d = m.checkpoint_dir
    good_backup = (d / "checkpoint.backup").read_bytes()
    (d / "checkpoint.sha256").unlink()

    assert m.save(force=True)

    assert (d / "checkpoint.backup").read_bytes() == good_backup


# Point 2, reviewer's case: the checksum write fails.
@pytest.mark.parametrize("backup", [True, False])
def test_checksum_write_failure_fails_completion(tmp_path, backup):
    m = _saved(tmp_path, backup)
    before = _files(m.checkpoint_dir)

    with patch.object(Path, "write_text", side_effect=PermissionError("checksum")):
        ok = m.mark_complete()

    fresh = CheckpointManager(tmp_path, enable_backup=backup).load()
    assert (ok, m.state.current_phase, getattr(fresh, "current_phase", None)) == (
        False, "copy", "copy")
    assert _files(m.checkpoint_dir) == before


# Point 2: a failure after an earlier file was already replaced rolls the
# replaced files back, so the prior generation stays consistent.
@pytest.mark.parametrize("backup", [True, False])
@pytest.mark.parametrize("name", ["checkpoint.json", "checkpoint.sha256"])
def test_late_commit_failure_restores_prior_generation(tmp_path, backup, name):
    m = _saved(tmp_path, backup)
    before = _files(m.checkpoint_dir)

    with _fail_replace_onto(name):
        assert m.mark_complete() is False

    assert m.state.current_phase == "copy"
    assert _files(m.checkpoint_dir) == before
    fresh = CheckpointManager(tmp_path, enable_backup=backup).load()
    assert fresh is not None and fresh.current_phase == "copy"
