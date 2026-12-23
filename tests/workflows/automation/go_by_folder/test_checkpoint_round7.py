"""Checkpoint fixes from PR #5852 review, round 7.

Point 1: recovery never rewrites a live file in place.
Point 2: field types are checked before publishing and on every read.
Point 3: overlapping saves on one directory are refused.
"""

import hashlib
import json
import logging
import os
from contextlib import contextmanager
from pathlib import Path
from unittest.mock import Mock, patch

from digitalmodel.workflows.automation.go_by_folder.checkpoint import (
    CHECKPOINT_FORMAT,
    CheckpointManager,
)

from .test_checkpoint_round6 import _fail_replace_onto, _files, _saved


# Point 1, reviewer's test verbatim: the checksum replace fails and a
# write to the live primary would hit a full disk.
def test_restore_full(tmp_path):
    m = _saved(tmp_path, False)
    d = m.checkpoint_dir
    before = _files(d)
    real_open = open

    @contextmanager
    def opened(path, mode, *args, **kwargs):
        with real_open(path, mode, *args, **kwargs) as f:
            if Path(path) == d / "checkpoint.json" and mode == "wb":
                yield Mock(write=Mock(side_effect=OSError(28, "full")))
            else:
                yield f

    with _fail_replace_onto("checkpoint.sha256"), patch("builtins.open", opened):
        assert m.mark_complete() is False
    print((d / "checkpoint.json").stat().st_size, CheckpointManager(tmp_path, False).load())
    assert _files(d) == before


# Point 1: if putting the earlier primary back also fails, the save says so
# and the earlier bytes stay on disk beside it instead of being lost.
def test_failed_recovery_is_reported_and_keeps_prior_bytes(tmp_path, caplog):
    m = _saved(tmp_path, False)
    d = m.checkpoint_dir
    prior = (d / "checkpoint.json").read_bytes()
    real = os.replace

    def replace(src, dst, *a, **k):
        if Path(dst).name == "checkpoint.sha256" or (
                Path(dst).name == "checkpoint.json" and str(src).endswith(".prev")):
            raise PermissionError("busy")
        return real(src, dst, *a, **k)

    with patch.object(os, "replace", side_effect=replace), \
            caplog.at_level(logging.ERROR):
        assert m.mark_complete() is False

    kept = [p for p in d.iterdir() if p.name.endswith(".prev")]
    assert [p.read_bytes() for p in kept] == [prior]
    assert "recovery failed" in caplog.text and kept[0].name in caplog.text
    assert "left unchanged" not in caplog.text


# Point 2, reviewer's test verbatim.
def test_bad_count(tmp_path):
    m = _saved(tmp_path)
    d = m.checkpoint_dir
    m.state.processed_files = None
    assert m.mark_complete() is False
    print(m.state.current_phase, json.loads((d / "checkpoint.json").read_bytes())["current_phase"])
    # Reviewer's line was `load() is None` (the bad primary was published);
    # the refused save now publishes nothing, so the primary still reads "copy".
    assert CheckpointManager(tmp_path, False).load().current_phase == "copy"
    r = CheckpointManager(tmp_path)
    assert r.load().current_phase == "copy"
    assert r.save(force=True)
    (d / "checkpoint.sha256").unlink()
    state = CheckpointManager(tmp_path).load()
    print(state.current_phase, state.processed_files)
    assert state.current_phase == "copy"


def _write_valid(path: Path, **override) -> bytes:
    """Write checkpoint JSON that passes the format check, with ``override``."""
    data = {"checkpoint_format": CHECKPOINT_FORMAT, "current_phase": "bad", **override}
    raw = json.dumps(data).encode()
    path.write_bytes(raw)
    return raw


# Point 2: one field check serves the primary read, rotation and the backup read.
def test_wrong_field_type_refused_on_every_read(tmp_path):
    m = _saved(tmp_path)
    d = m.checkpoint_dir
    good_backup = (d / "checkpoint.backup").read_bytes()
    raw = _write_valid(d / "checkpoint.json", processed_files=None)
    (d / "checkpoint.sha256").write_text(hashlib.sha256(raw).hexdigest())

    assert CheckpointManager(tmp_path, False).load() is None  # primary read
    assert m.save(force=True)                                 # rotation
    assert (d / "checkpoint.backup").read_bytes() == good_backup

    _write_valid(d / "checkpoint.backup", failed_files=[1])
    (d / "checkpoint.sha256").unlink()
    assert CheckpointManager(tmp_path).load() is None          # backup read


# Point 3, reviewer's scenario: A pauses after staging, B tries to save.
# B is refused before it stages anything; A then publishes its own files.
def test_overlapping_save_is_refused(tmp_path):
    a = _saved(tmp_path, False)
    b = CheckpointManager(tmp_path, False)
    assert b.load().current_phase == "copy"
    b.update_phase_progress("retry")
    commit = CheckpointManager._commit
    seen = {}

    def during_a(staged):
        seen["staged_by_b"] = None
        names_before = {p.name for p in a.checkpoint_dir.iterdir()}
        seen["B"] = b.save(force=True)
        seen["staged_by_b"] = {p.name for p in a.checkpoint_dir.iterdir()} - names_before
        return commit(staged)

    with patch.object(a, "_commit", side_effect=during_a):
        seen["A"] = a.mark_complete()

    assert (seen["B"], seen["A"], seen["staged_by_b"]) == (False, True, set())
    assert CheckpointManager(tmp_path, False).load().current_phase == "completed"
    assert not [p for p in a.checkpoint_dir.iterdir() if p.suffix in (".tmp", ".prev")]
    # Once A has finished, B can save.
    assert b.save(force=True)


# Round 6 note: a failed fsync left a staged file behind.
def test_failed_fsync_leaves_no_staged_file(tmp_path):
    m = _saved(tmp_path)
    before = _files(m.checkpoint_dir)
    with patch.object(os, "fsync", side_effect=OSError(5, "io")):
        assert m.save(force=True) is False
    assert _files(m.checkpoint_dir) == before
