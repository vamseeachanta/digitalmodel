"""Checkpoint fixes from PR #5852 review, round 8.

Point 1: completion holds the save lock until its cleanup ends; the lock
file sits outside the folder that cleanup removes.
Point 2: a read hashes and parses one buffer of the primary.
Point 3: a failed .prev cleanup does not turn a committed save into a failure.
"""

import logging
import os
from contextlib import ExitStack
from pathlib import Path
from unittest.mock import patch

from digitalmodel.workflows.automation.go_by_folder.checkpoint import CheckpointManager

from .test_checkpoint_round6 import _saved


# Point 1, reviewer's test verbatim.
def test_cleanup_race(tmp_path):
    a = _saved(tmp_path, False)
    b = CheckpointManager(tmp_path, False)
    assert b.load().current_phase == "copy"
    b.update_phase_progress("retry")
    a.state.config.clear()
    cleanup = a.cleanup
    seen = []
    def between():
        seen.append(b.save(force=True))
        cleanup()
    with patch.object(a, "cleanup", between):
        assert a.mark_complete()
    fresh = CheckpointManager(tmp_path, False).load()
    print(seen, fresh)
    assert not seen[0] or (fresh and fresh.current_phase == "retry")


# Point 1: once completion and cleanup are done, a new run can save again.
def test_save_after_completed_cleanup(tmp_path):
    a = _saved(tmp_path, False)
    a.state.config.clear()
    assert a.mark_complete()
    assert not a.checkpoint_dir.exists()
    b = CheckpointManager(tmp_path, False)
    b.initialize(tmp_path / "src", {})
    assert b.save(force=True)
    assert b.load().current_phase == "initialization"


# Point 2, reviewer's test verbatim.
def test_reader(tmp_path):
    a = _saved(tmp_path, False)
    b = CheckpointManager(tmp_path, False)
    from concurrent.futures import ThreadPoolExecutor
    from threading import Event
    verify, replace = b._verify_checksum, os.replace
    ready, read = Event(), Event()
    def checked():
        result = verify()
        ready.set()
        assert read.wait(5)
        return result
    def busy(src, dst):
        if Path(dst).name == "checkpoint.sha256":
            read.set()
            seen.append(reader.result(5).current_phase)
            raise PermissionError("busy")
        return replace(src, dst)
    seen = []
    with ThreadPoolExecutor(1) as pool, patch.object(b, "_verify_checksum", checked):
        reader = pool.submit(b.load)
        assert ready.wait(5)
        with patch.object(os, "replace", busy):
            assert a.mark_complete() is False
    print(seen, CheckpointManager(tmp_path, False).load().current_phase)
    assert seen == ["copy"]


# Point 3, reviewer's test verbatim (a real sharing error on Windows only).
def test_prev_cleanup(tmp_path):
    m = _saved(tmp_path, False)
    replace = os.replace
    with ExitStack() as handles:
        def hold(src, dst):
            replace(src, dst)
            if dst.name == "checkpoint.sha256":
                old = next(dst.parent.glob("checkpoint.json.*.prev"))
                handles.enter_context(old.open("rb"))
        with patch.object(os, "replace", hold):
            ok = m.mark_complete()
    disk = CheckpointManager(tmp_path, False).load().current_phase
    print(ok, m.state.current_phase, disk)
    assert m.state.current_phase == disk


# Point 3 on every platform: unlink of a .prev file raises, as the reviewer
# suggested. The save still reports success and names the leftover file.
def test_prev_cleanup_error_keeps_commit(tmp_path, caplog):
    m = _saved(tmp_path, False)
    unlink = Path.unlink

    def refuse(self, *a, **k):
        if self.name.endswith(".prev"):
            raise PermissionError(32, "in use", str(self))
        return unlink(self, *a, **k)

    with patch.object(Path, "unlink", refuse), caplog.at_level(logging.WARNING):
        assert m.mark_complete() is True
    disk = CheckpointManager(tmp_path, False).load().current_phase
    assert (m.state.current_phase, disk) == ("completed", "completed")
    left = [p.name for p in m.checkpoint_dir.iterdir() if p.name.endswith(".prev")]
    assert left and all(name in caplog.text for name in left)
