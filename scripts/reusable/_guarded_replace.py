"""Publish a file without overwriting a save between comparison and installation."""

import os
import tempfile
from pathlib import Path


class Conflict(ValueError):
    """The destination changed during publication or rollback."""


class LateSave(Conflict):
    """The replacement was installed before the displaced file changed."""


def guarded_replace(path, expected, data, operation="publication"):
    """Claim the old file by rename, then link without clobbering a new arrival.

    path is an existing regular file (expected holds its bytes) or a vacant
    name (expected is None); data is the replacement bytes. Return the kept
    displaced file in a .recovery-* directory beside path, or None for a new
    file. The displaced file is never deleted, after success or after a
    conflict restored it, because a save through an editor's open handle or a
    second save over the restored name could otherwise be lost.
    """
    message = f"{path.name} changed during {operation}; kept it"
    with tempfile.TemporaryDirectory(dir=path.parent) as directory:
        staged = Path(directory) / path.name
        staged.write_bytes(data)
        if expected is None:
            try:
                os.link(staged, path)
            except FileExistsError as exc:
                raise Conflict(f"{path} appeared during publication") from exc
            return

        if path.is_symlink() or not path.is_file() or path.read_bytes() != expected:
            raise Conflict(message)
        staged.chmod(path.stat().st_mode)
        # Fail before moving the destination on filesystems without hard links.
        os.link(staged, Path(directory) / (path.name + ".probe"))
        # Keep the displaced file outside automatic cleanup if another save
        # takes the vacant name. Neither installation nor recovery replaces it.
        recovery = Path(tempfile.mkdtemp(prefix=".recovery-", dir=path.parent))
        old = recovery / path.name
        try:
            path.replace(old)
            try:
                if old.is_symlink() or not old.is_file() or old.read_bytes() != expected:
                    raise Conflict(message)
                os.link(staged, path)
            except BaseException as exc:
                try:
                    os.link(old, path, follow_symlinks=False)
                except OSError:
                    raise Conflict(f"{message}. Previous file retained at {old}") from exc
                # Keep the recovery name too: another save can replace the
                # restored name at once, and the recovery name would then be
                # the only copy of the restored file.
                if isinstance(exc, Conflict):
                    raise Conflict(f"{message}. Copy retained at {old}") from exc
                raise
            if old.read_bytes() != expected:
                raise LateSave(f"Late save retained at {old}")
            # Keep the displaced file. A writer that still holds it open can
            # save at any later moment, and deleting the only name would lose
            # that save. Remove the directory after closing editors.
            return old
        finally:
            if not old.exists() and not old.is_symlink():
                recovery.rmdir()
