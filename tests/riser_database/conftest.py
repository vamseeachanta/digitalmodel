"""Record every private reference file the riser_database tests read (#6726).

The in-context tests (crosswalk, stack-up registry, provenance tripwire,
citations, leak gate) read whatever private files the checkout holds. An
audit hook on ``open`` records the SHA-256 of each private file read while a
test in this directory runs, with the git revision of its checkout, so an
in-context pass can be reproduced.

Private files are those under the knowledge-base content root found at
collection time, and any ``.legal-deny-list.yaml`` outside the temporary
directory. The record goes to ``RISER_PRIVATE_READ_RECORD`` or, by default,
``reports/riser_database/private-reads.json`` (git-ignored); an xdist worker
adds its id to the file name. It is written only when a private file was read.
The terminal summary gives the file count and combined digest, never a path.
"""
from __future__ import annotations

import hashlib
import json
import os
import subprocess
import sys
import tempfile
from pathlib import Path

import pytest

DENY_LIST_NAME = ".legal-deny-list.yaml"
_REPO = Path(__file__).resolve().parents[2]
_WRITE_FLAGS = os.O_WRONLY | os.O_RDWR | os.O_CREAT | os.O_APPEND | os.O_TRUNC


def _knowledge_root() -> Path | None:
    try:
        from digitalmodel.citations.resolver import find_wiki_content_root

        root = find_wiki_content_root()
    except Exception:  # an unusable configuration is a standalone run here
        return None
    return root.resolve() if root is not None else None


def _git(root: Path, *args: str) -> str | None:
    try:
        done = subprocess.run(
            ["git", "-C", str(root), *args], capture_output=True, text=True, timeout=30
        )
    except (OSError, subprocess.SubprocessError):
        return None
    return done.stdout if done.returncode == 0 else None


class PrivateReadRecord:
    """SHA-256 of each private file opened for reading while ``active``."""

    def __init__(self, roots: list[Path]):
        self.roots = list(roots)
        self.reads: dict[str, str] = {}
        self.active = False
        self._busy = False
        self._temp = Path(tempfile.gettempdir()).resolve()

    def _root_of(self, path: Path) -> Path | None:
        for root in self.roots:
            if path.is_relative_to(root):
                return root
        if path.name == DENY_LIST_NAME and not path.is_relative_to(self._temp):
            return path.parent
        return None

    def audit(self, event: str, args: tuple) -> None:
        if event != "open" or not self.active or self._busy:
            return
        target, mode, flags = (tuple(args) + (None, None))[:3]
        if not isinstance(target, (str, bytes, os.PathLike)):
            return
        if isinstance(mode, str) and any(c in mode for c in "wax+"):
            return
        if mode is None and isinstance(flags, int) and flags & _WRITE_FLAGS:
            return
        self._busy = True
        try:
            path = Path(os.fsdecode(target)).resolve()
            if str(path) in self.reads or self._root_of(path) is None:
                return
            if path.is_file():
                self.reads[str(path)] = hashlib.sha256(path.read_bytes()).hexdigest()
        except OSError:
            return
        finally:
            self._busy = False

    def as_dict(self) -> dict:
        groups: dict[Path, list[dict]] = {}
        for name, digest in sorted(self.reads.items()):
            path = Path(name)
            root = self._root_of(path)
            if root is None:
                continue
            groups.setdefault(root, []).append(
                {"path": path.relative_to(root).as_posix(), "sha256": digest}
            )
        roots = []
        for root, files in groups.items():
            revision = _git(root, "rev-parse", "HEAD")
            status = _git(
                root, "status", "--porcelain", "--untracked-files=all", "--",
                *[f["path"] for f in files],
            )
            prefix = (_git(root, "rev-parse", "--show-prefix") or "").strip()
            changed = {line[3:] for line in (status or "").splitlines() if line}
            roots.append(
                {
                    "root": str(root),
                    "revision": revision.strip() if revision else None,
                    "uncommitted": [
                        f["path"] for f in files if prefix + f["path"] in changed
                    ],
                    "files": files,
                }
            )
        combined = hashlib.sha256(
            "".join(f"{d}  {n}\n" for n, d in sorted(self.reads.items())).encode()
        ).hexdigest()
        return {"file_count": len(self.reads), "combined_sha256": combined, "roots": roots}

    def write(self, out: Path) -> None:
        out.parent.mkdir(parents=True, exist_ok=True)
        out.write_text(json.dumps(self.as_dict(), indent=2) + "\n", encoding="utf-8")


_RECORD = PrivateReadRecord([r for r in [_knowledge_root()] if r is not None])
sys.addaudithook(_RECORD.audit)  # an audit hook cannot be removed; ``active`` gates it


@pytest.fixture(autouse=True)
def _record_private_reads():
    _RECORD.active = True
    try:
        yield
    finally:
        _RECORD.active = False


@pytest.fixture
def private_read_record() -> PrivateReadRecord:
    return _RECORD


def _record_path() -> Path:
    configured = os.environ.get("RISER_PRIVATE_READ_RECORD")
    out = Path(configured) if configured else _REPO / "reports" / "riser_database" / "private-reads.json"
    worker = os.environ.get("PYTEST_XDIST_WORKER")
    return out.with_name(f"{out.stem}-{worker}{out.suffix}") if worker else out


def pytest_sessionfinish(session):
    if _RECORD.reads:
        _RECORD.write(_record_path())


def pytest_terminal_summary(terminalreporter):
    if _RECORD.reads:
        record = _RECORD.as_dict()
        terminalreporter.write_line(
            f"riser_database private reads: {record['file_count']} files, combined "
            f"sha256 {record['combined_sha256']}, record {_record_path()}"
        )
