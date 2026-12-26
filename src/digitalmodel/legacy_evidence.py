"""Read cited regular files across the 2026-11-23 digitalmodel history reset."""

from __future__ import annotations

import hashlib
import json
import os
import re
import subprocess
from collections.abc import Callable
from functools import lru_cache
from pathlib import Path, PurePosixPath

RESET_ROOT = "5d3f3c9f9380c369a9117f34d1a2ce7082976463"
MANIFEST = Path("atlases/legacy-evidence/manifest.json")
MANIFEST_SHA256 = "3820fc159d4850939534c507aaebb896d6ddef92de1a882fa8c82d4fcd1488c7"


def git_output(repo_args: list[str], *args: str) -> bytes:
    """Read local, unreplaced objects even when called from a Git hook."""
    env = {k: v for k, v in os.environ.items() if not k.startswith("GIT_")}
    env.update(GIT_NO_REPLACE_OBJECTS="1", GIT_ALLOW_PROTOCOL="", GIT_NO_LAZY_FETCH="1")
    return subprocess.check_output(
        ["git", *repo_args, "--literal-pathspecs", *args], env=env, stderr=subprocess.PIPE,
    )


@lru_cache(maxsize=1)
def _parse_manifest(raw: bytes) -> dict:
    if hashlib.sha256(raw).hexdigest() != MANIFEST_SHA256:
        raise ValueError("Frozen legacy manifest digest mismatch")
    return json.loads(raw)


def evidence_path(root: Path, relative: Path) -> Path:
    """Keep reads and migration writes inside the evidence directory."""
    if not relative.is_relative_to(MANIFEST.parent):
        raise ValueError(f"Unexpected legacy evidence path: {relative}")
    path = root.resolve() / relative
    if path.resolve() != path:
        raise ValueError(f"Redirected legacy evidence: {relative}")
    return path


def _manifest(root: Path) -> dict:
    try:
        raw = evidence_path(root, MANIFEST).read_bytes()
    except FileNotFoundError:
        return {}
    except (OSError, RuntimeError) as error:
        raise ValueError("Unavailable frozen legacy manifest") from error
    return _parse_manifest(raw)


def legacy_files(root: Path, revision: str, *, require_main: bool = False) -> dict:
    """The path allowlist for an exact old SHA or a recorded abbreviation."""
    manifest = _manifest(root)
    full = manifest.get("aliases", {}).get(revision, revision)
    files = manifest.get("files", {}).get(full, {})
    if require_main:
        return {path: entry for path, entry in files.items() if entry["rule"] == "main-ancestry"}
    return files


def publication_digest(record: dict) -> str:
    return hashlib.sha256(json.dumps(record, sort_keys=True).encode()).hexdigest()


def publication_revision(root: Path, record: dict) -> str | None:
    # A later publication can reuse the same path. Only the original record
    # can substitute its frozen search result for a search of current history.
    entry = _manifest(root).get("publications", {}).get(record["manifest"])
    if entry and entry["record_sha256"] == publication_digest(record):
        return entry["revision"]
    return None


def _tree_blob(repo_args: list[str], revision: str, path: str) -> bytes:
    entry = git_output(repo_args, "ls-tree", "-z", revision, "--", path)
    meta, _, name = entry.rstrip(b"\0").partition(b"\t")
    if name != path.encode() or not meta.startswith((b"100644 blob ", b"100755 blob ")):
        raise ValueError(f"Missing regular file at {revision}:{path}")
    return git_output(repo_args, "cat-file", "blob", meta.split()[2].decode())


def read_legacy(root: Path, revision: str, path: str, *, require_main: bool = False,
                allow_redacted: bool = False,
                read_blob: Callable[[str], bytes] | None = None) -> bytes:
    """Verify both content identities before returning frozen evidence bytes.

    ``read_blob`` returns the bytes of a Git blob, or raises OSError. The default
    starts one Git process per blob.
    """
    entry = legacy_files(root, revision, require_main=require_main).get(path)
    if not entry:
        raise ValueError(f"No frozen evidence for {revision}:{path}")
    if entry["storage"] == "redacted-blob" and not allow_redacted:
        raise ValueError(f"Only a redacted publication is available for {revision}:{path}")
    try:
        if entry["storage"] == "same-as-root":
            # The frozen revision/path record identifies the reset tree's blob.
            # HEAD may now contain a different file or no longer have this path.
            if entry["mode"] not in ("100644", "100755"):
                raise ValueError(f"Missing regular file at {revision}:{path}")
            data = (read_blob(entry["blob"]) if read_blob
                    else git_output(["-C", str(root)], "cat-file", "blob", entry["blob"]))
        else:
            blob = MANIFEST.parent / "blobs" / entry["sha256"]
            data = evidence_path(root, blob).read_bytes()
    except (OSError, RuntimeError, subprocess.CalledProcessError) as error:
        raise ValueError(f"Unavailable legacy evidence for {revision}:{path}") from error
    git_blob = hashlib.sha1(  # Git object id, not a security digest
        f"blob {len(data)}\0".encode() + data, usedforsecurity=False).hexdigest()
    if git_blob != entry["blob"] or hashlib.sha256(data).hexdigest() != entry["sha256"]:
        raise ValueError(f"Legacy evidence digest mismatch for {revision}:{path}")
    return data


def read_evidence(root: Path, revision: str, path: str, *, allow_redacted: bool = False) -> bytes:
    """Read a frozen claim or require main ancestry. Redacted publications require opt-in."""
    if (not re.fullmatch(r"[0-9a-f]{4,40}", revision) or not path
            or PurePosixPath(path).is_absolute() or "\\" in path
            or ".." in PurePosixPath(path).parts or PurePosixPath(path).as_posix() != path):
        raise ValueError("Invalid evidence revision or path")
    repo = ["-C", str(root)]
    try:
        objects = git_output(repo, "rev-parse", f"--disambiguate={revision}").splitlines()
        if len(objects) > 1:
            raise ValueError(f"Ambiguous evidence revision: {revision}")
        # A fetched side branch can contain an archived commit even though
        # its ancestry proof belongs to pre-reset main.
        if not objects or path in legacy_files(root, revision):
            return read_legacy(root, revision, path, allow_redacted=allow_redacted)
        revision = objects[0].decode()
        if git_output(repo, "cat-file", "-t", revision).strip() != b"commit":
            raise ValueError(f"Non-commit evidence revision: {revision}")
        try:
            main = git_output(repo, "rev-parse", "--verify", "refs/remotes/origin/main")
        except subprocess.CalledProcessError:
            main = git_output(repo, "rev-parse", "--verify", "refs/heads/main")
        git_output(repo, "merge-base", "--is-ancestor", revision, main.decode().strip())
        return _tree_blob(repo, revision, path)
    except (OSError, subprocess.CalledProcessError) as error:
        raise ValueError(f"Unavailable evidence on main for {revision}:{path}") from error
