"""Line-ending-stable SHA-256 of a source file (issue #2120).

A checkout with ``core.autocrlf=true`` writes CRLF line endings, so a digest of
the raw bytes of the same committed source differs between checkouts. The
digest here replaces each CRLF pair with LF before hashing. A file that already
uses LF hashes to the same value as ``sha256(path.read_bytes())``, so digests
recorded from LF checkouts stay valid. Lone CR bytes are kept: Git does not
write them on checkout, and changing them would alter the content.
"""

from __future__ import annotations

import os
from hashlib import sha256
from pathlib import Path


def text_sha256(raw: bytes) -> str:
    """Return the hex SHA-256 of ``raw`` with CRLF pairs replaced by LF.

    For bytes already read, so the digest binds to the same bytes the caller
    uses. ``raw`` must be ``bytes``; any other type raises ``TypeError``.
    """
    if type(raw) is not bytes:
        raise TypeError(f"raw must be bytes, got {type(raw).__name__}")
    return sha256(raw.replace(b"\r\n", b"\n")).hexdigest()


def source_text_sha256(path: str | os.PathLike[str]) -> str:
    """Return the hex SHA-256 of ``path`` with CRLF pairs replaced by LF.

    ``path`` must be a ``str`` or ``os.PathLike`` naming a readable file; any
    other type (``bytes``, ``bool``, ``None``, numbers) raises ``TypeError``.
    """
    if isinstance(path, (bytes, bytearray)) or not isinstance(path, (str, os.PathLike)):
        raise TypeError(f"path must be str or os.PathLike, got {type(path).__name__}")
    return text_sha256(Path(path).read_bytes())


def read_text_artifact(path: str | os.PathLike[str], label: str) -> tuple[str, dict]:
    """Read a UTF-8 text artifact once; return its text and its digest record.

    ``path`` must be a nonempty ``str`` or ``os.PathLike`` (a ``bytes``
    ``os.DirEntry`` is decoded with ``os.fsdecode``) naming a readable
    regular file of UTF-8 text. The record holds ``path``, the byte count and
    ``text_sha256`` of the same bytes that give the text, so a result built
    from the text names the bytes it came from. The digest names an
    artifact; it does not prove which run produced it. ``label`` names the
    artifact in messages. Raises ``ValueError`` otherwise (issue #5281).
    """
    if isinstance(path, (bytes, bytearray)) or not isinstance(path, (str, os.PathLike)):
        raise ValueError(f"{label} path must be str or os.PathLike")
    path = os.fsdecode(os.fspath(path))
    if not path:
        raise ValueError(f"{label} path is empty")
    try:
        raw = Path(path).read_bytes()
        text = raw.decode("utf-8")
    except (OSError, UnicodeDecodeError) as error:
        raise ValueError(f"{label} is unreadable or not UTF-8 text") from error
    return text, {"path": path, "bytes": len(raw), "sha256": text_sha256(raw)}
