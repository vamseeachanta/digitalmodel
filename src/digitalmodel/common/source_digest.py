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
