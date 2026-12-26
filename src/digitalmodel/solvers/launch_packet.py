"""Approved launch packet: bind a solver launch to its staged inputs, runtime and argv (C1, #7049).

Call :func:`record_launch_packet` when the run is approved and keep ``to_dict()``.
Call :func:`verify_launch_packet` just before the launch; it raises
:class:`LaunchPacketMismatch` when an input digest, the resolved executable, its
digest or the argv differs. A file changed after the check and before the solver
opens it is not detected; recheck the input digests after the run for that.
This module launches nothing.
"""

from __future__ import annotations

import hashlib
import os
import re
import shutil
from collections.abc import Mapping, Sequence
from dataclasses import dataclass
from pathlib import Path

_HEX64 = re.compile(r"[0-9a-f]{64}")


class LaunchPacketMismatch(RuntimeError):
    """The launch about to run is not the approved one."""


def _text(name: str, value: object) -> str:
    if not isinstance(value, str):
        raise TypeError(f"{name} must be a str, got {value!r}")
    if not value or "\x00" in value:
        raise ValueError(f"{name} must be non-empty text without NUL, got {value!r}")
    return value


def _digest(name: str, value: object) -> str:
    if not isinstance(value, str) or not _HEX64.fullmatch(value):
        raise ValueError(f"{name} must be a lowercase SHA-256 hex digest, got {value!r}")
    return value


def _file(name: str, value: object, cwd: Path) -> Path:
    if not isinstance(value, (str, os.PathLike)) or isinstance(value, bytes):
        raise TypeError(f"{name} must be a path, got {value!r}")
    path = Path(value)
    _text(name, str(path))
    path = (cwd / path).resolve()
    if not path.is_file():
        raise ValueError(f"{name} must be an existing regular file, got {path}")
    return path


def sha256_file(path: Path) -> str:
    """Return the SHA-256 hex digest of a file's bytes."""
    h = hashlib.sha256()
    with Path(path).open("rb") as handle:
        for block in iter(lambda: handle.read(1 << 20), b""):
            h.update(block)
    return h.hexdigest()


@dataclass(frozen=True)
class LaunchPacket:
    """Input label to SHA-256, resolved executable path and SHA-256, and the exact argv."""

    inputs: Mapping[str, str]
    executable: str
    executable_sha256: str
    argv: tuple[str, ...]

    def to_dict(self) -> dict:
        return {
            "inputs": dict(sorted(self.inputs.items())),
            "executable": self.executable,
            "executable_sha256": self.executable_sha256,
            "argv": list(self.argv),
        }

    @classmethod
    def from_dict(cls, data: Mapping) -> LaunchPacket:
        if not isinstance(data, Mapping):
            raise TypeError(f"packet must be a mapping, got {data!r}")
        inputs = data["inputs"]
        argv = data["argv"]
        if not isinstance(inputs, Mapping):
            raise TypeError(f"packet inputs must be a mapping, got {inputs!r}")
        if isinstance(argv, (str, bytes)) or not isinstance(argv, Sequence) or not argv:
            raise TypeError(f"packet argv must be a non-empty list of str, got {argv!r}")
        return cls(
            inputs={_text("input label", k): _digest(f"input {k!r}", v) for k, v in inputs.items()},
            executable=_text("executable", data["executable"]),
            executable_sha256=_digest("executable_sha256", data["executable_sha256"]),
            argv=tuple(_text(f"argv[{i}]", a) for i, a in enumerate(argv)),
        )


def record_launch_packet(
    argv: Sequence[str], inputs: Mapping[str, str | os.PathLike], *, cwd: str | os.PathLike | None = None
) -> LaunchPacket:
    """Digest the staged inputs and the executable named by ``argv[0]``.

    Accepted input: ``argv`` a non-empty list or tuple of non-empty str without NUL;
    ``argv[0]`` a path (resolved against ``cwd``) or a command found on PATH.
    ``inputs`` maps non-empty str labels to existing regular files, relative to ``cwd``.
    Anything else (None, bool, numbers, bytes, NaN, a bare string argv) raises.
    """
    base = Path.cwd() if cwd is None else Path(cwd)
    if isinstance(argv, (str, bytes)) or not isinstance(argv, Sequence) or not argv:
        raise TypeError(f"argv must be a non-empty list of str, got {argv!r}")
    args = tuple(_text(f"argv[{i}]", a) for i, a in enumerate(argv))
    if not isinstance(inputs, Mapping):
        raise TypeError(f"inputs must be a mapping of label to path, got {inputs!r}")
    if os.sep in args[0] or (os.altsep and os.altsep in args[0]):
        exe = _file("executable", args[0], base)
    else:
        found = shutil.which(args[0])
        if found is None:
            raise ValueError(f"executable {args[0]!r} is not on PATH")
        exe = _file("executable", found, base)
    digests = {
        _text("input label", label): sha256_file(_file(f"input {label!r}", path, base))
        for label, path in inputs.items()
    }
    return LaunchPacket(digests, str(exe), sha256_file(exe), args)


def verify_launch_packet(
    approved: LaunchPacket,
    argv: Sequence[str],
    inputs: Mapping[str, str | os.PathLike],
    *,
    cwd: str | os.PathLike | None = None,
) -> LaunchPacket:
    """Return the observed packet, or raise LaunchPacketMismatch naming every difference."""
    if not isinstance(approved, LaunchPacket):
        raise TypeError(f"approved must be a LaunchPacket, got {approved!r}")
    observed = record_launch_packet(argv, inputs, cwd=cwd)
    want, got = approved.to_dict(), observed.to_dict()
    diffs = [f"{key}: approved {want[key]!r}, observed {got[key]!r}" for key in want if want[key] != got[key]]
    if diffs:
        raise LaunchPacketMismatch("launch differs from the approved packet; " + "; ".join(diffs))
    return observed
