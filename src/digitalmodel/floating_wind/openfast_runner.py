"""Run OpenFAST as an external program and read its text output (#5780).

OpenFAST (https://github.com/OpenFAST/openfast, Apache-2.0) is never a
dependency of digitalmodel. This module finds an installed executable, runs
one ``.fst`` case through ``subprocess`` and reads the text ``.out`` file it
writes. The HydroDyn potential-flow input files (``.1``, ``.3``, ``.hst``)
come from ``digitalmodel.hydrodynamics.diffraction.wamit_files.write_wamit``.

Executable lookup order: the ``executable`` argument, then the
``OPENFAST_EXE`` environment variable, then ``openfast`` on PATH. Runs are too
slow for the PR gate; coupled cases belong in nightly jobs.

Output format. OpenFAST writes ``<RootName>.out`` beside the input file,
where RootName is the ``.fst`` name without its suffix: free-text header
lines, one line of channel names starting with ``Time``, one line of units in
parentheses, then one whitespace-separated row per output step.
"""

from __future__ import annotations

import math
import numbers
import os
import shutil
import subprocess
from dataclasses import dataclass
from pathlib import Path
from typing import Optional, Tuple, Union

import numpy as np

PathLike = Union[str, Path]

OPENFAST_ENV_VAR = "OPENFAST_EXE"
DEFAULT_TIMEOUT_S = 3600.0
# Largest timeout subprocess can wait for. Linux poll() takes at most INT_MAX ms
# (2_147_483_647 ms = 2_147_483.647 s); Windows Thread.join stops at
# threading.TIMEOUT_MAX = 4_294_967 s. A larger value makes subprocess.run raise
# OverflowError after it has started OpenFAST, and kill it.
MAX_TIMEOUT_S = 2_147_483
_LOG_TAIL_CHARS = 2000


class OpenFastNotFoundError(FileNotFoundError):
    """No OpenFAST executable could be found."""


class OpenFastError(RuntimeError):
    """OpenFAST failed, timed out or wrote no output file."""


@dataclass(frozen=True)
class OpenFastOutput:
    """Channels of one OpenFAST text output file."""

    channels: Tuple[str, ...]
    units: Tuple[str, ...]
    data: np.ndarray  # shape (n_steps, n_channels), float64; NaN kept as NaN

    def __getitem__(self, channel: str) -> np.ndarray:
        try:
            return self.data[:, self.channels.index(channel)]
        except ValueError:
            raise KeyError(f"channel {channel!r} not in {list(self.channels)}") from None


@dataclass(frozen=True)
class OpenFastRun:
    """Record of one completed OpenFAST run."""

    command: Tuple[str, ...]
    returncode: int
    stdout: str
    stderr: str
    out_path: Path

    def output(self) -> OpenFastOutput:
        return read_openfast_out(self.out_path)


def read_openfast_out(path: PathLike) -> OpenFastOutput:
    """Read an OpenFAST text ``.out`` file; raise ValueError on a malformed table."""
    path = Path(path)
    lines = path.read_text().splitlines()
    start = next((k for k, line in enumerate(lines) if line.split()[:1] == ["Time"]), None)
    if start is None or start + 1 >= len(lines):
        raise ValueError(f"{path}: no 'Time' channel line followed by a units line")
    channels = tuple(lines[start].split())
    tokens = lines[start + 1].split()
    units = tuple(token.strip("()") for token in tokens)
    if len(units) != len(channels):
        raise ValueError(f"{path}: {len(units)} units for {len(channels)} channels")
    if tokens[0] != "(s)" or any(not (v.startswith("(") and v.endswith(")")) for v in tokens):
        raise ValueError(f"{path}: expected a parenthesized units row starting with (s)")
    rows = []
    for number, line in enumerate((ln for ln in lines[start + 2:] if ln.strip()), start=1):
        values = line.split()
        if len(values) != len(channels):
            raise ValueError(
                f"{path}: row {number} has {len(values)} values, expected {len(channels)}"
            )
        rows.append([float(value) for value in values])
    if not rows:
        raise ValueError(f"{path}: no data rows after the units line")
    return OpenFastOutput(channels, units, np.asarray(rows, dtype=float))


def find_openfast(executable: Optional[PathLike] = None) -> Optional[Path]:
    """Return the OpenFAST executable, or None when none is installed.

    An explicit ``executable`` or ``OPENFAST_EXE`` that does not exist raises
    OpenFastNotFoundError, so a mistyped path is never replaced by PATH. The
    returned path is absolute: ``run_openfast`` runs in the case folder, and
    POSIX subprocess would resolve a relative path against that folder instead.
    """
    requested = executable if executable is not None else os.environ.get(OPENFAST_ENV_VAR)
    if requested:
        path = Path(requested)
        if not path.is_file():
            raise OpenFastNotFoundError(f"OpenFAST executable {path} does not exist")
        return path.resolve()
    found = shutil.which("openfast")
    return Path(found).resolve() if found else None


def _check_timeout(timeout_s) -> float:
    # numpy registers timedelta64 as an integer type; its unit is not checked here.
    if (
        isinstance(timeout_s, (bool, np.bool_, np.timedelta64))
        or not isinstance(timeout_s, numbers.Real)
    ):
        raise ValueError(f"timeout_s must be a real number of seconds, got {timeout_s!r}")
    try:
        value = float(timeout_s)
    except (OverflowError, TypeError):
        raise ValueError(f"timeout_s must be a real number of seconds, got {timeout_s!r}") from None
    if not math.isfinite(value) or value <= 0.0 or value > MAX_TIMEOUT_S:
        raise ValueError(
            f"timeout_s must be finite, positive and at most {MAX_TIMEOUT_S} s, got {timeout_s!r}"
        )
    return value


def _tail(text: str) -> str:
    return text[-_LOG_TAIL_CHARS:].strip()


def run_openfast(
    fst_path: PathLike,
    *,
    executable: Optional[PathLike] = None,
    timeout_s: float = DEFAULT_TIMEOUT_S,
) -> OpenFastRun:
    """Run one OpenFAST case in the input file's folder and check its output.

    Raises:
        OpenFastNotFoundError: no executable is installed or the given one is missing.
        FileNotFoundError: ``fst_path`` does not exist.
        ValueError: ``timeout_s`` is not a finite positive number of seconds
            at most ``MAX_TIMEOUT_S``.
        OpenFastError: the executable could not start, non-zero exit, timeout
            or no ``.out`` file written.
    """
    exe = find_openfast(executable)
    if exe is None:
        raise OpenFastNotFoundError(
            f"OpenFAST not found: pass executable=, set {OPENFAST_ENV_VAR} or put openfast on PATH"
        )
    timeout = _check_timeout(timeout_s)
    fst = Path(fst_path).resolve()
    if not fst.is_file():
        raise FileNotFoundError(f"OpenFAST input file {fst} does not exist")
    command = (str(exe), fst.name)
    out_path = fst.with_suffix(".out")
    before = out_path.stat().st_mtime_ns if out_path.is_file() else None
    try:
        done = subprocess.run(
            command, cwd=fst.parent, capture_output=True, text=True, timeout=timeout, check=False
        )
    except subprocess.TimeoutExpired as error:
        raise OpenFastError(f"OpenFAST timed out after {timeout:g} s on {fst}") from error
    except OSError as error:
        raise OpenFastError(f"OpenFAST could not start {exe}: {error}") from error
    if done.returncode != 0:
        raise OpenFastError(
            f"OpenFAST exit {done.returncode} on {fst}:\n{_tail(done.stdout + done.stderr)}"
        )
    if not out_path.is_file() or out_path.stat().st_mtime_ns == before:
        raise OpenFastError(f"OpenFAST wrote no output file {out_path}:\n{_tail(done.stdout)}")
    return OpenFastRun(command, done.returncode, done.stdout, done.stderr, out_path)
