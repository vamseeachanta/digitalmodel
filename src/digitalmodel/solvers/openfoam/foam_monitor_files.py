# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Read OpenFOAM solver logs and function-object ``.dat`` files, without a solver.

Two file kinds are read, both as documented text formats:

* A solver log (``log.<solver>``). Each time step opens with ``Time = <t>``.
  Linear-solver lines read ``<solver>:  Solving for <field>, Initial residual
  = <r0>, Final residual = <r>, No Iterations <n>``. Multi-region solvers
  (``chtMultiRegionFoam``) put ``Solving for fluid region <name>`` or
  ``Solving for solid region <name>`` before each region's lines; the field
  key is then ``<region>/<field>``. The first initial residual of a field in a
  time step is kept (later correctors repeat the field). Banner lines
  ``Version:`` and ``Build`` give the solver identity.
* A function-object table, ``postProcessing/<name>[/<region>]/<startTime>/<file>.dat``.
  Lines starting with ``#`` are comments; the last comment line before data
  names the columns (``# Time  patch  min  max  Q  q``). Columns are
  whitespace-separated, and a vector value is one bracketed token ``(x y z)``.
  A restarted run writes a new ``<startTime>`` directory; rows from a later
  directory replace earlier rows at or after its first time.

Nothing here judges convergence. A value that cannot be read as a number
stays ``nan`` so that the caller can refuse to judge it; it is never dropped.
"""

from __future__ import annotations

from dataclasses import dataclass, field
import math
from pathlib import Path
import re

__all__ = [
    "FoamLog",
    "MonitorFileError",
    "read_dat_series",
    "read_dat_table",
    "read_log",
]

_TIME = re.compile(r"^Time = (\S+)\s*$")
_REGION = re.compile(r"^Solving for (?:fluid|solid) region (\S+)\s*$")
_SOLVE = re.compile(
    r"^\S+:\s+Solving for (\w+), Initial residual = (\S+?),"
    r" Final residual = (\S+?), No Iterations (\d+)"
)
_VERSION = re.compile(r"Version:\s*(\S+)")
_BUILD = re.compile(r"^Build\s*:\s*(.+?)\s*$")
_FATAL = ("FOAM FATAL ERROR", "FOAM FATAL IO ERROR", "Floating point exception")
_TOKEN = re.compile(r"\([^)]*\)|\S+")


class MonitorFileError(ValueError):
    """A monitor file is missing, unreadable or ambiguous."""


def _number(text: str) -> float:
    """Parse a number; anything unreadable becomes ``nan`` (kept, not dropped)."""
    try:
        return float(text)
    except ValueError:
        return math.nan


@dataclass
class FoamLog:
    """What a solver log says, per time step."""

    times: list[float] = field(default_factory=list)
    residuals: dict[str, list[tuple[float, float]]] = field(default_factory=dict)
    version: str | None = None
    build: str | None = None
    fatal: list[str] = field(default_factory=list)
    ended: bool = False


def _banner(line: str, log: FoamLog) -> None:
    if log.version is None and (m := _VERSION.search(line)):
        log.version = m.group(1).strip("|").strip()
    if log.build is None and (m := _BUILD.match(line)):
        log.build = m.group(1)


def read_log(path: Path) -> FoamLog:
    """Parse a solver log; raises :class:`MonitorFileError` if it is absent."""
    path = Path(path)
    if not path.is_file():
        raise MonitorFileError(f"log not found: {path.name}")
    log, time, region, seen = FoamLog(), None, None, set()
    for raw in path.read_text(errors="replace").splitlines():
        line = raw.strip()
        if m := _TIME.match(line):
            time, region, seen = _number(m.group(1)), None, set()
            log.times.append(time)
        elif m := _REGION.match(line):
            region = m.group(1)
        elif time is not None and (m := _SOLVE.match(line)):
            key = f"{region}/{m.group(1)}" if region else m.group(1)
            if key not in seen:
                seen.add(key)
                log.residuals.setdefault(key, []).append((time, _number(m.group(2))))
        elif any(tag in line for tag in _FATAL):
            log.fatal.append(line[:120])
        elif line == "End":
            log.ended = True
        else:
            _banner(line, log)
    return log


def _table_rows(text: str) -> tuple[list[str], list[list[str]]]:
    header: list[str] = []
    rows: list[list[str]] = []
    for raw in text.splitlines():
        line = raw.strip()
        if not line:
            continue
        if line.startswith("#"):
            if not rows:
                header = _TOKEN.findall(line.lstrip("#"))
            continue
        rows.append(_TOKEN.findall(line))
    return header, rows


def read_dat_table(path: Path) -> list[dict[str, str]]:
    """Read one ``.dat`` file into rows keyed by the header's column names."""
    path = Path(path)
    if not path.is_file():
        raise MonitorFileError(f"function-object file not found: {path.name}")
    header, rows = _table_rows(path.read_text(errors="replace"))
    if not header or header[0] != "Time":
        raise MonitorFileError(f"{path.name}: no '# Time ...' header line")
    out = []
    for i, row in enumerate(rows):
        if len(row) != len(header):
            raise MonitorFileError(
                f"{path.name}: row {i + 1} has {len(row)} columns, header has {len(header)}"
            )
        out.append(dict(zip(header, row)))
    return out


def _start_dirs(fo_dir: Path) -> list[Path]:
    dirs = [d for d in fo_dir.iterdir() if d.is_dir() and math.isfinite(_number(d.name))]
    return sorted(dirs, key=lambda d: _number(d.name))


def read_dat_series(
    fo_dir: Path, file_name: str, column: str, where: dict[str, str] | None = None
) -> list[tuple[float, float]]:
    """Return ``(time, value)`` for one column across restart directories.

    ``fo_dir`` is the function-object directory holding ``<startTime>``
    subdirectories. ``where`` keeps rows whose named columns equal the given
    text (for example ``{"patch": "heater"}`` in ``wallHeatFlux.dat``). Two
    rows left at one time are ambiguous and refused.
    """
    fo_dir = Path(fo_dir)
    if not fo_dir.is_dir():
        raise MonitorFileError(f"function-object directory not found: {fo_dir.name}")
    series: list[tuple[float, float]] = []
    for start in _start_dirs(fo_dir):
        rows = [r for r in read_dat_table(start / file_name)
                if all(r.get(k) == v for k, v in (where or {}).items())]
        if rows and column not in rows[0]:
            raise MonitorFileError(f"{file_name}: no column '{column}'")
        new = [(_number(r["Time"]), _number(r[column])) for r in rows]
        if new:
            series = [s for s in series if s[0] < new[0][0]] + new
    times = [t for t, _ in series]
    if len(set(times)) != len(times):
        raise MonitorFileError(f"{file_name}: more than one row per time; add a 'where' filter")
    return series
