"""Read time, total drag and total lift from an OpenFOAM cylinder case.

The column layout of a ``forceCoeffs`` history differs between OpenFOAM
releases and function-object settings, so this reader never infers it from
comment lines. The caller states it as an explicit column map (issue #4350):

* a list naming every column, for example ``["time", "cm", "cd", "cl"]``,
  where only ``time``, ``cd`` and ``cl`` are used and every other name is a
  placeholder for a column that is read and ignored; or
* a mapping of role to zero-based column index, for example
  ``{"time": 0, "cd": 1, "cl": 4}``.

When the caller passes no map, the reader looks for ``force_columns.json`` in
the case directory, holding either form. With neither, it raises and lists the
file's comment lines so the user can write the map from the solver's own
header. Comment lines are displayed only; they never select a column.
"""
import json
from pathlib import Path

import numpy as np

COLUMN_CONFIG = "force_columns.json"
ROLES = ("time", "cd", "cl")


def find_history(case):
    """Return the first forceCoeffs history file under ``case/postProcessing``."""
    case = Path(case)
    paths = sorted(case.glob("postProcessing/forceCoeffs/*/coefficient*.dat"))
    if not paths:
        paths = sorted(case.glob("postProcessing/forceCoeffs/*/forceCoeffs*.dat"))
    if not paths:
        raise FileNotFoundError(f"no forceCoeffs history under {case / 'postProcessing'}")
    return paths[0]


def parse_columns(text):
    """Parse a command-line column map.

    ``"time,cm,cd,cl"`` names every column; ``"time=0,cd=1,cl=4"`` gives
    role indices. Mixing the two forms is rejected.
    """
    items = [item.strip() for item in text.split(",")]
    if any(not item for item in items):
        raise ValueError(f"column map {text!r} has an empty entry")
    keyed = ["=" in item for item in items]
    if all(keyed):
        mapping = {}
        for item in items:
            role, index = (part.strip() for part in item.split("=", 1))
            if role in mapping:
                raise ValueError(f"column map {text!r} repeats {role!r}")
            try:
                mapping[role] = int(index)
            except ValueError:
                raise ValueError(f"column index for {role!r} must be an integer, not {index!r}") from None
        return mapping
    if any(keyed):
        raise ValueError(f"column map {text!r} mixes names and role=index entries")
    return items


def _load_config(case):
    path = Path(case) / COLUMN_CONFIG
    if not path.is_file():
        return None
    columns = json.loads(path.read_text(encoding="utf-8"))
    if isinstance(columns, dict) and "columns" in columns:
        columns = columns["columns"]
    return columns


def resolve_columns(columns, width):
    """Return ``{"time": i, "cd": j, "cl": k}`` for a row ``width`` columns wide."""
    if isinstance(columns, str):
        columns = parse_columns(columns)
    if isinstance(columns, dict):
        unknown = sorted(set(columns) - set(ROLES))
        missing = [role for role in ROLES if role not in columns]
        if unknown or missing:
            raise ValueError(
                f"column map must give exactly {list(ROLES)}; "
                f"missing {missing}, unknown {unknown}"
            )
        indices = {}
        for role in ROLES:
            index = columns[role]
            if isinstance(index, bool) or not isinstance(index, int):
                raise ValueError(f"column index for {role!r} must be an integer, not {index!r}")
            if not 0 <= index < width:
                raise ValueError(
                    f"column index {index} for {role!r} is outside the {width} columns of the history"
                )
            indices[role] = index
        if len(set(indices.values())) != len(ROLES):
            raise ValueError(f"column map assigns one column to two roles: {indices}")
        return indices
    if isinstance(columns, (list, tuple)):
        names = [str(name).strip().lower() for name in columns]
        if len(names) != width:
            raise ValueError(
                f"column map names {len(names)} columns but each history row has {width}"
            )
        for role in ROLES:
            if names.count(role) != 1:
                raise ValueError(
                    f"column map must name {role!r} exactly once; got {names.count(role)} in {names}"
                )
        return {role: names.index(role) for role in ROLES}
    raise ValueError(f"column map must be a list of names or a role-to-index mapping, not {columns!r}")


def _comment_lines(path, limit=5):
    lines = []
    with path.open() as history:
        for line in history:
            stripped = line.strip()
            if stripped.startswith("#"):
                lines.append(stripped)
            elif stripped:
                break
    return lines[-limit:]


def read_force_history(case, columns=None):
    """Return ``(t, cd, cl)`` arrays from the case's forceCoeffs history.

    Args:
        case: OpenFOAM case directory.
        columns: Explicit column map (see the module docstring). ``None``
            reads ``force_columns.json`` from the case directory.

    Raises:
        ValueError: no column map, a map that does not fit the rows, fewer
            than two samples, non-finite values, decreasing time or
            conflicting samples at one time.
    """
    path = find_history(case)
    if columns is None:
        columns = _load_config(case)
    if columns is None:
        shown = "\n  ".join(_comment_lines(path)) or "(no comment lines)"
        raise ValueError(
            f"force history column map required for {path}: pass columns, "
            f"--columns or {COLUMN_CONFIG} in the case directory. Comment lines "
            f"of the file, for reference only:\n  {shown}"
        )

    rows = np.loadtxt(path, comments="#", ndmin=2)
    if len(rows) < 2:
        raise ValueError("insufficient force history: at least two time samples required")
    index = resolve_columns(columns, rows.shape[1])
    used = rows[:, [index[role] for role in ROLES]]
    if not np.all(np.isfinite(used)):
        bad = int(np.argwhere(~np.isfinite(used))[0][0])
        raise ValueError(f"force history has a non-finite time, Cd or Cl value in data row {bad + 1}")

    t, cd, cl = used[:, 0], used[:, 1], used[:, 2]
    if np.any(t[1:] < t[:-1]):
        raise ValueError("force history time decreases")
    repeated = t[1:] == t[:-1]
    if np.any(used[1:][repeated] != used[:-1][repeated]):
        raise ValueError("force history has conflicting samples at the same time")
    return t, cd, cl
