"""Readers for ASCII OpenFOAM output used by the heat-transfer post-processors."""

from __future__ import annotations

import re
from pathlib import Path

import numpy as np

SERIES = ["#257de0", "#f47230", "#00b894"]  # categorical slots 1 to 3 (validated default palette)
TEXT = "#191919"
TEXT2 = "#666666"
SEQ_CMAP = "Oranges"  # single-hue sequential for temperature fields


def latest_time(case: Path, region: str | None = None) -> Path:
    times = []
    for p in Path(case).iterdir():
        try:
            t = float(p.name)
        except ValueError:
            continue
        if t > 0 and (p / (region or "")).is_dir():
            times.append((t, p))
    if not times:
        raise FileNotFoundError(f"no time directories in {case}")
    return max(times)[1]


def read_internal(path: Path) -> np.ndarray:
    """internalField of an ASCII volScalarField or volVectorField as an array."""
    text = Path(path).read_text(encoding="utf-8")
    m = re.search(r"internalField\s+nonuniform\s+List<(\w+)>\s*(\d+)\s*\(", text)
    if not m:
        u = re.search(r"internalField\s+uniform\s+([^;]+);", text)
        raise ValueError(f"{path}: uniform internalField {u.group(1) if u else '?'}")
    kind, n = m.group(1), int(m.group(2))
    body = text[m.end():]
    if kind == "scalar":
        vals = np.array(body.split(None, n)[:n], dtype=float)
    else:
        nums = []
        for mm in re.finditer(r"\(([^()]*)\)", body):
            nums.append(mm.group(1))
            if len(nums) == n:
                break
        vals = np.array([list(map(float, s.split())) for s in nums])
    if len(vals) != n:
        raise ValueError(f"{path}: expected {n} values, got {len(vals)}")
    return vals


def read_dat(path: Path) -> np.ndarray:
    """Numeric rows of a function-object .dat file (comment lines skipped, vectors flattened)."""
    rows = []
    for line in Path(path).read_text(encoding="utf-8").splitlines():
        if not line.strip() or line.startswith("#"):
            continue
        rows.append([float(x) for x in line.replace("(", " ").replace(")", " ").split()
                     if re.match(r"^[-+0-9.eE]+$", x)])
    width = min(len(r) for r in rows)
    return np.array([r[:width] for r in rows])


def read_raw_surface(path: Path) -> np.ndarray:
    """x y z value(s) rows of a 'raw' surface file."""
    return np.loadtxt(path, comments="#")
