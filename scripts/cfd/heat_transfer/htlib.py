"""Shared pieces of the heat-transfer benchmark runs (HT-01, HT-07, HT-05).

Writes OpenFOAM dictionaries from Python dicts, runs a case on a fixed
``hierarchical`` decomposition, and reads the function-object output back.
Case numbers come from the ``case.yaml`` beside each results note under
``docs/domains/cfd/runs/``; the raw fields stay outside the repository.
"""

from __future__ import annotations

import json
import os
import platform
import re
import shutil
import subprocess
import sys
import time
from pathlib import Path
from typing import Any, NamedTuple

REPO = Path(__file__).resolve().parents[3]
RUNS_DOC = REPO / "docs/domains/cfd/runs"
DEFAULT_RUN_ROOT = Path("~/ws/_runs/cfd").expanduser()
MAX_RANKS = 6
SERIES = ("#257de0", "#f47230", "#00a37a", "#8b5cf6")
TEXT = "#191919"

sys.path.insert(0, str(REPO / "src"))


# ---------------------------------------------------------------- writing ---
def _value(value: Any, pad: str) -> str:
    if isinstance(value, bool):
        return "true" if value else "false"
    if isinstance(value, float):
        return f"{value:.10g}"
    if isinstance(value, (list, tuple)):
        if any(isinstance(v, dict) for v in value):
            raise TypeError("lists of dictionaries are not supported; use named entries")
        return "(" + " ".join(_value(v, pad) for v in value) + ")"
    return str(value)


def render(body: dict, indent: int = 0) -> str:
    """OpenFOAM dictionary text. A key mapped to None is written as a bare line."""
    pad = "    " * indent
    out = []
    for key, value in body.items():
        if value is None:
            out.append(f"{pad}{key}")
        elif isinstance(value, dict):
            out += [f"{pad}{key}", f"{pad}{{", render(value, indent + 1), f"{pad}}}"]
        else:
            out.append(f"{pad}{key} {_value(value, pad)};")
    return "\n".join(out)


def write_dict(path: Path, body: dict, cls: str = "dictionary") -> None:
    path = Path(path)
    path.parent.mkdir(parents=True, exist_ok=True)
    head = {"FoamFile": {"version": "2.0", "format": "ascii", "class": cls, "object": path.name}}
    path.write_text(render(head) + "\n\n" + render(body) + "\n", encoding="utf-8")


def write_field(path: Path, kind: str, dims: str, internal: str, patches: dict) -> None:
    write_dict(path, {"dimensions": dims, "internalField": internal, "boundaryField": patches},
               f"vol{kind[0].upper()}{kind[1:]}Field")


def decompose_dict(split: list[int]) -> dict:
    n = split[0] * split[1] * split[2]
    if n > MAX_RANKS:
        raise ValueError(f"{n} ranks asked for, the limit is {MAX_RANKS}")
    return {"numberOfSubdomains": n, "method": "hierarchical", "coeffs": {"n": split, "order": "xyz"}}


# ---------------------------------------------------------------- running ---
def foam_env() -> dict[str, str]:
    root = os.environ.get("DM_OPENFOAM_DIR", "/usr/lib/openfoam/openfoam2606")
    out = subprocess.run(["bash", f"{Path(__file__).parent}/foam_env.sh", root],
                         capture_output=True, text=True, check=True).stdout
    env = dict(line.split("=", 1) for line in out.split("\0") if "=" in line)
    if "WM_PROJECT_VERSION" not in env:
        raise RuntimeError(f"no OpenFOAM environment under {root}")
    return env


def sh(case: Path, env: dict, name: str, cmd: list[str]) -> float:
    start = time.monotonic()
    with open(case / f"log.{name}", "w", encoding="utf-8") as log:
        code = subprocess.run(cmd, cwd=case, env=env, stdout=log, stderr=subprocess.STDOUT).returncode
    if code:
        tail = (case / f"log.{name}").read_text(errors="replace")[-2500:]
        raise RuntimeError(f"{name} failed in {case.name} (exit {code})\n{tail}")
    return time.monotonic() - start


def solve(case: Path, env: dict, solver: str, ranks: int) -> float:
    """Run the solver on the stored decomposition; returns the wall time in seconds."""
    if ranks == 1:
        return sh(case, env, solver, [solver])
    return sh(case, env, solver, ["mpirun", "-np", str(ranks), solver, "-parallel"])


def fresh(case: Path) -> None:
    if case.exists():
        if not (case / "case_setup.json").is_file():
            raise RuntimeError(f"{case} exists and was not written by this script")
        shutil.rmtree(case)
    case.mkdir(parents=True)


def mesh_cells(log: Path) -> int:
    return sum(int(n) for n in re.findall(r"^\s*cells:\s+(\d+)", log.read_text(encoding="utf-8"), re.M))


def mesh_quality(log: Path) -> dict:
    text = log.read_text(encoding="utf-8")
    pick = {"max_non_orthogonality_deg": r"non-orthogonality Max: ([\d.eE+-]+)",
            "max_skewness": r"Max skewness = ([\d.eE+-]+)", "max_aspect_ratio": r"Max aspect ratio = ([\d.eE+-]+)"}
    out = {k: float(m.group(1)) for k, p in pick.items() if (m := re.search(p, text))}
    out["mesh_ok"] = "Mesh OK" in text
    return out


def manifest(case: Path, env: dict, solver: str, ranks: int, split: list[int], seconds: float,
             iterations: int, cells: int) -> dict:
    """Run record without host name, user name or path."""
    cpu = next((ln.split(":", 1)[1].strip() for ln in Path("/proc/cpuinfo").read_text(encoding="utf-8").splitlines()
                if ln.startswith("model name")), platform.machine())
    log = (case / f"log.{solver}").read_text(errors="replace")
    build = re.search(r"Build\s*:\s*(.+)", log)
    record = {"cpu": cpu, "openfoam": env["WM_PROJECT_VERSION"], "build": build.group(1).strip() if build else None,
              "solver": solver, "ranks": ranks, "decomposition": {"method": "hierarchical", "n": split},
              "cells": cells, "iterations": iterations, "solver_wall_s": round(seconds, 1),
              "us_per_cell_iteration": round(seconds * 1e6 / (cells * iterations), 4)}
    (case / "manifest.json").write_text(json.dumps(record, indent=2) + "\n")
    return record


def extend(case: Path, env: dict, more: int) -> dict:
    """Continue a finished run on its stored partition and add the cost to its manifest."""
    record = json.loads((case / "manifest.json").read_text())
    solver, end = record["solver"], record["iterations"] + more
    control = case / "system/controlDict"
    text = re.sub(r"endTime \d+;", f"endTime {end};", control.read_text())
    control.write_text(re.sub(r"writeInterval \d{4,};", f"writeInterval {end};", text))
    (case / f"log.{solver}").rename(case / f"log.{solver}.to{record['iterations']}")
    seconds = record["solver_wall_s"] + solve(case, env, solver, record["ranks"])
    sh(case, env, "reconstructPar", ["reconstructPar", "-latestTime"])
    return manifest(case, env, solver, record["ranks"], record["decomposition"]["n"], seconds, end, record["cells"])


# ---------------------------------------------------------------- reading ---
def read_table(path: Path) -> list[list[float]]:
    """Numeric rows of a function-object file; vectors are flattened, text columns are dropped."""
    rows = []
    for line in Path(path).read_text(encoding="utf-8").splitlines():
        if line.strip() and not line.startswith("#"):
            rows.append([float(w) for w in line.replace("(", " ").replace(")", " ").split()
                         if re.fullmatch(r"[-+]?[\d.]+([eE][-+]?\d+)?", w)])
    return rows


def wall_heat(case: Path, region: str = "") -> dict[str, list[tuple[float, float]]]:
    """Patch name -> [(iteration, integral heat flow in W)] from the wallHeatFlux function object."""
    out: dict[str, list[tuple[float, float]]] = {}
    for path in sorted((case / "postProcessing" / region / "wallHeatFlux1").glob("*/wallHeatFlux.dat"),
                       key=lambda p: float(p.parent.name)):
        for line in path.read_text().splitlines():
            if not line.startswith("#") and line.strip():
                t, patch, *rest = line.split()
                out.setdefault(patch, []).append((float(t), float(rest[2])))
    return out


def latest(case: Path, function: str, pattern: str) -> Path:
    files = sorted((case / "postProcessing" / function).glob(f"*/{pattern}"), key=lambda p: float(p.parent.name))
    if not files:
        raise FileNotFoundError(f"{case.name}: no {function}/{pattern}")
    return files[-1]


def settled(history: list[tuple[float, float]], window: int) -> dict:
    """Means over the last two windows of iterations, their drift, and the scatter in the last."""
    end = history[-1][0]
    last = [v for t, v in history if t > end - window]
    prev = [v for t, v in history if end - 2 * window < t <= end - window]
    if not last or not prev:
        raise ValueError("history shorter than two windows")
    a, b = sum(last) / len(last), sum(prev) / len(prev)
    return {"mean": a, "drift_pct": 100 * abs(a - b) / abs(a) if a else float("nan"),
            "half_range_pct": 50 * (max(last) - min(last)) / abs(a) if a else float("nan")}


def final_residuals(log: Path) -> dict[str, float]:
    """Initial residual of the last solve of each variable (largest component of the last iteration)."""
    last = log.read_text(encoding="utf-8", errors="replace").rsplit("\nTime = ", 1)[-1]
    out: dict[str, float] = {}
    for name, value in re.findall(r"Solving for (\w+), Initial residual = ([\d.eE+-]+)", last):
        out[name] = max(out.get(name, 0.0), float(value))
    return out


class Peak(NamedTuple):
    position: float
    value: float
    fitted: bool  # False: no bracketed concave fit, so the largest sample is reported


def profile_peak(pos, val, sign: float = 1.0,
                 walls: tuple[float | None, float | None] = (None, None)) -> Peak:
    """Largest value of ``sign * val`` along a profile, refined by a parabola only where it is bracketed.

    The fit uses the largest sample and its two neighbours. ``walls`` are the positions below and
    above the samples where the profile is zero (no slip); a wall serves as the neighbour of an
    end sample with a positive value. With no neighbour on one side, an end sample of zero or less
    next to a wall, or no concave fit, the largest sample is kept. The fit is made in a local
    coordinate, centred on the largest sample and scaled by the bracket's half width, and the
    largest sample is also kept when that fit is not finite, its vertex lies outside the bracket
    or its value is below the sample. Never clips the index inward: that fits three samples that
    need not contain the peak (#5958).

    Accepts 1-D integer or float positions and values of equal, non-empty length, positions
    strictly increasing. Raises ValueError for anything else: NaN or infinite samples, dates,
    times, complex, bool and object (None) arrays.
    """
    import numpy as np  # here, so the drivers that never fit a peak import htlib without it

    pos, val = np.asarray(pos), np.asarray(val)
    # Real numbers only: a float cast turns a NaT date or time into a finite -9.2e18 and drops
    # the imaginary part of a complex NaN, so both would pass the missing-value check below.
    if pos.dtype.kind not in "iuf" or val.dtype.kind not in "iuf":
        raise ValueError(f"positions ({pos.dtype}) and values ({val.dtype}) must be real numbers")
    pos, s = pos.astype(float), sign * val.astype(float)
    if pos.ndim != 1 or pos.shape != s.shape or len(s) == 0:
        raise ValueError(f"positions {pos.shape} and values {s.shape} must be one equal, non-empty length")
    if not (np.isfinite(pos).all() and np.isfinite(s).all()):
        raise ValueError("profile has a missing or infinite sample")
    if not (np.diff(pos) > 0).all():
        raise ValueError("profile positions must increase")
    lo, hi = walls
    if (lo is not None and lo >= pos[0]) or (hi is not None and hi <= pos[-1]):
        raise ValueError(f"walls {walls} must lie outside the samples {pos[0]:g} to {pos[-1]:g}")
    xs = np.concatenate([[lo] if lo is not None else [], pos, [hi] if hi is not None else []])
    ys = np.concatenate([[0.0] if lo is not None else [], s, [0.0] if hi is not None else []])
    i = int(np.argmax(s))
    sampled = Peak(float(pos[i]), float(s[i]), False)
    j = i + (lo is not None)
    if j == 0 or j == len(xs) - 1 or s[i] < max(ys[j - 1], ys[j + 1]):
        return sampled
    if s[i] <= 0 and (i == 0 or i == len(s) - 1):
        return sampled  # a zero wall beside an end sample of zero or less brackets no positive peak
    # Local coordinate t = (x - x_i) / h: the parabola is c + b t + a t^2 with c the sample itself.
    h = (xs[j + 1] - xs[j - 1]) / 2
    ta, tb = (xs[j - 1] - xs[j]) / h, (xs[j + 1] - xs[j]) / h
    c = s[i]
    ga, gb = (ys[j - 1] - c) / ta, (ys[j + 1] - c) / tb  # chord slopes a t + b at each neighbour
    a = (gb - ga) / (tb - ta)
    b = ga - a * ta
    if not (np.isfinite(a) and np.isfinite(b)) or a >= 0:
        return sampled
    t = -b / (2 * a)
    # Height from the vertex itself, c + (b / 2) t, equal to c - b^2 / (4a): squaring b can
    # underflow or overflow while the vertex and its height are representable.
    x, v = xs[j] + h * t, c + (b / 2) * t
    if not (np.isfinite(x) and np.isfinite(v) and ta <= t <= tb and v >= c):
        return sampled
    return Peak(float(x), float(v), True)


def interp(x: float, xs: list[float], ys: list[float]) -> float:
    for i in range(1, len(xs)):
        if xs[i - 1] <= x <= xs[i]:
            return ys[i - 1] + (ys[i] - ys[i - 1]) * (x - xs[i - 1]) / (xs[i] - xs[i - 1])
    return ys[0] if x < xs[0] else ys[-1]


def gci(cells: list[int], values: list[float], dim: int = 3, length: float = 1.0) -> dict:
    """Three-grid record for ``values`` ordered as ``cells``.

    Monotone grids with an observable order use the grid convergence index. Otherwise the
    uncertainty is three times the spread of the three values, the rule Eca and Hoekstra
    give for scattered data, and ``status`` says that no order was found.
    """
    from digitalmodel.verification import GridConvergenceError, grid_convergence

    pairs = sorted(zip(cells, values), reverse=True)
    h = [length * n ** (-1.0 / dim) for n, _ in pairs]
    f = [v for _, v in pairs]
    spread = 100 * (max(f) - min(f)) / abs(f[0])
    out = {"values_fine_to_coarse": f, "spread_pct": spread}
    scattered = {"uncertainty_pct": 3 * spread, "uncertainty_basis": "3 x spread of the three grids"}
    try:
        g = grid_convergence(h, f)
    except GridConvergenceError as exc:
        return out | {"status": f"no order: {exc}"} | scattered
    out |= {"observed_order": g.p, "extrapolated": g.f_ext, "gci_fine_pct": g.gci_fine_pct}
    if g.oscillatory:
        return out | {"status": "oscillatory"} | scattered
    # An order far above the formal 2 understates the error, so the uncertainty uses p <= 2.
    capped = 1.25 * g.e21_pct / (g.r21 ** min(g.p, 2.0) - 1)
    return out | {"status": "monotone", "uncertainty_pct": capped,
                  "uncertainty_basis": "GCI, factor 1.25, order capped at 2"}


def write_csv(path: Path, header: list[str], rows: list[list]) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    body = [",".join(header)] + [",".join(f"{v:.6g}" if isinstance(v, float) else str(v) for v in r) for r in rows]
    path.write_text("\n".join(body) + "\n", encoding="utf-8")


def write_json(path: Path, data: dict) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)

    def tidy(v):
        if isinstance(v, float):
            return float(f"{v:.6g}")
        if isinstance(v, dict):
            return {k: tidy(x) for k, x in v.items()}
        return [tidy(x) for x in v] if isinstance(v, (list, tuple)) else v

    path.write_text(json.dumps(tidy(data), indent=2) + "\n", encoding="utf-8")
