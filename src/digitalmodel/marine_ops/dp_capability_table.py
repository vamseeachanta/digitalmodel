"""Table and CSV export of a DP capability polar (second slice of #3929).

One row per heading from ``capability_polar`` (or the points of
``worst_case_failure_polar``):

- ``heading_deg``, ``level`` and ``feasible`` as computed;
- ``sqrt_level``: the square root of the level. It is the capability wind
  speed (m/s) when the scaled load is given per (m/s)^2, as in
  ``dp_capability``; ``inf`` when the level is unlimited;
- ``utilisation``: the largest thrust ratio over the thrusters. An azimuth
  ratio is |(Fx, Fy)| / ``max_thrust_kN``. A fixed thruster ratio is its
  thrust along ``direction_deg`` over ``max_thrust_kN`` ahead, or over
  ``reverse_fraction * max_thrust_kN`` astern (0 when that limit is 0). NaN
  (an empty CSV cell) when the point has no allocation;
- ``active_thrusters``: names, in thruster order and separated by spaces, of
  the thrusters whose ratio exceeds ``active_fraction``.

``run_manifest`` records one polar run: the thrusters, ``n_sides``, the
caller's named environment values, a summary of the points (count, feasible
count, infeasible headings, lowest level and its heading), the Python and
package versions, and the size and SHA-256 digest of each output file. It
holds no clock time or path, so the same run gives the same manifest.

No power limit, interaction loss or DNV-ST-0111 level is applied here.
"""

from __future__ import annotations

import csv
import hashlib
import json
import math
import os
import platform
from collections.abc import Iterable, Mapping, Sequence
from importlib import metadata

import numpy as np

from digitalmodel.common import validate
from digitalmodel.common.validate import finite, finite_values, in_range, real
from digitalmodel.marine_ops.dp_capability import CapabilityPoint, Thruster

__all__ = ["COLUMNS", "MANIFEST_SCHEMA", "polar_rows", "run_manifest", "write_polar_csv",
           "write_run_manifest"]

MANIFEST_SCHEMA = "digitalmodel.dp_capability_polar.run/1"
COLUMNS = ("heading_deg", "level", "sqrt_level", "feasible", "utilisation", "active_thrusters")


def _ratio(t: Thruster, fx: float, fy: float) -> float:
    if t.azimuth:
        return math.hypot(fx, fy) / t.max_thrust_kN
    d = math.radians(t.direction_deg)
    along = fx * math.cos(d) + fy * math.sin(d)
    limit = t.max_thrust_kN if along >= 0.0 else t.reverse_fraction * t.max_thrust_kN
    return abs(along) / limit if limit > 0.0 else 0.0


def polar_rows(points: Iterable[CapabilityPoint], thrusters: Sequence[Thruster], *,
               active_fraction: float = 0.01) -> list[dict]:
    """Rows with the columns in ``COLUMNS``, one per point.

    Accepted input: ``thrusters`` a nonempty sequence of ``Thruster`` with
    unique names; each point a ``CapabilityPoint`` with a finite real heading,
    a real level that is finite and nonnegative or ``inf``, a boolean
    ``feasible``, and for a feasible point an allocation naming every
    thruster with finite real (Fx, Fy); an infeasible point has no
    allocation. ``active_fraction`` is a real in [0, 1).
    """
    if not thrusters:
        raise ValueError("at least one thruster is required")
    if not all(isinstance(t, Thruster) for t in thrusters):
        raise TypeError("thrusters must be Thruster instances")
    names = [t.name for t in thrusters]
    if len(set(names)) != len(names):
        raise ValueError("thruster names must be unique")
    active_fraction = in_range("active_fraction", active_fraction, 0.0, 1.0,
                               high_inclusive=False)
    rows = []
    for p in points:
        if not isinstance(p, CapabilityPoint):
            raise TypeError(f"expected a CapabilityPoint, got {type(p).__name__}")
        heading = finite("heading_deg", p.heading_deg)
        level = real("level", p.level)
        if not (level >= 0.0):  # also refuses NaN
            raise ValueError(f"level must be nonnegative or inf, got {p.level!r}")
        if not isinstance(p.feasible, (bool, np.bool_)):
            raise TypeError(f"feasible must be boolean, got {p.feasible!r}")
        feasible = bool(p.feasible)
        if feasible and set(p.thrust_kN) != set(names):
            raise ValueError("a feasible point must give thrust for every thruster")
        if not feasible and p.thrust_kN:
            raise ValueError("an infeasible point has no allocation")
        ratios = []
        for t in thrusters if feasible else ():
            fx, fy = finite_values(f"thrust_kN[{t.name!r}]", p.thrust_kN[t.name]).reshape(2)
            ratios.append((t.name, _ratio(t, float(fx), float(fy))))
        rows.append({
            "heading_deg": heading,
            "level": level,
            "sqrt_level": math.sqrt(level),
            "feasible": feasible,
            "utilisation": max(r for _, r in ratios) if ratios else math.nan,
            "active_thrusters": " ".join(n for n, r in ratios if r > active_fraction),
        })
    return rows


def write_polar_csv(path: str | os.PathLike, points: Iterable[CapabilityPoint],
                    thrusters: Sequence[Thruster], *, active_fraction: float = 0.01):
    """Write ``polar_rows`` to ``path`` as CSV with a header; return ``path``.

    Inputs as in ``polar_rows``. A NaN utilisation is written as an empty cell.
    """
    rows = polar_rows(points, thrusters, active_fraction=active_fraction)
    with open(path, "w", newline="", encoding="utf-8") as handle:
        writer = csv.DictWriter(handle, fieldnames=COLUMNS)
        writer.writeheader()
        for row in rows:
            if math.isnan(row["utilisation"]):
                row = {**row, "utilisation": ""}
            writer.writerow(row)
    return path


def _version(package: str) -> str:
    try:
        return metadata.version(package)
    except metadata.PackageNotFoundError:
        return "not installed"


def _file_record(path: object) -> dict:
    if not isinstance(path, (str, os.PathLike)) or isinstance(os.fspath(path), bytes):
        raise TypeError(f"an output must be a text path, got {path!r}")
    if not os.path.isfile(path):
        raise ValueError(f"output {os.fspath(path)!r} is not an existing file")
    with open(path, "rb") as handle:
        data = handle.read()
    return {"file": os.path.basename(os.fspath(path)), "bytes": len(data),
            "sha256": hashlib.sha256(data).hexdigest()}


def run_manifest(points: Iterable[CapabilityPoint], thrusters: Sequence[Thruster], *,
                 n_sides: int = 72, environment: Mapping[str, float] | None = None,
                 outputs: Iterable[str | os.PathLike] = (),
                 active_fraction: float = 0.01) -> dict:
    """Record of one capability polar run, as a JSON-ready dict.

    Accepted input: ``points`` and ``thrusters`` as in ``polar_rows``, with at
    least one point; ``n_sides`` the polygon side count passed to
    ``capability_polar``, a whole real (int, NumPy integer or whole float)
    that is a multiple of 4 and at least 8; ``environment`` ``None`` or a
    mapping from nonempty text names to finite reals (for example Hs and
    current speed held on the polar); each output an existing file named by
    a text path, with distinct file names. Only the file name is recorded.
    Each thruster's ``redundancy_group`` must be ``None`` or nonempty text
    (a NaN from a missing table cell is refused). Booleans, NaN, None, complex, time values, masked values and text
    numbers are refused. The lowest level is over the feasible points, the
    first heading among levels equal to it within a relative 1e-9; it is
    ``None`` when no point is feasible and the text ``"inf"`` when every
    feasible level is unlimited.
    """
    rows = polar_rows(points, thrusters, active_fraction=active_fraction)
    if not rows:
        raise ValueError("at least one point is required")
    sides = validate.positive("n_sides", n_sides)
    if not sides.is_integer() or sides < 8 or sides % 4:
        raise ValueError(f"n_sides must be a whole multiple of 4 and >= 8, got {n_sides!r}")
    if environment is None:
        environment = {}
    if not isinstance(environment, Mapping):
        raise TypeError("environment must be a mapping of names to values")
    env = {}
    for name, value in environment.items():
        if not isinstance(name, str) or not name:
            raise TypeError(f"environment names must be nonempty text, got {name!r}")
        env[name] = validate.finite(f"environment {name}", value)
    for t in thrusters:
        group = t.redundancy_group
        if group is not None and (not isinstance(group, str) or not group):
            raise TypeError(f"{t.name}: redundancy_group must be None or nonempty text, "
                            f"got {group!r}")
    files = [_file_record(path) for path in outputs]
    if len({f["file"] for f in files}) != len(files):
        raise ValueError("output file names must be distinct")
    feasible = [r for r in rows if r["feasible"]]
    lowest = None
    if feasible:
        # Levels within one part in 1e9 of the least count as equal, so a
        # rounding step does not move the governing heading.
        least = min(r["level"] for r in feasible)
        lowest = next(r for r in feasible
                      if r["level"] == least or math.isclose(r["level"], least, rel_tol=1e-9))
    level = None if lowest is None else lowest["level"]
    return {
        "schema": MANIFEST_SCHEMA,
        "software": {"python": platform.python_version(), "digitalmodel": _version("digitalmodel"),
                     "numpy": _version("numpy"), "scipy": _version("scipy")},
        "inputs": {
            "thrusters": [{
                "name": t.name, "x_m": float(t.x_m), "y_m": float(t.y_m),
                "max_thrust_kN": float(t.max_thrust_kN), "azimuth": bool(t.azimuth),
                "direction_deg": float(t.direction_deg),
                "reverse_fraction": float(t.reverse_fraction),
                "forbidden_zones_deg": [[float(a), float(b)] for a, b in t.forbidden_zones_deg],
                "redundancy_group": None if t.redundancy_group is None else str(t.redundancy_group),
            } for t in thrusters],
            "n_sides": int(sides),
            "environment": env,
            "active_fraction": float(active_fraction),
        },
        "results": {
            "headings": len(rows),
            "feasible": len(feasible),
            "infeasible_headings_deg": [r["heading_deg"] for r in rows if not r["feasible"]],
            "lowest_level": "inf" if level == math.inf else level,
            "lowest_level_heading_deg": None if lowest is None else lowest["heading_deg"],
        },
        "outputs": files,
    }


def write_run_manifest(path: str | os.PathLike, points: Iterable[CapabilityPoint],
                       thrusters: Sequence[Thruster], **options) -> str | os.PathLike:
    """Write ``run_manifest`` to ``path`` as strict JSON; return ``path``.

    Inputs as in ``run_manifest``; ``options`` are its keyword arguments.
    ``path`` is a text path that is not one of the recorded outputs. The
    manifest is built, checked and serialised before ``path`` is opened, so
    a refused input leaves an existing file at ``path`` untouched.
    """
    if not isinstance(path, (str, os.PathLike)) or isinstance(os.fspath(path), bytes):
        raise TypeError(f"the manifest path must be a text path, got {path!r}")
    outputs = list(options.pop("outputs", ()))
    manifest = run_manifest(points, thrusters, outputs=outputs, **options)
    if os.path.exists(path):
        for output in outputs:
            if os.path.samefile(path, output):
                raise ValueError(f"the manifest path {os.fspath(path)!r} is a recorded output")
    text = json.dumps(manifest, indent=2, allow_nan=False) + "\n"
    with open(path, "w", encoding="utf-8") as handle:
        handle.write(text)
    return path
