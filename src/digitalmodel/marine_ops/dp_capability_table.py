"""Table and CSV export of a DP capability polar (second slice of #3929).

One row per heading from ``capability_polar``, or from the points of
``worst_case_failure_polar`` (``[p for p, _ in result]`` with the full
thruster list; a thruster missing from a point's allocation is taken as
lost there):

- ``heading_deg``, ``level`` and ``feasible`` as computed;
- ``sqrt_level``: the square root of the level. It is the capability wind
  speed (m/s) when the scaled load is given per (m/s)^2, as in
  ``dp_capability``; ``inf`` when the level is unlimited;
- ``utilisation``: the largest thrust ratio over the thrusters. An azimuth
  ratio is |(Fx, Fy)| / ``max_thrust_kN``. A fixed thruster ratio is its
  thrust along ``direction_deg`` over ``max_thrust_kN`` ahead, or over
  ``reverse_fraction * max_thrust_kN`` astern. Thrust within a tolerance
  (``1e-6 * max_thrust_kN``, at least 1e-6 kN; thrust equal to it, judged
  with ``common.limits.within_limit``, is within) of zero against a zero
  astern limit gives 0 (LP noise); more gives ``inf``, as does a component
  across the thruster's line beyond that tolerance (a load it cannot give).
  Lost thrusters have no ratio. NaN (an empty CSV cell) when the point has
  no allocation;
- ``active_thrusters``: names, in thruster order and separated by spaces, of
  the thrusters whose ratio exceeds ``active_fraction``.

``utilisation`` and ``active_thrusters`` describe the allocation given, one
feasible allocation from the LP, not a minimum-thrust one; where the
allocation is not unique (for example at level ``inf``) another vertex can
give other values.

No power limit, interaction loss or DNV-ST-0111 level is applied here.
"""

from __future__ import annotations

import csv
import math
import os
from collections.abc import Iterable, Sequence

import numpy as np

from digitalmodel.common.limits import within_limit
from digitalmodel.common.validate import finite, finite_values, in_range, real
from digitalmodel.marine_ops.dp_capability import CapabilityPoint, Thruster

__all__ = ["COLUMNS", "polar_rows", "write_polar_csv"]

COLUMNS = ("heading_deg", "level", "sqrt_level", "feasible", "utilisation", "active_thrusters")


def _ratio(t: Thruster, fx: float, fy: float) -> float:
    if t.azimuth:
        return math.hypot(fx, fy) / t.max_thrust_kN
    d = math.radians(t.direction_deg)
    along = fx * math.cos(d) + fy * math.sin(d)
    across = -fx * math.sin(d) + fy * math.cos(d)
    tol = max(1e-6 * t.max_thrust_kN, 1e-6)
    if not within_limit(abs(across), tol):
        return math.inf  # a fixed thruster cannot push across its line
    limit = t.max_thrust_kN if along >= 0.0 else t.reverse_fraction * t.max_thrust_kN
    if limit > 0.0:
        return abs(along) / limit
    return 0.0 if within_limit(abs(along), tol) else math.inf


def polar_rows(points: Iterable[CapabilityPoint], thrusters: Sequence[Thruster], *,
               active_fraction: float = 0.01) -> list[dict]:
    """Rows with the columns in ``COLUMNS``, one per point.

    Accepted input: ``thrusters`` a nonempty sequence of ``Thruster`` with
    unique names; each point a ``CapabilityPoint`` with a finite real heading,
    a real level that is finite and nonnegative or ``inf``, a boolean
    ``feasible``, and for a feasible point an allocation of finite real
    (Fx, Fy) keyed by names in ``thrusters``; a thruster it leaves out is
    taken as lost (no ratio, not active), as in ``worst_case_failure_polar``
    points, and an empty allocation (every thruster lost) gives NaN
    utilisation. An infeasible point has no allocation. ``active_fraction``
    is a real in [0, 1).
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
        if feasible and not set(p.thrust_kN) <= set(names):
            unknown = sorted(map(str, set(p.thrust_kN) - set(names)))
            raise ValueError(f"allocation names unknown thrusters {unknown}")
        if not feasible and p.thrust_kN:
            raise ValueError("an infeasible point has no allocation")
        ratios = []
        for t in thrusters if feasible else ():
            if t.name not in p.thrust_kN:
                continue  # lost in this failure case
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
