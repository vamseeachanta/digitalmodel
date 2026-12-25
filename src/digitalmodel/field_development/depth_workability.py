# ABOUTME: Host type x water depth workability map from the concept-selection depth bands.
# ABOUTME: Issue #895 — reusable helper for the TLP/Spar/dry-tree depth boundary table.
"""
digitalmodel.field_development.depth_workability
================================================

Tabulates, for each host type and water depth, whether the depth lies inside
the host's optimal band, inside its hard band only (marginal), or outside it.

The bands are the generic GoM screening defaults already used by
:mod:`digitalmodel.field_development.concept_selection` (``_DEPTH_LIMITS`` and
``_OPTIMAL_DEPTH``); this module adds no new depth numbers. The status agrees
with ``_depth_score``: 0 is ``"outside"``, 100 is ``"optimal"``, anything
between is ``"marginal"``. Both band edges are inclusive, and a depth within
a relative 1e-9 of an edge (for example 3,000 steps of 0.1 m summed in a loop,
299.9999999999997) counts as on that edge, where ``_depth_score`` would still
compare it strictly.

This is a depth-only screen. It says nothing about cost, schedule, reservoir
size or riser/tendon design, and it is not evidence that a host is economical.

>>> rows = depth_workability_map([1000.0], hosts=["TLP"])
>>> rows[0].status
'optimal'
"""

from __future__ import annotations

import math
from collections.abc import Iterable
from dataclasses import dataclass
from typing import Optional

import numpy as np

from digitalmodel.common.validate import non_negative_values
from digitalmodel.field_development.concept_selection import (
    _DEPTH_LIMITS,
    _OPTIMAL_DEPTH,
    HostType,
)

_FT_PER_M = 1.0 / 0.3048  # international foot, exact by definition


def _within(depth: float, lo: float, hi: float) -> bool:
    """True when lo <= depth <= hi, an edge within rel 1e-9 counting as on it."""
    return (
        (depth >= lo or math.isclose(depth, lo, rel_tol=1e-9))
        and (depth <= hi or math.isclose(depth, hi, rel_tol=1e-9))
    )


@dataclass(frozen=True)
class DepthWorkability:
    """One host type at one water depth."""

    host_type: HostType
    water_depth_m: float
    water_depth_ft: float
    status: str  # "optimal", "marginal" or "outside"
    hard_band_m: tuple[float, float]
    optimal_band_m: tuple[float, float]


def _hosts(hosts: Optional[Iterable[object]]) -> list[HostType]:
    if hosts is None:
        return list(HostType)
    if isinstance(hosts, (str, bytes)) or not isinstance(hosts, Iterable):
        raise TypeError(f"hosts must be a list of host types, got {hosts!r}")
    result: list[HostType] = []
    for item in hosts:
        if not isinstance(item, str):  # HostType is a str enum
            raise TypeError(f"each host must be a HostType or its name, got {item!r}")
        host = HostType(item)  # ValueError for an unknown name
        if host in result:
            raise ValueError(f"host {host.value!r} is listed twice")
        result.append(host)
    if not result:
        raise ValueError("hosts must name at least one host type")
    return result


def depth_workability_map(
    water_depths_m: object,
    hosts: Optional[Iterable[object]] = None,
) -> list[DepthWorkability]:
    """Return one row per (host, depth), hosts outer, depths in input order.

    Parameters
    ----------
    water_depths_m : 1-D array-like of real numbers
        Water depths in metres. Each entry shall be finite and >= 0
        (``digitalmodel.common.validate.non_negative_values``). A scalar, a
        2-D array, an empty list, booleans, NaN, None, masked entries, complex,
        time values and text are refused.
    hosts : iterable of HostType or host-type names, optional
        Host types to tabulate, in output order, each at most once. ``None``
        (default) means every :class:`HostType`.

    Returns
    -------
    list[DepthWorkability]
    """
    depths = non_negative_values("water_depths_m", water_depths_m)
    if depths.ndim != 1 or depths.size == 0:
        raise ValueError(
            f"water_depths_m must be a non-empty 1-D sequence, got shape {depths.shape}"
        )
    rows: list[DepthWorkability] = []
    for host in _hosts(hosts):
        lo, hi = _DEPTH_LIMITS[host]
        opt_lo, opt_hi = _OPTIMAL_DEPTH[host]
        for depth in depths.tolist():
            if not _within(depth, lo, hi):
                status = "outside"
            elif _within(depth, opt_lo, opt_hi):
                status = "optimal"
            else:
                status = "marginal"
            rows.append(
                DepthWorkability(
                    host_type=host,
                    water_depth_m=float(depth),
                    water_depth_ft=float(depth) * _FT_PER_M,
                    status=status,
                    hard_band_m=(lo, hi),
                    optimal_band_m=(opt_lo, opt_hi),
                )
            )
    return rows


_NEED_STATUSES = {"optimal": ("optimal",), "inside": ("optimal", "marginal")}


def uncovered_depths(
    water_depths_m: object,
    hosts: Optional[Iterable[object]] = None,
    need: str = "optimal",
) -> list[float]:
    """Return the depths at which no listed host reaches the ``need`` level.

    This marks the depth gap a host set leaves, for example the dry-tree hosts
    (TLP, Spar, dry-tree unit), from the same bands as
    :func:`depth_workability_map`; it adds no depth numbers.

    Parameters
    ----------
    water_depths_m : 1-D array-like of real numbers
        As for :func:`depth_workability_map` (finite, >= 0, non-empty).
    hosts : iterable of HostType or host-type names, optional
        As for :func:`depth_workability_map`; ``None`` means every host type.
    need : {"optimal", "inside"}
        ``"optimal"`` (default): a depth is covered when some host has it in its
        optimal band. ``"inside"``: covered when some host has it in its hard
        band (optimal or marginal). Any other value, including a non-string,
        is refused.

    Returns
    -------
    list[float]
        Uncovered depths in metres, in input order (repeats kept).
    """
    if not isinstance(need, str) or need not in _NEED_STATUSES:
        raise ValueError(f"need must be 'optimal' or 'inside', got {need!r}")
    ok = _NEED_STATUSES[need]
    rows = depth_workability_map(water_depths_m, hosts)
    host_count = len({r.host_type for r in rows})
    n_depths = len(rows) // host_count
    covered = [False] * n_depths
    for i, row in enumerate(rows):
        if row.status in ok:
            covered[i % n_depths] = True
    return [rows[j].water_depth_m for j in range(n_depths) if not covered[j]]


def depth_workability_table(
    water_depths_m: object,
    hosts: Optional[Iterable[object]] = None,
) -> str:
    """Return the host x depth map as a Markdown table for the article.

    One row per host (in ``hosts`` order), one column per depth (in input
    order, repeats kept). A column header gives the depth in metres to six
    significant figures and in feet to the nearest foot, for example
    ``1,524 m (5,000 ft)``; the labels are for reading only and each cell is
    the :func:`depth_workability_map` status of the unrounded depth.

    Parameters
    ----------
    water_depths_m, hosts
        As for :func:`depth_workability_map` (each depth finite and >= 0,
        non-empty 1-D; ``None`` hosts means every host type). The same inputs
        are refused.

    Returns
    -------
    str
        The table, lines joined by ``"\\n"``, with no trailing newline.
    """
    rows = depth_workability_map(water_depths_m, hosts)
    host_order = list(dict.fromkeys(r.host_type for r in rows))
    n_depths = len(rows) // len(host_order)
    heads = [
        f"{r.water_depth_m:,g} m ({r.water_depth_ft:,.0f} ft)" for r in rows[:n_depths]
    ]
    lines = [
        "| Host | " + " | ".join(heads) + " |",
        "|" + "---|" * (n_depths + 1),
    ]
    for k, host in enumerate(host_order):
        cells = [r.status for r in rows[k * n_depths:(k + 1) * n_depths]]
        lines.append(f"| {host.value} | " + " | ".join(cells) + " |")
    return "\n".join(lines)


__all__ = [
    "DepthWorkability",
    "depth_workability_map",
    "depth_workability_table",
    "uncovered_depths",
]
