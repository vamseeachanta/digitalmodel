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
between is ``"marginal"``. Both band edges are inclusive.

This is a depth-only screen. It says nothing about cost, schedule, reservoir
size or riser/tendon design, and it is not evidence that a host is economical.

>>> rows = depth_workability_map([1000.0], hosts=["TLP"])
>>> rows[0].status
'optimal'
"""

from __future__ import annotations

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
            if depth < lo or depth > hi:
                status = "outside"
            elif opt_lo <= depth <= opt_hi:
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


__all__ = ["DepthWorkability", "depth_workability_map"]
