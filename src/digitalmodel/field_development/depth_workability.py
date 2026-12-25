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

The map itself is a depth-only screen. :func:`depth_cost_schedule_envelope`
adds the existing screening CAPEX (``capex_estimator.estimate_capex``) and
concept-to-first-oil schedule (``concept_screening.estimate_schedule_weeks``)
to each in-band row; neither is evidence that a host is economical, and
neither covers reservoir size or riser/tendon design.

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

from digitalmodel.common.validate import non_negative, non_negative_values, positive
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


@dataclass(frozen=True)
class DepthEnvelope:
    """One host type at one water depth, with screening CAPEX and schedule.

    ``capex_usd_bn`` is (low, base, high) in USD billions, 2024 basis, and
    ``schedule_weeks`` is concept to first oil; both are ``None`` when the
    depth is outside the host's hard band.
    """

    host_type: HostType
    water_depth_m: float
    status: str
    capex_usd_bn: Optional[tuple[float, float, float]]
    schedule_weeks: Optional[float]


def depth_cost_schedule_envelope(
    water_depths_m: object,
    production_capacity_bopd: object,
    well_count: object,
    hosts: Optional[Iterable[object]] = None,
    tieback_distance_km: object = None,
) -> list[DepthEnvelope]:
    """Return the cost and schedule envelope per host and depth.

    Rows follow :func:`depth_workability_map` (hosts outer, depths in input
    order). For an ``"optimal"`` or ``"marginal"`` row the CAPEX is
    ``estimate_capex(host, production_capacity_bopd, depth,
    tieback_distance_km)`` and the schedule is ``estimate_schedule_weeks``
    with the shipped ``concept_params.yml``; this function adds no numbers.
    The schedule does not vary with depth in that model.

    Parameters
    ----------
    water_depths_m, hosts
        As for :func:`depth_workability_map`.
    production_capacity_bopd : real scalar
        Finite and > 0 (``digitalmodel.common.validate.positive``).
    well_count : int
        A Python or NumPy integer >= 1; booleans and floats are refused.
    tieback_distance_km : real scalar, optional
        Finite and >= 0 (``validate.non_negative``); required when the host
        set includes ``Subsea_Tieback``.
    """
    from types import SimpleNamespace

    from digitalmodel.field_development.capex_estimator import estimate_capex
    from digitalmodel.field_development.concept_screening import (
        estimate_schedule_weeks,
        load_params,
    )

    capacity = positive("production_capacity_bopd", production_capacity_bopd)
    if isinstance(well_count, (bool, np.bool_)) or not isinstance(
        well_count, (int, np.integer)
    ):
        raise TypeError(f"well_count must be an integer, got {well_count!r}")
    wells = int(positive("well_count", well_count))
    distance = (
        None
        if tieback_distance_km is None
        else non_negative("tieback_distance_km", tieback_distance_km)
    )
    rows = depth_workability_map(water_depths_m, hosts)
    if distance is None and any(r.host_type is HostType.SUBSEA_TIEBACK for r in rows):
        raise ValueError("tieback_distance_km is required when hosts include Subsea_Tieback")
    params = load_params()
    # estimate_schedule_weeks reads only spec.well_count.
    spec = SimpleNamespace(well_count=wells)
    result: list[DepthEnvelope] = []
    for r in rows:
        capex = weeks = None
        if r.status != "outside":
            est = estimate_capex(r.host_type, capacity, r.water_depth_m, distance)
            capex = (est.low_usd_bn, est.base_usd_bn, est.high_usd_bn)
            weeks = estimate_schedule_weeks(r.host_type, spec, params)
        result.append(DepthEnvelope(r.host_type, r.water_depth_m, r.status, capex, weeks))
    return result


def _optimal_gaps(hosts: list[HostType], top: float) -> list[tuple[float, float]]:
    """Depth intervals in [0, top] that lie in no listed host's optimal band."""
    gaps: list[tuple[float, float]] = []
    reach = 0.0
    for lo, hi in sorted(_OPTIMAL_DEPTH[h] for h in hosts):
        if lo > reach and not math.isclose(lo, reach, rel_tol=1e-9):
            gaps.append((reach, min(lo, top)))
        reach = max(reach, hi)
        if reach >= top:
            break
    if reach < top and not math.isclose(reach, top, rel_tol=1e-9):
        gaps.append((reach, top))
    return [(lo, hi) for lo, hi in gaps if hi > lo]


def depth_workability_figure(
    hosts: Optional[Iterable[object]] = None,
    max_depth_m: object = None,
    output_path: object = None,
):
    """Draw the host x depth bands as the article figure.

    One horizontal row per host (``hosts`` order, first at the top): a light
    bar spans the hard band and a dark bar the optimal band, both from
    :mod:`~digitalmodel.field_development.concept_selection`. Grey shading
    marks the depths in ``[0, max_depth_m]`` where no listed host has an
    optimal band (the gap :func:`uncovered_depths` reports); two bands that
    meet within rel 1e-9 leave no gap. A top axis gives the depth in feet.
    The bars carry gids ``"<host>:hard"`` and ``"<host>:optimal"``, the
    shading ``"gap"``. Saves the figure to ``output_path`` when given and
    returns the matplotlib Figure (the caller closes it).

    Parameters
    ----------
    hosts
        As for :func:`depth_workability_map`; ``None`` means every host type.
    max_depth_m : real scalar, optional
        Right end of the depth axis in metres, finite and > 0
        (``digitalmodel.common.validate.positive``). ``None`` (default) means
        1.1 times the deepest hard-band edge of the listed hosts.
    output_path : str or path-like, optional
    """
    host_list = _hosts(hosts)
    if max_depth_m is None:
        top = 1.1 * max(_DEPTH_LIMITS[h][1] for h in host_list)
    else:
        top = positive("max_depth_m", max_depth_m)
    import matplotlib

    matplotlib.use("Agg")
    import matplotlib.pyplot as plt

    fig, ax = plt.subplots(figsize=(8, 0.6 * len(host_list) + 1.5))
    for lo, hi in _optimal_gaps(host_list, top):
        ax.axvspan(lo, hi, color="#d9d9d9", gid="gap", zorder=0)
    for y, host in enumerate(host_list):
        for (lo, hi), kind, colour, height in (
            (_DEPTH_LIMITS[host], "hard", "#9ecae1", 0.6),
            (_OPTIMAL_DEPTH[host], "optimal", "#1f3a5f", 0.3),
        ):
            (bar,) = ax.barh(y, hi - lo, left=lo, height=height, color=colour, zorder=2)
            bar.set_gid(f"{host.value}:{kind}")
    ax.set_yticks(range(len(host_list)), [h.value for h in host_list])
    ax.invert_yaxis()
    ax.set_xlim(0.0, top)
    ax.set_xlabel("water depth (m)")
    top_ax = ax.secondary_xaxis("top", functions=(lambda m: m * _FT_PER_M, lambda f: f / _FT_PER_M))
    top_ax.set_xlabel("water depth (ft)")
    ax.set_title("Host depth bands: dark optimal, light hard limit, grey no host optimal")
    fig.tight_layout()
    if output_path is not None:
        fig.savefig(output_path, dpi=150)
    return fig


__all__ = [
    "DepthEnvelope",
    "DepthWorkability",
    "depth_cost_schedule_envelope",
    "depth_workability_figure",
    "depth_workability_map",
    "depth_workability_table",
    "uncovered_depths",
]
