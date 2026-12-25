"""Drilling riser operability calculations — RAO-based limits, scatter analysis.

Implements operability envelope analysis per 2H-TNE-0050-03 §5.2,
RAO-based significant wave height limits, and watch circle calculations.
"""

from __future__ import annotations

import math

from digitalmodel.common.limits import within_limit
from digitalmodel.common import validate as _v


def significant_wave_height_limit(
    rao_amplitude: float,
    allowable_motion_m: float,
) -> float:
    """Calculate limiting significant wave height from RAO and motion limit.

    Hs_limit = allowable_motion / RAO_amplitude

    Per 2H-TNE-0050-03 §5.2 operating envelope analysis.

    Parameters
    ----------
    rao_amplitude : float
        Response amplitude operator at critical period [m/m].
    allowable_motion_m : float
        Maximum allowable motion amplitude [m].

    Returns
    -------
    float
        Limiting significant wave height [m].
    """
    rao = _v.positive("rao_amplitude", rao_amplitude)
    allowable = _v.non_negative("allowable_motion_m", allowable_motion_m)
    return _finite_result("significant wave height limit", allowable / rao)


_EMPTY_SCATTER = "hs_scatter must hold at least one sea state: an empty scatter is not established (F30)"


def operability_fraction(
    hs_scatter: list[float],
    hs_limit: float,
) -> float:
    """Calculate fraction of sea states within operability limit.

    Counts sea states with Hs <= Hs_limit divided by total.

    Parameters
    ----------
    hs_scatter : list[float]
        Significant wave heights from scatter diagram [m].
    hs_limit : float
        Limiting significant wave height [m].

    Returns
    -------
    float
        Operability fraction [0-1]. Every entry counts once; occurrence
        probabilities are not applied.

    Raises
    ------
    ValueError
        For a NaN, infinite, negative or boolean entry (F28), and for an
        empty scatter, whose fraction is not established (F30).
    """
    limit = _v.non_negative("hs_limit", hs_limit)
    if isinstance(hs_scatter, (list, tuple)) and len(hs_scatter) == 0:
        raise ValueError(_EMPTY_SCATTER)
    if isinstance(hs_scatter, (list, tuple)) and any(isinstance(hs, bool) for hs in hs_scatter):
        raise ValueError("hs_scatter must not hold a boolean")
    values = _v.non_negative_values("hs_scatter", hs_scatter).ravel()
    if values.size == 0:
        raise ValueError(_EMPTY_SCATTER)
    count_operable = sum(1 for hs in values if within_limit(float(hs), limit))
    return count_operable / values.size


def watch_circle_radius_m(
    offset_pct: float,
    water_depth_m: float,
) -> float:
    """Calculate allowable watch circle radius.

    radius = (offset_pct / 100) * water_depth

    Parameters
    ----------
    offset_pct : float
        Allowable offset as percentage of water depth [%].
    water_depth_m : float
        Water depth [m].

    Returns
    -------
    float
        Watch circle radius [m].
    """
    offset = _v.non_negative("offset_pct", offset_pct)
    depth = _v.non_negative("water_depth_m", water_depth_m)
    return _finite_result("watch circle radius", (offset / 100.0) * depth)


def _finite_result(name: str, value: float) -> float:
    """Refuse a result that left the float range (F29)."""
    if not math.isfinite(value):
        raise ValueError(f"{name} is not finite for these inputs, got {value!r}")
    return value
