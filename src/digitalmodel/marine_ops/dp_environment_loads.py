"""Environment loads per heading for the DP capability polar (third slice of #3929).

Builds the ``scaled_load`` and ``fixed_load`` callables that
``dp_capability.capability_polar`` takes, from caller-supplied coefficient
tables. A table gives body-frame (Fx kN, Fy kN, Mz kN m) per unit of its
driver at a list of environment headings; between the listed headings each
component is interpolated linearly, and the table wraps at 360 deg (the
last listed heading is joined to the first).

Combination rule (``environment_loads``): wind, current and wave drift act
from the same heading (collinear environment). Wind load per (m/s)^2 is the
scaled load, so the capability level is the squared wind speed. The fixed
load is the current table times the squared current speed plus the drift
table times the squared significant wave height (drift coefficients per m^2
of Hs). The quadratic scaling of each driver is the stated model of this
slice; no coefficient values are assumed here.
"""

from __future__ import annotations

from collections.abc import Callable, Sequence

import numpy as np

from digitalmodel.common.validate import finite, finite_values, non_negative

__all__ = ["coefficient_load", "combined_load", "environment_loads"]

Load = Callable[[float], tuple[float, float, float]]


def coefficient_load(headings_deg: Sequence[float], coefficients: Sequence[Sequence[float]],
                     factor: float = 1.0) -> Load:
    """Load function interpolated from a coefficient table, times ``factor``.

    Accepted input: ``headings_deg`` at least two finite real values,
    strictly increasing, within [0, 360); ``coefficients`` finite real
    values of shape (len(headings_deg), 3), one (Fx, Fy, Mz) row per
    heading; ``factor`` a finite real >= 0. The returned function takes a
    finite real heading in degrees (any value; it is read modulo 360).
    """
    headings = finite_values("headings_deg", headings_deg)
    table = finite_values("coefficients", coefficients)
    factor = non_negative("factor", factor)
    if headings.ndim != 1 or headings.size < 2:
        raise ValueError("headings_deg must be a list of at least two headings")
    if headings[0] < 0.0 or headings[-1] >= 360.0 or np.any(np.diff(headings) <= 0.0):
        raise ValueError("headings_deg must increase strictly within [0, 360)")
    if table.shape != (headings.size, 3):
        raise ValueError(f"coefficients must have shape ({headings.size}, 3), got {table.shape}")
    table = table * factor
    headings = headings.copy()

    def load(heading_deg: float) -> tuple[float, float, float]:
        h = finite("heading_deg", heading_deg) % 360.0
        return tuple(float(np.interp(h, headings, table[:, k], period=360.0)) for k in range(3))

    return load


def combined_load(*loads: Load) -> Load:
    """Sum of load functions, component by component (at least one)."""
    if not loads:
        raise ValueError("at least one load is required")
    if not all(callable(f) for f in loads):
        raise TypeError("each load must be callable")

    def load(heading_deg: float) -> tuple[float, float, float]:
        total = np.zeros(3)
        for f in loads:
            total += finite_values("load", f(heading_deg)).reshape(3)
        return tuple(float(v) for v in total)

    return load


def environment_loads(headings_deg: Sequence[float], wind: Sequence[Sequence[float]],
                      current: Sequence[Sequence[float]] | None = None,
                      drift: Sequence[Sequence[float]] | None = None, *,
                      current_speed_m_s: float = 0.0,
                      hs_m: float = 0.0) -> tuple[Load, Load]:
    """``(scaled_load, fixed_load)`` for ``capability_polar`` (collinear rule).

    Accepted input: tables as in ``coefficient_load`` on the shared
    ``headings_deg``. ``wind`` per (m/s)^2, ``current`` per (m/s)^2 and
    ``drift`` per m^2 of Hs, each in kN and kN m. ``current_speed_m_s`` and
    ``hs_m`` finite reals >= 0. A missing ``current`` or ``drift`` table
    adds no load and then its driver must be 0.
    """
    current_speed_m_s = non_negative("current_speed_m_s", current_speed_m_s)
    hs_m = non_negative("hs_m", hs_m)
    scaled = coefficient_load(headings_deg, wind)
    zero = np.zeros((finite_values("headings_deg", headings_deg).size, 3))
    parts = []
    for name, table, driver in (("current", current, current_speed_m_s), ("drift", drift, hs_m)):
        if table is None and driver > 0.0:
            raise ValueError(f"a nonzero {name} driver needs a {name} table")
        parts.append(coefficient_load(headings_deg, zero if table is None else table,
                                      driver ** 2))
    return scaled, combined_load(*parts)
