# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Forecast surface vs a reference surface, error by lead time (#1357).

The harness takes any reference free-surface record at one point (for example
a HOS-Ocean run of the same sea, exported as eta(t)) and reports how far the
linear ``surface_elevation`` forecast drifts from it as lead time grows. No
reference solver ships here; the caller brings the reference record.
"""

from __future__ import annotations

from typing import Dict

import numpy as np

from digitalmodel.common.validate import finite, finite_values, non_negative

from .models import WaveForecast
from .wave_forecast import surface_elevation


def error_vs_lead(
    forecast: WaveForecast, reference, x, y, t, *, lead_edges,
) -> Dict[str, np.ndarray]:
    """Normalized RMS forecast error per lead-time bin at point (x, y).

    Inputs: ``x``, ``y`` finite real scalars (m); ``t`` a 1-D array of finite
    times (s), none earlier than ``forecast.origin_time``; ``reference`` finite
    surface elevations (m), same shape as ``t``; ``lead_edges`` at least two
    finite, non-negative, strictly increasing lead times (s). Booleans, NaN,
    masked entries, None, complex, time types and text are refused, and so
    is a component whose amplitude, phase or heading is not a finite number.

    Lead is ``t - origin_time``; bin ``i`` holds leads in
    ``[edges[i], edges[i+1])`` (the last bin also takes its upper edge).
    ``nrmse = rms(forecast - reference) / sqrt(m0)``, with
    ``m0 = sum(0.5 a_i^2)`` the forecast variance; an empty bin gives NaN.
    ``inside_horizon`` is True where the bin's upper edge is within
    ``forecast.horizon``.

    Returns a dict of arrays: ``lead`` (bin centres, s), ``nrmse``,
    ``count`` (samples per bin) and ``inside_horizon``.
    """
    x = finite("x", x)
    y = finite("y", y)
    t = finite_values("t", t)
    if t.ndim != 1:
        raise ValueError("t must be a 1-D array of times")
    ref = finite_values("reference", reference)
    if ref.shape != t.shape:
        raise ValueError(f"reference shape {ref.shape} must match t shape {t.shape}")
    edges = finite_values("lead_edges", lead_edges)
    if edges.ndim != 1 or edges.size < 2:
        raise ValueError("lead_edges must hold at least two values")
    if edges[0] < 0 or np.any(np.diff(edges) <= 0):
        raise ValueError("lead_edges must be non-negative and strictly increasing")
    origin = finite("forecast.origin_time", forecast.origin_time)
    horizon = non_negative("forecast.horizon", forecast.horizon)
    lead = t - origin
    if np.any(lead < 0):
        raise ValueError("t must not be earlier than forecast.origin_time")
    # F20 (#7107): a NaN phase or heading, an infinite amplitude or a boolean one gave
    # NaN (or a silent 1 m) in a bin with samples, which reads like an empty bin.
    amplitudes = []
    for i, c in enumerate(forecast.components):
        amplitudes.append(finite(f"forecast.components[{i}].amplitude", c.amplitude))
        finite(f"forecast.components[{i}].phase", c.phase)
        finite(f"forecast.components[{i}].heading", c.heading)
    m0 = float(sum(0.5 * a**2 for a in amplitudes))
    if not m0 > 0:
        raise ValueError("forecast has no wave energy to normalize by")

    err = surface_elevation(forecast, x, y, t) - ref
    n_bins = edges.size - 1
    idx = np.searchsorted(edges, lead, side="right") - 1
    idx[lead == edges[-1]] = n_bins - 1
    nrmse = np.full(n_bins, np.nan)
    count = np.zeros(n_bins, dtype=int)
    for i in range(n_bins):
        sel = idx == i
        count[i] = int(sel.sum())
        if count[i]:
            nrmse[i] = float(np.sqrt(np.mean(err[sel] ** 2) / m0))
    return {
        "lead": 0.5 * (edges[:-1] + edges[1:]),
        "nrmse": nrmse,
        "count": count,
        "inside_horizon": edges[1:] <= horizon,
    }
