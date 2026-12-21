# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Cross-check of digitalmodel annual-maxima EVA against metocean-stats.

This module does not replace any digitalmodel fit. It runs the in-house fits
and the optional metocean-stats 1.2.0 functions on the same record and reports
the relative difference of each return level.

In-house fits:
- ``hydrodynamics.extreme_value.fit_gev`` and ``gev_return_level``: GEV by
  maximum likelihood on calendar-year maxima, annual non-exceedance 1 - 1/T.
- ``marine_ops.jackup_inputs.gumbel_return_levels``: Gumbel by the method of
  moments on the same maxima.

Reference (metocean-stats 1.2.0, ``stats.extreme``):
https://github.com/MET-OM/metocean-stats/blob/3f99e50bf08cbf0ec47370c0a8eee349b0226b85/metocean_stats/stats/extreme.py
- ``return_levels_annual_max(dist="GEV")`` and ``(dist="GUM")``: scipy
  maximum likelihood on calendar-year maxima, exceedance probability 1/T.
- ``return_levels_pot(dist="GP")``: generalised Pareto on declustered peaks
  over a threshold. digitalmodel has no POT fit, so this row is reference only.

Evaluation and the NORA10 cross-check table:
docs/domains/metocean/metocean-stats-evaluation.md
"""

from __future__ import annotations

from collections.abc import Iterable
from typing import Any

import numpy as np
import pandas as pd


def _backend():
    try:
        from metocean_stats.stats import extreme
    except ModuleNotFoundError as exc:
        if exc.name != "metocean_stats":
            raise
        raise ImportError(
            "Install digitalmodel[metocean] for the metocean-stats EVA cross-check"
        ) from exc
    return extreme


def _rel(ours: float | None, ref: float) -> float | None:
    return None if ours is None else (ours - ref) / ref


def crosscheck_annual_maxima_eva(
    series: pd.Series,
    return_periods: Iterable[float] = (50, 100),
    *,
    pot_threshold: float | None = None,
    pot_declustering: str = "48h",
) -> list[dict[str, Any]]:
    """Return levels from digitalmodel and metocean-stats on the same record.

    Args:
        series: Full time series (for example Hs in metres) with a
            DatetimeIndex. Annual maxima are taken per calendar year of the
            index, as both libraries do. The caller supplies complete years;
            partial years bias the maxima low.
        return_periods: Return periods in years, each greater than one.
        pot_threshold: Threshold for the reference-only POT GPD row. None
            skips that row.
        pot_declustering: Minimum separation of POT peaks (pandas offset).

    Returns:
        One row per method and return period with keys ``method``,
        ``return_period``, ``digitalmodel``, ``metocean_stats`` and
        ``relative_difference`` (``(digitalmodel - reference) / reference``;
        None for reference-only rows).

    Raises:
        ValueError: Invalid series or return periods.
        ImportError: The optional metocean-stats backend is unavailable.
    """
    if not isinstance(series, pd.Series) or not isinstance(series.index, pd.DatetimeIndex):
        raise ValueError("series must be a pandas Series with a DatetimeIndex")
    values = series.to_numpy(dtype=float)
    if values.size == 0 or not np.isfinite(values).all():
        raise ValueError("series must be nonempty and finite")
    periods = [float(t) for t in return_periods]
    if not periods or any(not np.isfinite(t) or t <= 1 for t in periods):
        raise ValueError("return periods must be finite and greater than one year")
    annual_maxima = series.groupby(series.index.year).max()
    if len(annual_maxima) < 3:
        raise ValueError("at least three calendar years are required")

    from digitalmodel.hydrodynamics.extreme_value import fit_gev, gev_return_level
    from digitalmodel.marine_ops.jackup_inputs import gumbel_return_levels

    extreme = _backend()
    name = series.name if isinstance(series.name, str) and series.name else "value"
    frame = pd.DataFrame({name: values}, index=series.index)

    gev = fit_gev(annual_maxima.to_numpy())
    ours_gev = [gev_return_level(gev, t) for t in periods]
    gum = gumbel_return_levels(annual_maxima.tolist(), periods)
    ours_gum = [gum["return_levels"][str(t)] for t in periods]

    ref_gev = extreme.return_levels_annual_max(frame, name, dist="GEV", periods=periods)
    ref_gum = extreme.return_levels_annual_max(frame, name, dist="GUM", periods=periods)

    rows: list[dict[str, Any]] = []
    for label, ours, ref in (
        ("AM GEV MLE vs AM GEV MLE", ours_gev, ref_gev["return_levels"].tolist()),
        ("AM Gumbel MoM vs AM Gumbel MLE", ours_gum, ref_gum["return_levels"].tolist()),
    ):
        for t, o, r in zip(periods, ours, ref):
            rows.append({"method": label, "return_period": t, "digitalmodel": float(o),
                         "metocean_stats": float(r), "relative_difference": _rel(float(o), float(r))})

    if pot_threshold is not None:
        ref_pot = extreme.return_levels_pot(frame, name, dist="GP", periods=periods,
                                            threshold=float(pot_threshold), r=pot_declustering)
        for t, r in zip(periods, ref_pot["return_levels"].tolist()):
            rows.append({"method": "POT GPD (reference only)", "return_period": t,
                         "digitalmodel": None, "metocean_stats": float(r),
                         "relative_difference": None})
    return rows
