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

import pandas as pd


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
            DatetimeIndex. Annual maxima are taken per UTC calendar year.
            Naive timestamps mean UTC. The caller supplies complete years;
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
        ValueError: Invalid timestamps, values, periods, non-finite fitted
            levels, or fewer than three declustered POT peaks.
        ImportError: The optional metocean-stats backend is unavailable.
    """
    from digitalmodel.data_systems.metocean_statistics import (
        _dated_frame, _return_periods, _finite_levels,
        annual_maxima_return_levels, pot_return_levels,
    )

    frame = _dated_frame(series, "value")
    periods = _return_periods(return_periods)
    annual_maxima = frame.groupby(frame.index.year)["value"].max()
    if len(annual_maxima) < 3:
        raise ValueError("at least three calendar years are required")

    from digitalmodel.hydrodynamics.extreme_value import fit_gev, gev_return_level
    from digitalmodel.marine_ops.jackup_inputs import gumbel_return_levels

    gev = fit_gev(annual_maxima.to_numpy())
    ours_gev = [gev_return_level(gev, t) for t in periods]
    gum = gumbel_return_levels(annual_maxima.tolist(), periods)
    ours_gum = [gum["return_levels"][str(t)] for t in periods]

    _finite_levels(periods, ours_gev)
    _finite_levels(periods, ours_gum)
    ref_gev = annual_maxima_return_levels(frame["value"], periods, distribution="GEV")
    ref_gum = annual_maxima_return_levels(frame["value"], periods, distribution="GUM")

    rows: list[dict[str, Any]] = []
    for label, ours, ref in (
        ("AM GEV MLE vs AM GEV MLE", ours_gev, [ref_gev[t] for t in periods]),
        ("AM Gumbel MoM vs AM Gumbel MLE", ours_gum, [ref_gum[t] for t in periods]),
    ):
        for t, o, r in zip(periods, ours, ref):
            rows.append({"method": label, "return_period": t, "digitalmodel": float(o),
                         "metocean_stats": float(r), "relative_difference": _rel(float(o), float(r))})

    if pot_threshold is not None:
        ref_pot = pot_return_levels(frame["value"], pot_threshold, periods,
                                    distribution="GP", declustering=pot_declustering)
        for t in periods:
            r = ref_pot[t]
            rows.append({"method": "POT GPD (reference only)", "return_period": t,
                         "digitalmodel": None, "metocean_stats": float(r),
                         "relative_difference": None})
    return rows
