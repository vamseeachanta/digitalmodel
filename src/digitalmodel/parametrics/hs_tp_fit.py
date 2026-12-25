# ABOUTME: Fit the parametric Hs-Tp joint model (3-parameter Weibull Hs, log-normal Tp | Hs) to a record.
# ABOUTME: Output feeds case_spec.parametric_joint_sample; coefficients come from the caller's record (#7287).
"""Hs-Tp joint-model coefficients fitted to a wave record (#7287).

The model is that of :func:`digitalmodel.parametrics.case_spec.parametric_joint_sample`:
Hs from a 3-parameter Weibull and ln Tp normal given Hs, with
``mu(h) = a0 + a1 h**a2`` and ``sigma(h) = b0 + b1 exp(b2 h)``, the conditional
modelling form of Bitner-Gregersen and Haver (1991).

Method (stated so the fit can be repeated):

1. Hs: 3-parameter Weibull by the method of moments (``hs_method="mm"``,
   the default) or by maximum likelihood (``"mle"``), both through
   ``scipy.stats.weibull_min.fit``. A negative location is refused by refitting
   with the location fixed at zero; the diagnostics say which. On a record with
   a lower cut-off the 3-parameter likelihood can drive the location onto the
   smallest sample, so the diagnostics compare model and record quantiles of
   Hs and give the fraction of the record below the fitted location (hours the
   model cannot produce).
2. Tp given Hs: the pairs are grouped in Hs bins of ``bin_width_m`` from zero.
   Each bin with at least ``min_bin_count`` pairs gives the mean Hs, and the
   mean and standard deviation of ln Tp. ``mu(h)`` and ``sigma(h)`` are
   least-squares fits to those bin values, weighted by the square root of
   the bin count (``scipy.optimize.curve_fit``).

The fit describes the record it was given. It is not a design value: extreme
values, directionality and the record's representativeness for a site are
not established by this fit.

:func:`fit_wave_scatter_row` fits the held hourly series behind a
``data/wave_scatter`` row by its id (``HELD_SERIES``). On the NDBC 44008 and
42002 2019-2023 records the model Hs quantiles from 50 % to 99.9 % lie within
5 % of the record's; the 1 % quantile does not (tested). The 2006-2009 Exmouth
record is refused: its sigma(h) fit is not positive at Hs 0.45 m. On the
NDBC 44008 2015-2018 record the same 5 % holds from 50 % up; the fitted median
Tp of its 3.0-3.5 m bin is 3.06 % under the record's (tested).

``months`` fits one season. On the three NDBC rows the winter (12, 1, 2) and
summer (6, 7, 8) fits hold their season's Hs quantiles from 50 % to 99 %
within 5 %. The 44008 2019-2023 winter median is 2.00 m, the summer median
1.02 m, so a pooled fit does not describe either season (tested).
"""

from __future__ import annotations

import math
from pathlib import Path
from typing import Any, Sequence

import numpy as np
from scipy import optimize, stats

from digitalmodel.parametrics.case_spec import CaseSpecError, hs_tp_conditional_quantile

HS_METHODS = {"mm": "method of moments", "mle": "maximum likelihood"}
QUANTILES = (0.01, 0.1, 0.5, 0.9, 0.99, 0.999)
METHOD = (
    "Hs: 3-parameter Weibull, {hs} (scipy.stats.weibull_min.fit); "
    "Tp | Hs: log-normal, mu(h) = a0 + a1 h**a2 and sigma(h) = b0 + b1 exp(b2 h) "
    "fitted to binned mean and standard deviation of ln Tp, weighted by sqrt(count) "
    "(Bitner-Gregersen and Haver (1991) conditional form)"
)
MIN_BINS = 3
MU_EXPONENT_MIN = 1e-3  # keeps h**a2 defined and monotone


def _mu(h, a0, a1, a2):
    return a0 + a1 * np.power(h, a2)


def _sigma(h, b0, b1, b2):
    return b0 + b1 * np.exp(b2 * h)


def _pairs(hs: Sequence[float], tp: Sequence[float]) -> tuple[np.ndarray, np.ndarray]:
    try:
        h = np.asarray(hs, dtype=float)
        t = np.asarray(tp, dtype=float)
    except (TypeError, ValueError):
        raise CaseSpecError("hs and tp must be sequences of numbers") from None
    if h.ndim != 1 or h.shape != t.shape:
        raise CaseSpecError("hs and tp must be one-dimensional and of equal length")
    if not (np.all(np.isfinite(h)) and np.all(np.isfinite(t))):
        raise CaseSpecError("hs and tp must be finite")
    if np.any(h <= 0) or np.any(t <= 0):
        raise CaseSpecError("hs and tp must be positive")
    return h, t


def fit_hs_tp_joint_model(
    hs: Sequence[float], tp: Sequence[float], *, hs_path: str, tp_path: str,
    bin_width_m: float = 0.5, min_bin_count: int = 50, hs_method: str = "mm",
) -> dict[str, Any]:
    """Fit the joint model to paired Hs [m] and Tp [s] samples.

    Returns ``{"model": ..., "diagnostics": ...}``. ``model`` is accepted by
    ``parametric_joint_sample`` and ``hs_tp_conditional_quantile``.
    ``diagnostics`` holds the pair count, the method, the bins used (mean Hs,
    count, mean and standard deviation of ln Tp) and the Hs range of the fit.
    Fewer than three bins with ``min_bin_count`` pairs are refused.
    """
    h, t = _pairs(hs, tp)
    if hs_method not in HS_METHODS:
        raise CaseSpecError(f"hs_method must be one of {sorted(HS_METHODS)}")
    if not (isinstance(bin_width_m, (int, float)) and math.isfinite(bin_width_m)
            and bin_width_m > 0):
        raise CaseSpecError("bin_width_m must be finite and positive")
    if isinstance(min_bin_count, bool) or not isinstance(min_bin_count, int) or min_bin_count < 2:
        raise CaseSpecError("min_bin_count must be an integer of at least 2")

    index = np.floor(h / bin_width_m).astype(int)
    bins = []
    for k in np.unique(index):
        members = index == k
        count = int(members.sum())
        if count < min_bin_count:
            continue
        log_tp = np.log(t[members])
        bins.append({"hs_low_m": float(k * bin_width_m), "hs_high_m": float((k + 1) * bin_width_m),
                     "hs_mean_m": float(h[members].mean()), "count": count,
                     "ln_tp_mean": float(log_tp.mean()), "ln_tp_std": float(log_tp.std(ddof=1))})
    if len(bins) < MIN_BINS:
        raise CaseSpecError(f"{len(bins)} Hs bins hold at least {min_bin_count} pairs; "
                            f"the fit needs {MIN_BINS}")

    fit_method = "MM" if hs_method == "mm" else "MLE"
    shape, location, scale = stats.weibull_min.fit(h, method=fit_method)
    location_fixed = False
    if location < 0:
        shape, location, scale = stats.weibull_min.fit(h, floc=0.0, method=fit_method)
        location_fixed = True
    if not all(math.isfinite(v) for v in (shape, location, scale)) or shape <= 0 or scale <= 0:
        raise CaseSpecError("the Weibull fit of Hs did not give finite positive parameters")

    x = np.array([b["hs_mean_m"] for b in bins])
    weights = 1.0 / np.sqrt([b["count"] for b in bins])
    mean = np.array([b["ln_tp_mean"] for b in bins])
    spread = np.array([b["ln_tp_std"] for b in bins])
    try:
        a, _ = optimize.curve_fit(_mu, x, mean, p0=[float(mean.min()), 0.5, 0.5],
                                  sigma=weights, maxfev=20000, bounds=([-np.inf, -np.inf, MU_EXPONENT_MIN],
                                                         [np.inf, np.inf, 5.0]))
        b, _ = optimize.curve_fit(_sigma, x, spread, p0=[float(spread.min()), 0.1, -0.5],
                                  sigma=weights, maxfev=20000, bounds=([-np.inf, -np.inf, -10.0],
                                                         [np.inf, np.inf, 10.0]))
    except (RuntimeError, ValueError) as error:
        raise CaseSpecError(f"conditional ln Tp fit did not converge: {error}") from None

    model = {
        "hs_path": hs_path, "tp_path": tp_path,
        "hs": {"distribution": "weibull_3p", "scale": float(scale), "shape": float(shape),
               "location": float(location)},
        "tp_given_hs": {"distribution": "lognormal", "mu": [float(v) for v in a],
                        "sigma": [float(v) for v in b]},
    }
    hs_range = [float(h.min()), float(h.max())]
    for value in hs_range:
        if _sigma(value, *b) <= 0:
            raise CaseSpecError(f"fitted sigma is not positive at Hs {value:g} m")
    hs_tp_conditional_quantile(model, 0.5, 0.5)  # the sampler accepts the model
    quantiles = [{"probability": u, "record_m": float(np.quantile(h, u)),
                  "model_m": hs_tp_conditional_quantile(model, u, 0.5)[0]} for u in QUANTILES]
    for item in bins:
        item["ln_tp_mean_residual"] = float(_mu(item["hs_mean_m"], *a) - item["ln_tp_mean"])
        item["ln_tp_std_residual"] = float(_sigma(item["hs_mean_m"], *b) - item["ln_tp_std"])
    return {"model": model, "diagnostics": {
        "n_pairs": int(h.size), "method": METHOD.format(hs=HS_METHODS[hs_method]),
        "hs_method": hs_method, "weibull_location_fixed_at_zero": location_fixed,
        "fraction_below_location": float(np.mean(h < location)),
        "hs_quantiles": quantiles,
        # a2 on its lower bound: mu(h) is then close to a log law, c0 + c1 ln h.
        "mu_exponent_at_lower_bound": bool(a[2] <= MU_EXPONENT_MIN * 1.01),
        "bin_width_m": float(bin_width_m), "min_bin_count": min_bin_count,
        "bins": bins, "hs_range_m": hs_range,
        "conditional_fit_hs_range_m": [float(x.min()), float(x.max())],
        "not_established": [
            "extreme values: the body fit is not an extreme-value analysis",
            "wave direction and season: the fit pools all directions and months",
            "Tp beyond the binned Hs range: mu and sigma are extrapolated there",
        ],
    }}


def _months(months: Sequence[int] | None) -> list[int] | None:
    if months is None:
        return None
    if isinstance(months, (str, bytes)):
        raise CaseSpecError("months must be a sequence of calendar months 1 to 12")
    try:
        values = list(months)
    except TypeError:
        raise CaseSpecError("months must be a sequence of calendar months 1 to 12") from None
    if (not values or any(isinstance(m, bool) or not isinstance(m, int) or not 1 <= m <= 12
                          for m in values) or len(set(values)) != len(values)):
        raise CaseSpecError("months must be distinct integers 1 to 12, at least one")
    return sorted(values)


def fit_hs_tp_record(path: str | Path, *, hs_path: str, tp_path: str,
                     bin_width_m: float = 0.5, min_bin_count: int = 50,
                     hs_method: str = "mm",
                     months: Sequence[int] | None = None) -> dict[str, Any]:
    """Fit the joint model to an hourly record read by ``wave_scatter.read_hourly``.

    Hours missing Hs or Tp are skipped; ``diagnostics.source`` names the file.
    ``months`` (calendar months 1 to 12 of ``time_utc``, UTC) restricts the fit
    to a season, for example ``(12, 1, 2)``; ``diagnostics.months`` names them
    and ``diagnostics.n_pairs_all_months`` counts the pairs of every month.
    """
    from digitalmodel.data_systems import wave_scatter

    season = _months(months)
    rows = wave_scatter.read_hourly(path)
    every = [r for r in rows if r["hs_m"] is not None and r["tp_s"] is not None]
    pairs = [(r["hs_m"], r["tp_s"]) for r in every
             if season is None or r["time_utc"].month in season]
    if not pairs:
        raise CaseSpecError(f"{path}: no hour holds both Hs and Tp"
                            + ("" if season is None else f" in months {season}"))
    hs, tp = zip(*pairs)
    fit = fit_hs_tp_joint_model(hs, tp, hs_path=hs_path, tp_path=tp_path,
                                bin_width_m=bin_width_m, min_bin_count=min_bin_count,
                                hs_method=hs_method)
    diag = fit["diagnostics"]
    diag.update(source=Path(path).as_posix(), hours_in_file=len(rows),
                n_pairs_all_months=len(every), months=season or list(range(1, 13)))
    if season is not None:
        names = ", ".join(str(m) for m in season)
        diag["not_established"] = [
            "wave direction: the fit pools all directions"
            if item.startswith("wave direction and season") else item
            for item in diag["not_established"]
        ] + [f"season: months {names} only; the fit does not describe the other months, "
             "and year-to-year variation within the season is pooled"]
    return fit


# Hourly series held behind the ``data/wave_scatter`` rows, by row id. Each is
# read by ``wave_scatter.read_hourly``; a row without a held series is absent.
HELD_SERIES = {
    "ndbc-44008-2023": "NDBC_44008_2023",
    "dotwa-rottnest-island-02-2005-2010": "DOTWA_ROTTNEST_02",
    "dotwa-exmouth-2006-2009": "DOTWA_EXMOUTH",
    "dotwa-cape-naturaliste-02-2011-2020": "DOTWA_CAPE_NATURALISTE_02",
    "ndbc-44008-2019-2023": "NDBC_44008_2019_2023",
    "ndbc-42002-2019-2023": "NDBC_42002_2019_2023",
    "ndbc-44008-2015-2018": "NDBC_44008_2015_2018",
}


def fit_wave_scatter_row(row_id: str, *, hs_path: str, tp_path: str,
                         bin_width_m: float = 0.5, min_bin_count: int = 50,
                         hs_method: str = "mm",
                         months: Sequence[int] | None = None) -> dict[str, Any]:
    """Fit the joint model to the held hourly series of a ``data/wave_scatter`` row.

    ``diagnostics`` also names the row, its ``citation_id`` and its
    ``period_basis`` (NDBC rows use DPD, the dominant period; DoT WA rows use
    the spectral peak period), because the fitted Tp is of that kind. The pair
    count of every month must equal the row's ``record.valid_hours``;
    ``months`` selects a season as in :func:`fit_hs_tp_record`.

    Raises:
        CaseSpecError: unknown row, a series that disagrees with its row, or a
            fit refused by :func:`fit_hs_tp_joint_model`.
    """
    from digitalmodel.data_systems import wave_scatter

    if row_id not in HELD_SERIES:
        raise CaseSpecError(f"{row_id!r}: no held hourly series; known rows: {sorted(HELD_SERIES)}")
    row = wave_scatter.scatter_row(row_id)
    fit = fit_hs_tp_record(getattr(wave_scatter, HELD_SERIES[row_id]), hs_path=hs_path,
                           tp_path=tp_path, bin_width_m=bin_width_m,
                           min_bin_count=min_bin_count, hs_method=hs_method,
                           months=months)
    diag = fit["diagnostics"]
    if diag["n_pairs_all_months"] != row["record"]["valid_hours"]:
        raise CaseSpecError(f"{row_id}: {diag['n_pairs_all_months']} pairs in the series, "
                            f"{row['record']['valid_hours']} valid hours in the row")
    diag.update(row_id=row_id, citation_id=row["citation_id"], period_basis=row["period_basis"])
    return fit
