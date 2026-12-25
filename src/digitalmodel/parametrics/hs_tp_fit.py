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
1b. ``lower_tail="lognormal"``: the Weibull misfits the lower tail (the 1 %
   quantile by 25 % to 47 % on the NDBC rows). Below the join Hs the marginal
   is then a lognormal, ``ln Hs = ln_mu + ln_sigma z``, fitted by least squares
   on probability paper to the lower half of the sorted record (plotting
   position ``(i - 0.5)/n``, z its standard normal quantile). The join
   ``join_m`` is the lowest Hs above the Weibull location where the lognormal
   and Weibull distribution functions are equal, so the distribution function
   is continuous there and the density is not. Above the join the Weibull is
   unchanged. The form follows the lognormal body and Weibull tail of Haver
   (1985, Applied Ocean Research 7(2), 85-92), without his density
   continuity. On the three NDBC 5-year and 4-year rows the 1 % quantile is
   then within 7 % of the record's and the 10 % quantile within 5 % (tested).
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

``sectors`` fits one or more 30-degree mean-wave-direction sectors of a row
with a held ``*_hourly_mwd.csv`` series (``HELD_DIRECTION``). A sector is named
by its centre, 0 to 330 degrees, and holds directions as
``wave_scatter.count_direction_table`` counts them, so the pair count of a
sector equals that sector's column of the row's committed ``wave_direction``
table (tested). The direction is where the waves come from, measured clockwise
from true north. A sector fit is of the hours in that sector only; the
directional distribution of extremes is not established by it.
"""

from __future__ import annotations

import math
from pathlib import Path
from typing import Any, Sequence

import numpy as np
from scipy import optimize, stats

from digitalmodel.parametrics.case_spec import CaseSpecError, hs_tp_conditional_quantile

HS_METHODS = {"mm": "method of moments", "mle": "maximum likelihood"}
LOWER_TAILS = ("weibull", "lognormal")
BODY_PROBABILITY = 0.5  # the lognormal body is fitted to the lower half of the record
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
    lower_tail: str = "weibull",
) -> dict[str, Any]:
    """Fit the joint model to paired Hs [m] and Tp [s] samples.

    Returns ``{"model": ..., "diagnostics": ...}``. ``model`` is accepted by
    ``parametric_joint_sample`` and ``hs_tp_conditional_quantile``.
    ``diagnostics`` holds the pair count, the method, the bins used (mean Hs,
    count, mean and standard deviation of ln Tp) and the Hs range of the fit.
    Fewer than three bins with ``min_bin_count`` pairs are refused.

    ``lower_tail="lognormal"`` gives the ``lognormal_weibull_3p`` Hs marginal
    (see the module docstring, step 1b); the Weibull and the conditional Tp
    fit are unchanged.
    """
    if lower_tail not in LOWER_TAILS:
        raise CaseSpecError(f"lower_tail must be one of {list(LOWER_TAILS)}")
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
    join_probability = None
    if lower_tail == "lognormal":
        model["hs"] = _lognormal_body(h, model["hs"])
        join_probability = float(stats.norm.cdf(
            (math.log(model["hs"]["join_m"]) - model["hs"]["ln_mu"]) / model["hs"]["ln_sigma"]))
    hs_range = [float(h.min()), float(h.max())]
    for value in hs_range:
        if _sigma(value, *b) <= 0:
            raise CaseSpecError(f"fitted sigma is not positive at Hs {value:g} m")
    # The lognormal reaches below the record minimum; sigma(h) is monotone, so
    # positive at 0 and at the record maximum means positive between them.
    if lower_tail == "lognormal" and _sigma(0.0, *b) <= 0:
        raise CaseSpecError("fitted sigma is not positive at Hs 0 m, which the lognormal "
                            "lower tail reaches")
    hs_tp_conditional_quantile(model, 0.5, 0.5)  # the sampler accepts the model
    quantiles = [{"probability": u, "record_m": float(np.quantile(h, u)),
                  "model_m": hs_tp_conditional_quantile(model, u, 0.5)[0]} for u in QUANTILES]
    for item in bins:
        item["ln_tp_mean_residual"] = float(_mu(item["hs_mean_m"], *a) - item["ln_tp_mean"])
        item["ln_tp_std_residual"] = float(_sigma(item["hs_mean_m"], *b) - item["ln_tp_std"])
    return {"model": model, "diagnostics": {
        "n_pairs": int(h.size), "method": METHOD.format(hs=HS_METHODS[hs_method]),
        "hs_method": hs_method, "weibull_location_fixed_at_zero": location_fixed,
        "lower_tail": lower_tail, "join_probability": join_probability,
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
        ] + ([
            "lower tail: lognormal below the join, fitted to the lower half of the record; "
            "the density is not continuous at the join"
        ] if lower_tail == "lognormal" else []),
    }}


def _lognormal_body(h: np.ndarray, weibull: dict[str, Any]) -> dict[str, Any]:
    """The ``lognormal_weibull_3p`` Hs marginal from a sample and its Weibull fit."""
    x = np.sort(h)
    p = (np.arange(1, x.size + 1) - 0.5) / x.size
    lower = p <= BODY_PROBABILITY
    if int(lower.sum()) < 2 or np.ptp(x[lower]) == 0:
        raise CaseSpecError("the lower half of the record does not define a lognormal body")
    ln_sigma, ln_mu = np.polyfit(stats.norm.ppf(p[lower]), np.log(x[lower]), 1)
    if not (math.isfinite(ln_sigma) and ln_sigma > 0 and math.isfinite(ln_mu)):
        raise CaseSpecError("the lognormal body fit of Hs did not give a positive ln_sigma")
    shape, location, scale = weibull["shape"], weibull["location"], weibull["scale"]

    def gap(value: float) -> float:
        return (stats.norm.cdf((math.log(value) - ln_mu) / ln_sigma)
                + math.expm1(-((value - location) / scale) ** shape))

    # The lowest crossing above the Weibull location, searched up to the record
    # median on a grid of record quantiles and refined by brentq.
    grid = np.unique(np.quantile(x, np.linspace(0.001, BODY_PROBABILITY, 500)))
    grid = grid[grid > location]
    values = [gap(float(v)) for v in grid]
    for left, right, f_left, f_right in zip(grid[:-1], grid[1:], values[:-1], values[1:]):
        if f_left == 0.0 or f_left * f_right < 0:
            join = left if f_left == 0.0 else optimize.brentq(gap, float(left), float(right),
                                                               xtol=1e-12, rtol=1e-14)
            break
    else:
        raise CaseSpecError("the lognormal body and the Weibull do not cross between the "
                            "Weibull location and the record median")
    return {"distribution": "lognormal_weibull_3p", "scale": scale, "shape": shape,
            "location": location, "ln_mu": float(ln_mu), "ln_sigma": float(ln_sigma),
            "join_m": float(join)}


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


def _sectors(sectors: Sequence[float] | None) -> list[float] | None:
    from digitalmodel.data_systems.wave_scatter import DIRECTION_SECTOR_WIDTH_DEG as width

    if sectors is None:
        return None
    message = (f"sectors must be distinct sector centres, multiples of {width:g} degrees "
               f"from 0 to {360 - width:g}, at least one")
    if isinstance(sectors, (str, bytes)):
        raise CaseSpecError(message)
    try:
        values = list(sectors)
    except TypeError:
        raise CaseSpecError(message) from None
    centres = [width * k for k in range(round(360.0 / width))]
    if (not values or len(set(values)) != len(values)
            or any(isinstance(v, bool) or not isinstance(v, (int, float)) or v not in centres
                   for v in values)):
        raise CaseSpecError(message)
    return sorted(float(v) for v in values)


def _sector_of(deg: float) -> float:
    from digitalmodel.data_systems.wave_scatter import DIRECTION_SECTOR_WIDTH_DEG as width

    # The rule of wave_scatter.count_direction_table.
    return width * int(((deg + width / 2.0) % 360.0) // width)


def fit_hs_tp_record(path: str | Path, *, hs_path: str, tp_path: str,
                     bin_width_m: float = 0.5, min_bin_count: int = 50,
                     hs_method: str = "mm",
                     months: Sequence[int] | None = None,
                     direction_path: str | Path | None = None,
                     sectors: Sequence[float] | None = None,
                     lower_tail: str = "weibull") -> dict[str, Any]:
    """Fit the joint model to an hourly record read by ``wave_scatter.read_hourly``.

    Hours missing Hs or Tp are skipped; ``diagnostics.source`` names the file.
    ``months`` (calendar months 1 to 12 of ``time_utc``, UTC) restricts the fit
    to a season, for example ``(12, 1, 2)``; ``diagnostics.months`` names them
    and ``diagnostics.n_pairs_all_months`` counts the pairs of every month.

    ``sectors`` (centres of 30-degree mean-wave-direction sectors, degrees
    from true north, waves coming from) restricts the fit to the hours whose
    MWD in ``direction_path`` (read by ``wave_scatter.read_hourly_direction``,
    the same hours as ``path``) falls in those sectors. Hours without MWD are
    left out of a sector fit and counted in
    ``diagnostics.missing_direction_hours``.
    """
    from digitalmodel.data_systems import wave_scatter

    season = _months(months)
    heading = _sectors(sectors)
    if heading is not None and direction_path is None:
        raise CaseSpecError("sectors need a direction_path holding hourly MWD")
    rows = wave_scatter.read_hourly(path)
    every = [r for r in rows if r["hs_m"] is not None and r["tp_s"] is not None]
    direction: dict[Any, float | None] = {}
    if heading is not None:
        direction_rows = wave_scatter.read_hourly_direction(direction_path)
        if [r["time_utc"] for r in rows] != [r["time_utc"] for r in direction_rows]:
            raise CaseSpecError(f"{direction_path}: direction file hours differ from {path}")
        direction = {r["time_utc"]: r["mwd_deg"] for r in direction_rows}
    missing = sum(1 for r in every if heading is not None and direction[r["time_utc"]] is None)
    pairs = [(r["hs_m"], r["tp_s"]) for r in every
             if (season is None or r["time_utc"].month in season)
             and (heading is None or (direction[r["time_utc"]] is not None
                                      and _sector_of(direction[r["time_utc"]]) in heading))]
    if not pairs:
        raise CaseSpecError(f"{path}: no hour holds both Hs and Tp"
                            + ("" if season is None else f" in months {season}")
                            + ("" if heading is None else f" in sectors {heading}"))
    hs, tp = zip(*pairs)
    fit = fit_hs_tp_joint_model(hs, tp, hs_path=hs_path, tp_path=tp_path,
                                bin_width_m=bin_width_m, min_bin_count=min_bin_count,
                                hs_method=hs_method, lower_tail=lower_tail)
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
    if heading is not None:
        names = ", ".join(f"{v:g}" for v in heading)
        diag.update(direction_source=Path(direction_path).as_posix(), sectors_deg=heading,
                    direction_basis="mean_wave_direction_mwd_from_true_north",
                    missing_direction_hours=missing)
        diag["not_established"] = [
            item for item in (
                "season: the fit pools all months"
                if item.startswith("wave direction and season") else item
                for item in diag["not_established"]
            ) if not item.startswith("wave direction")
        ] + [f"direction: sectors centred on {names} degrees only (MWD, the mean "
             "direction of the whole sea state, not of swell or wind sea apart); "
             "the fit does not describe the other sectors"]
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


# Hourly mean-wave-direction series held behind the rows with a
# ``wave_direction`` table, by row id. Read by ``wave_scatter.read_hourly_direction``.
HELD_DIRECTION = {
    "ndbc-44008-2019-2023": "NDBC_44008_2019_2023_MWD",
    "ndbc-42002-2019-2023": "NDBC_42002_2019_2023_MWD",
    "ndbc-44008-2015-2018": "NDBC_44008_2015_2018_MWD",
}


def fit_wave_scatter_row(row_id: str, *, hs_path: str, tp_path: str,
                         bin_width_m: float = 0.5, min_bin_count: int = 50,
                         hs_method: str = "mm",
                         months: Sequence[int] | None = None,
                         sectors: Sequence[float] | None = None,
                         lower_tail: str = "weibull") -> dict[str, Any]:
    """Fit the joint model to the held hourly series of a ``data/wave_scatter`` row.

    ``diagnostics`` also names the row, its ``citation_id`` and its
    ``period_basis`` (NDBC rows use DPD, the dominant period; DoT WA rows use
    the spectral peak period), because the fitted Tp is of that kind. The pair
    count of every month must equal the row's ``record.valid_hours``;
    ``months`` selects a season as in :func:`fit_hs_tp_record`. ``sectors``
    selects direction sectors from the row's held MWD series
    (``HELD_DIRECTION``); a row without one is refused.

    Raises:
        CaseSpecError: unknown row, a series that disagrees with its row, or a
            fit refused by :func:`fit_hs_tp_joint_model`.
    """
    from digitalmodel.data_systems import wave_scatter

    if row_id not in HELD_SERIES:
        raise CaseSpecError(f"{row_id!r}: no held hourly series; known rows: {sorted(HELD_SERIES)}")
    if sectors is not None and row_id not in HELD_DIRECTION:
        raise CaseSpecError(f"{row_id!r}: no held hourly direction series; rows with one: "
                            f"{sorted(HELD_DIRECTION)}")
    row = wave_scatter.scatter_row(row_id)
    direction_path = (getattr(wave_scatter, HELD_DIRECTION[row_id])
                      if sectors is not None else None)
    fit = fit_hs_tp_record(getattr(wave_scatter, HELD_SERIES[row_id]), hs_path=hs_path,
                           tp_path=tp_path, bin_width_m=bin_width_m,
                           min_bin_count=min_bin_count, hs_method=hs_method,
                           months=months, direction_path=direction_path, sectors=sectors,
                           lower_tail=lower_tail)
    diag = fit["diagnostics"]
    if diag["n_pairs_all_months"] != row["record"]["valid_hours"]:
        raise CaseSpecError(f"{row_id}: {diag['n_pairs_all_months']} pairs in the series, "
                            f"{row['record']['valid_hours']} valid hours in the row")
    diag.update(row_id=row_id, citation_id=row["citation_id"], period_basis=row["period_basis"])
    return fit
