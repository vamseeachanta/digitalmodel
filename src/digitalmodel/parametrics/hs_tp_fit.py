# ABOUTME: Fit the parametric Hs-Tp joint model (3-parameter Weibull Hs, log-normal Tp | Hs) to a record.
# ABOUTME: Output feeds case_spec.parametric_joint_sample; coefficients come from the caller's record (#7287).
"""Hs-Tp joint-model coefficients fitted to a wave record (#7287).

The model is that of :func:`digitalmodel.parametrics.case_spec.parametric_joint_sample`:
Hs from a 3-parameter Weibull and ln Tp normal given Hs, with
``mu(h) = a0 + a1 h**a2`` and ``sigma(h) = b0 + b1 exp(b2 h)`` (form attributed
to Bitner-Gregersen and Haver (1991), Proceedings of the First International
Offshore and Polar Engineering Conference, Edinburgh; assumed: the publisher's
text was not seen).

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
42002 2019-2023 records and NDBC 44008 2015-2018 the model Hs quantiles at
50 %, 90 %, 99 % and 99.9 % lie within 5 % of the record's. The 1 % quantile
falls outside that tolerance. For 44008 in 2015-2018 the fitted median Tp
in the 3.0-3.5 m bin is 3.05 % below the geometric mean of the recorded periods.
The 2006-2009 Exmouth record is refused because its sigma(h) fit is not
positive at Hs 0.45 m.

``months`` fits one season. On the three NDBC rows the winter (12, 1, 2) and
summer (6, 7, 8) fits hold their season's Hs quantiles at 50 %, 90 % and 99 %
within 5 %. The 44008 2019-2023 winter median is 2.00 m, the summer median
1.02 m, so a pooled fit does not describe either season (tested).

``sectors`` fits one or more 30-degree mean-wave-direction sectors of a row
with a held ``*_hourly_mwd.csv`` series (``HELD_DIRECTION``). A sector is named
by its centre, 0 to 330 degrees, and holds directions as
``wave_scatter.count_direction_table`` counts them, so the pair count of a
sector equals that sector's column of the row's committed ``wave_direction``
table (tested). NDBC MWD gives the direction waves at the dominant wave
period (DPD) come from, measured clockwise from true north. A sector fit
covers only that sector. The directional distribution of extremes is not
established by it.

``lower_tail_join_probability`` p replaces the Weibull below its quantile at p
with a log-normal tail joined there: ``Hs(u) = eta exp(s (Phi^-1(u) - Phi^-1(p)))``,
eta the Weibull quantile at p. The slope s is the least-squares fit through
the origin of ``ln(record quantile / eta)`` on ``Phi^-1(u) - Phi^-1(p)`` at
u = 0.005, 0.010, ... below p (``lower_tail_slope="record"``, the default).
The distribution function is continuous at eta. Density continuity is
not guaranteed. The diagnostic
``lower_tail.density_ratio_at_join`` gives the tail density just below eta
over the Weibull density just above it. ``lower_tail_slope="density"`` sets
instead ``s = phi(Phi^-1(p)) / (eta f_W(eta))``, f_W the Weibull density, so
the density is continuous at eta too; the tail is then not fitted to the
record quantiles below p. A log-normal lower body joined to a Weibull upper tail is
the hybrid form of Haver (1985), Applied Ocean Research 7(2), 85-92; the
anchored slope fit is this module's own and not from that paper. With p = 0.5
the relative errors in the 1 % Hs quantile for NDBC 44008 and 42002 in
2019-2023 change from +25.5 % and +47.0 % to -7.5 % and -5.4 % with the record
slope. Quantiles at and above p are those of the Weibull (tested).
"""

from __future__ import annotations

import math
from pathlib import Path
from typing import Any, Sequence

import numpy as np
from scipy import optimize, stats

from digitalmodel.common import validate
from digitalmodel.parametrics.case_spec import CaseSpecError, hs_tp_conditional_quantile

HS_METHODS = {"mm": "method of moments", "mle": "maximum likelihood"}
QUANTILES = (0.01, 0.1, 0.5, 0.9, 0.99, 0.999)
METHOD = (
    "Hs: 3-parameter Weibull, {hs} (scipy.stats.weibull_min.fit); "
    "Tp | Hs: log-normal, mu(h) = a0 + a1 h**a2 and sigma(h) = b0 + b1 exp(b2 h) "
    "fitted to binned mean and standard deviation of ln Tp, weighted by sqrt(count) "
    "(form attributed to Bitner-Gregersen and Haver (1991); assumed: "
    "the publisher's text was not seen)"
)
MIN_BINS = 3
MU_EXPONENT_MIN = 1e-3  # keeps h**a2 defined and monotone
TAIL_STEP = 0.005  # probability step of the record quantiles the lower-tail slope is fitted to
TAIL_SLOPES = {"record": "least squares on the record quantiles below the join",
               "density": "density continuous with the Weibull at the join"}


def _mu(h, a0, a1, a2):
    return a0 + a1 * np.power(h, a2)


def _sigma(h, b0, b1, b2):
    return b0 + b1 * np.exp(b2 * h)


def _pairs(hs: Sequence[float], tp: Sequence[float]) -> tuple[np.ndarray, np.ndarray]:
    # Domain: finite real values (validate.finite_values: no booleans, masked
    # entries, NaN, time values, complex values or text), then above zero.
    try:
        h = validate.finite_values("hs", hs)
        t = validate.finite_values("tp", tp)
    except (TypeError, ValueError) as error:
        raise CaseSpecError(f"hs and tp must be finite sequences of numbers: {error}") from None
    if h.ndim != 1 or h.shape != t.shape:
        raise CaseSpecError("hs and tp must be one-dimensional and of equal length")
    if np.any(h <= 0) or np.any(t <= 0):
        raise CaseSpecError("hs and tp must be positive")
    return h, t


def fit_hs_tp_joint_model(
    hs: Sequence[float], tp: Sequence[float], *, hs_path: str, tp_path: str,
    bin_width_m: float = 0.5, min_bin_count: int = 50, hs_method: str = "mm",
    lower_tail_join_probability: float | None = None, lower_tail_slope: str = "record",
) -> dict[str, Any]:
    """Fit the joint model to paired Hs [m] and Tp [s] samples.

    Returns ``{"model": ..., "diagnostics": ...}``. ``model`` is accepted by
    ``parametric_joint_sample`` and ``hs_tp_conditional_quantile``.
    ``diagnostics`` holds the pair count, the method, the bins used (mean Hs,
    count, mean and standard deviation of ln Tp) and the Hs range of the fit.
    Fewer than three bins with ``min_bin_count`` pairs are refused.
    ``lower_tail_join_probability`` adds ``model.hs.lower_tail``, with its
    slope from ``lower_tail_slope`` (``"record"`` or ``"density"``; see the
    module docstring).
    """
    h, t = _pairs(hs, tp)
    join = lower_tail_join_probability
    if not isinstance(lower_tail_slope, str) or lower_tail_slope not in TAIL_SLOPES:
        raise CaseSpecError(f"lower_tail_slope must be one of {sorted(TAIL_SLOPES)}")
    if join is not None:
        try:
            join = validate.in_range("lower_tail_join_probability", join, 2 * TAIL_STEP, 1.0,
                                     high_inclusive=False)
        except (TypeError, ValueError):
            raise CaseSpecError(f"lower_tail_join_probability must be a number in "
                                f"[{2 * TAIL_STEP:g}, 1)") from None
    if not isinstance(hs_method, str) or hs_method not in HS_METHODS:
        raise CaseSpecError(f"hs_method must be one of {sorted(HS_METHODS)}")
    try:
        bin_width_m = validate.positive("bin_width_m", bin_width_m)
    except (TypeError, ValueError):
        raise CaseSpecError("bin_width_m must be finite and positive") from None
    try:
        count = validate.finite("min_bin_count", min_bin_count)
    except (TypeError, ValueError):
        count = None
    # validate refuses booleans and time values first; np.timedelta64 is an np.integer.
    if count is None or not isinstance(min_bin_count, (int, np.integer)) or count < 2:
        raise CaseSpecError("min_bin_count must be an integer of at least 2")
    min_bin_count = int(min_bin_count)

    # Decimal boundaries such as 0.30/0.10 can land one ulp below an integer.
    q = h / bin_width_m
    nearest = np.rint(q)
    index = np.floor(np.where(abs(q - nearest) <= np.spacing(q), nearest, q)).astype(int)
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
    if join is not None:
        model["hs"]["lower_tail"] = _lower_tail(h, model["hs"], float(join), lower_tail_slope)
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
        "lower_tail_join_probability": None if join is None else float(join),
        "lower_tail_slope": None if join is None else lower_tail_slope,
        "not_established": [
            "extreme values: the body fit is not an extreme-value analysis",
            "wave direction and season: the fit pools all directions and months",
            "Tp beyond the binned Hs range: mu and sigma are extrapolated there",
        ] + ([] if join is None else _tail_gaps(model["hs"]["lower_tail"])),
    }}


def _tail_gaps(tail: dict[str, Any]) -> list[str]:
    if tail["slope_basis"] == "density":
        return ["Hs lower-tail quantiles: the slope makes the density continuous at the "
                "join and is not fitted to the record below it. Continuity of the "
                "density derivative is not guaranteed."]
    return ["Hs density continuity at the join is not guaranteed "
            f"(tail over Weibull {tail['density_ratio_at_join']:.3f})"]


def _lower_tail(h: np.ndarray, weibull: dict[str, float], join: float,
                basis: str = "record") -> dict[str, Any]:
    from statistics import NormalDist

    nd = NormalDist()
    k, scale = weibull["shape"], weibull["scale"]
    eta = weibull["location"] + scale * (-math.log1p(-join)) ** (1.0 / k)
    if not eta > 0:
        raise CaseSpecError(f"the Weibull quantile at {join:g} is not positive")
    # Weibull density just above the join; standard normal density at Phi^-1(p).
    t = (eta - weibull["location"]) / scale
    weibull_density = (k / scale) * t ** (k - 1) * (1.0 - join)
    normal_density = nd.pdf(nd.inv_cdf(join))
    if basis == "density":
        slope = normal_density / (eta * weibull_density)
        fit = "sigma_ln = phi(Phi^-1(p)) / (join_hs_m f_W(join_hs_m)): density continuous"
    else:
        us = [TAIL_STEP * i for i in range(1, math.ceil(join / TAIL_STEP))
              if TAIL_STEP * i < join]
        z = np.array([nd.inv_cdf(u) - nd.inv_cdf(join) for u in us])
        y = np.log(np.quantile(h, us) / eta)
        slope = float(np.dot(z, y) / np.dot(z, z))
        fit = (f"least squares through the join on record quantiles u = "
               f"{TAIL_STEP:g} .. {us[-1]:g} step {TAIL_STEP:g}")
    if not (math.isfinite(slope) and slope > 0):
        raise CaseSpecError(f"lower-tail slope {slope:g} is not positive")
    return {"distribution": "lognormal_joined", "join_probability": join,
            "join_hs_m": float(eta), "sigma_ln": float(slope), "slope_basis": basis,
            "density_ratio_at_join": float(normal_density / (slope * eta) / weibull_density),
            "fit": fit}


def _months(months: Sequence[int] | None) -> list[int] | None:
    if months is None:
        return None
    if isinstance(months, (str, bytes)):
        raise CaseSpecError("months must be a sequence of calendar months 1 to 12")
    try:
        values = list(months)
    except TypeError:
        raise CaseSpecError("months must be a sequence of calendar months 1 to 12") from None
    message = "months must be distinct integers 1 to 12, at least one"
    try:
        # validate refuses booleans and time values first; np.timedelta64 is an np.integer.
        numbers = [validate.in_range("month", m, 1, 12) for m in values]
    except (TypeError, ValueError):
        raise CaseSpecError(message) from None
    if (not values or any(not isinstance(m, (int, np.integer)) for m in values)
            or len(set(numbers)) != len(numbers)):
        raise CaseSpecError(message)
    return sorted(int(m) for m in numbers)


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
    try:
        numbers = [validate.in_range("sector", v, 0.0, 360.0 - width) for v in values]
    except (TypeError, ValueError):
        raise CaseSpecError(message) from None
    if not numbers or len(set(numbers)) != len(numbers) or any(v not in centres for v in numbers):
        raise CaseSpecError(message)
    return sorted(numbers)


def _sector_of(deg: float) -> float:
    from digitalmodel.data_systems.wave_scatter import DIRECTION_SECTOR_WIDTH_DEG as width

    # The rule of wave_scatter.count_direction_table.
    if not math.isfinite(deg) or not 0 <= deg <= 360:
        raise CaseSpecError(f"direction {deg} lies outside 0 to 360 degrees")
    return width * int(((deg + width / 2.0) % 360.0) // width)


def fit_hs_tp_record(path: str | Path, *, hs_path: str, tp_path: str,
                     bin_width_m: float = 0.5, min_bin_count: int = 50,
                     hs_method: str = "mm",
                     months: Sequence[int] | None = None,
                     direction_path: str | Path | None = None,
                     sectors: Sequence[float] | None = None,
                     lower_tail_join_probability: float | None = None,
                     lower_tail_slope: str = "record") -> dict[str, Any]:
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
    if season is not None or heading is not None:
        # The catalogue check counts every complete pair, including excluded hours.
        _pairs([r["hs_m"] for r in every], [r["tp_s"] for r in every])
    sector: dict[Any, float | None] = {}
    if heading is not None:
        direction_rows = wave_scatter.read_hourly_direction(direction_path)
        # The catalogue's pairing check, before any hour is filtered (#7794).
        try:
            paired = wave_scatter.paired_direction_hours(rows, direction_rows)
        except (TypeError, ValueError) as error:
            raise CaseSpecError(f"{direction_path} with {path}: {error}") from None
        for row, deg in paired:
            sector[row["time_utc"]] = None if deg is None else _sector_of(deg)
    missing = sum(1 for r in every if heading is not None and sector[r["time_utc"]] is None)
    pairs = [(r["hs_m"], r["tp_s"]) for r in every
             if (season is None or r["time_utc"].month in season)
             and (heading is None or sector[r["time_utc"]] in heading)]
    if not pairs:
        raise CaseSpecError(f"{path}: no hour holds both Hs and Tp"
                            + ("" if season is None else f" in months {season}")
                            + ("" if heading is None else f" in sectors {heading}"))
    hs, tp = zip(*pairs)
    fit = fit_hs_tp_joint_model(hs, tp, hs_path=hs_path, tp_path=tp_path,
                                bin_width_m=bin_width_m, min_bin_count=min_bin_count,
                                hs_method=hs_method,
                                lower_tail_join_probability=lower_tail_join_probability,
                                lower_tail_slope=lower_tail_slope)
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
        ] + [f"direction: sectors centred on {names} degrees only (MWD). "
             "The fit does not describe the other sectors."]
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
    "ndbc-44008-2008-2013": "NDBC_44008_2008_2013",
    "ndbc-44008-1999-2007": "NDBC_44008_1999_2007",
    "ndbc-44008-1982-1995": "NDBC_44008_1982_1995",
    "ndbc-44008-1996-1998": "NDBC_44008_1996_1998",
    "ndbc-42001-2019-2023": "NDBC_42001_2019_2023",
    "ndbc-42040-2019-2023": "NDBC_42040_2019_2023",
    "ndbc-44017-2015-2022": "NDBC_44017_2015_2022",
    "ndbc-44025-2015-2022": "NDBC_44025_2015_2022",
}


# Hourly mean-wave-direction series held behind the rows with a
# ``wave_direction`` table, by row id. Read by ``wave_scatter.read_hourly_direction``.
HELD_DIRECTION = {
    "ndbc-44008-2023": "NDBC_44008_2023_MWD",
    "ndbc-44008-2019-2023": "NDBC_44008_2019_2023_MWD",
    "ndbc-42002-2019-2023": "NDBC_42002_2019_2023_MWD",
    "ndbc-44008-2015-2018": "NDBC_44008_2015_2018_MWD",
    "ndbc-44008-2008-2013": "NDBC_44008_2008_2013_MWD",
    "ndbc-42001-2019-2023": "NDBC_42001_2019_2023_MWD",
    "ndbc-42040-2019-2023": "NDBC_42040_2019_2023_MWD",
    "ndbc-44017-2015-2022": "NDBC_44017_2015_2022_MWD",
    "ndbc-44025-2015-2022": "NDBC_44025_2015_2022_MWD",
}


def fit_wave_scatter_row(row_id: str, *, hs_path: str, tp_path: str,
                         bin_width_m: float = 0.5, min_bin_count: int = 50,
                         hs_method: str = "mm",
                         months: Sequence[int] | None = None,
                         sectors: Sequence[float] | None = None,
                         lower_tail_join_probability: float | None = None,
                         lower_tail_slope: str = "record") -> dict[str, Any]:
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
                           lower_tail_join_probability=lower_tail_join_probability,
                           lower_tail_slope=lower_tail_slope)
    diag = fit["diagnostics"]
    if diag["n_pairs_all_months"] != row["record"]["valid_hours"]:
        raise CaseSpecError(f"{row_id}: {diag['n_pairs_all_months']} pairs in the series, "
                            f"{row['record']['valid_hours']} valid hours in the row")
    diag.update(row_id=row_id, citation_id=row["citation_id"], period_basis=row["period_basis"])
    if sectors is not None and row_id.startswith("ndbc-"):
        diag["direction_definition"] = (
            "NDBC MWD is the direction waves at the dominant wave period (DPD) come from, "
            "clockwise from true north."
        )
    return fit
