"""Amplitude scaling of a record's response spectrum to a target spectrum (#1184).

A single factor f scales the whole record. It minimises the weighted mean
squared error of the natural logarithms of the spectral ordinates,

    MSE(f) = sum(w_i * (ln t_i - ln(f * r_i))²) / sum(w_i),

where r_i is the record's ordinate and t_i the target's at period i. Setting
dMSE/d(ln f) = 0 gives the closed form

    ln f = sum(w_i * ln(t_i / r_i)) / sum(w_i),

the weighted geometric mean of the target-to-record ratios. With equal
weights every supplied period counts once, so the caller chooses the period
band and spacing by the ordinates it passes. Scaling in log space treats an
excess and a shortfall of the same ratio alike.

Basis (assumed, not checked against the source; the report could not be
opened): the log-space MSE scaling of the PEER Ground Motion Database web
application technical report. The closed form above is derived here and
does not rely on that report.

Typical use: the record spectrum from
:func:`digitalmodel.seismic.spectrum.elastic_response_spectrum` (PSA in
m/s², divided by g) against a target from
:mod:`digitalmodel.seismic.design_spectra` (g), both at the same periods.
Record and target must use the same unit; the factor itself has no unit.

Suite selection (:func:`select_suite`) scales each candidate record on its
own by the factor above, optionally drops records whose factor lies outside
caller-given limits, and keeps the ``count`` records with the lowest scaled
misfit (ties keep input order). The suite spectrum is the geometric mean of
the kept scaled spectra, and its misfit is the same weighted log-space MSE
against the target. Code checks on the suite mean (for example a minimum
ratio to the target over a period band) are left to the caller.
"""

from __future__ import annotations

import math
from dataclasses import dataclass

import numpy as np

from digitalmodel.common.validate import finite_values, non_negative_values, positive


@dataclass(frozen=True)
class SpectrumScaling:
    """Scale factor, its log-space misfit and the scaled record ordinates."""

    scale_factor: float
    mse_ln: float
    scaled_sa: np.ndarray


def _ordinates(name: str, values: object) -> np.ndarray:
    array = finite_values(name, values)
    if array.ndim != 1 or array.size == 0:
        raise ValueError(f"{name} must be a non-empty 1-D array of ordinates")
    if np.any(array <= 0.0):
        raise ValueError(f"{name} must be positive at every period (log scaling)")
    return array


def scale_to_target_spectrum(
    record_sa: list[float] | np.ndarray,
    target_sa: list[float] | np.ndarray,
    *,
    weights: list[float] | np.ndarray | None = None,
) -> SpectrumScaling:
    """Fit one amplitude factor of the record to the target (module docstring).

    Accepted inputs: record_sa and target_sa are non-empty 1-D arrays of the
    same length with finite ordinates > 0, in one shared unit. weights,
    when given, is a 1-D array of that length with finite entries >= 0 and
    a positive sum; None weights every ordinate equally. Booleans, complex,
    masked entries, time values, NaN, infinity and text are refused.

    Raises:
        ValueError: A boolean, complex, masked, time or non-numeric entry;
            an empty, 2-D or mismatched array, an ordinate that is
            not finite and positive, or invalid weights.
    """
    record = _ordinates("record_sa", record_sa)
    target = _ordinates("target_sa", target_sa)
    if record.size != target.size:
        raise ValueError(
            f"record_sa and target_sa must be the same length, got "
            f"{record.size} and {target.size}"
        )
    if weights is None:
        w = np.ones_like(record)
    else:
        w = non_negative_values("weights", weights)
        if w.ndim != 1 or w.size != record.size:
            raise ValueError("weights must be 1-D and the same length as record_sa")
        if w.sum() <= 0.0:
            raise ValueError("weights must have a positive sum")
    log_ratio = np.log(target) - np.log(record)
    log_factor = float(np.sum(w * log_ratio) / np.sum(w))
    residual = log_ratio - log_factor
    mse = float(np.sum(w * residual * residual) / np.sum(w))
    factor = float(np.exp(log_factor))
    return SpectrumScaling(scale_factor=factor, mse_ln=mse, scaled_sa=factor * record)


@dataclass(frozen=True)
class SuiteSelection:
    """Records kept for a suite, best fit first, and the suite mean spectrum.

    indices, scale_factors and mse_ln are 1-D, one entry per kept record;
    scaled_sa has one row per kept record. mean_sa is the geometric mean of
    the scaled rows and suite_mse_ln its weighted log-space misfit.
    """

    indices: np.ndarray
    scale_factors: np.ndarray
    mse_ln: np.ndarray
    scaled_sa: np.ndarray
    mean_sa: np.ndarray
    suite_mse_ln: float


def _within(value: float, low: float, high: float) -> bool:
    on_edge = math.isclose(value, low, rel_tol=1e-9) or math.isclose(value, high, rel_tol=1e-9)
    return on_edge or low < value < high


def select_suite(
    records_sa: list[list[float]] | np.ndarray,
    target_sa: list[float] | np.ndarray,
    count: int,
    *,
    weights: list[float] | np.ndarray | None = None,
    factor_limits: tuple[float, float] | None = None,
) -> SuiteSelection:
    """Pick and scale the ``count`` best-fitting records (module docstring).

    Accepted inputs: records_sa is a non-empty 2-D array, one row per
    record, with finite ordinates > 0 at the same periods as target_sa;
    target_sa and weights as for :func:`scale_to_target_spectrum`. count
    is a Python or NumPy integer >= 1 and at most the number of eligible
    records. factor_limits, when given, is a pair (low, high) of finite
    numbers with 0 < low <= high; a factor within rel_tol 1e-9 of a limit
    counts as on it and is kept. Booleans, complex, masked entries, time
    values, NaN, infinity, None and text are refused for every input.

    Raises:
        ValueError: Any input outside the domain above, or fewer eligible
            records than count.
    """
    if isinstance(records_sa, (list, tuple)):
        # A 2-D cast reads a masked row's hidden values, so check rows first.
        for i, row in enumerate(records_sa):
            finite_values(f"records_sa row {i}", row)
    records = finite_values("records_sa", records_sa)
    if records.ndim != 2 or records.shape[0] == 0:
        raise ValueError("records_sa must be a non-empty 2-D array, one row per record")
    if isinstance(count, (bool, np.bool_)) or not isinstance(count, (int, np.integer)):
        raise ValueError(f"count must be an integer, got {count!r}")
    size = int(positive("count", count))
    limits = None
    if factor_limits is not None:
        if not isinstance(factor_limits, (tuple, list)) or len(factor_limits) != 2:
            raise ValueError("factor_limits must be a pair (low, high)")
        low = positive("factor_limits low", factor_limits[0])
        high = positive("factor_limits high", factor_limits[1])
        if low > high:
            raise ValueError(f"factor_limits low {low} exceeds high {high}")
        limits = (low, high)
    fits = [
        scale_to_target_spectrum(row, target_sa, weights=weights) for row in records
    ]
    eligible = [
        i for i, fit in enumerate(fits)
        if limits is None or _within(fit.scale_factor, *limits)
    ]
    if len(eligible) < size:
        raise ValueError(
            f"count {size} exceeds the {len(eligible)} eligible records"
        )
    ranked = sorted(eligible, key=lambda i: fits[i].mse_ln)
    # Group roundoff ties against the lowest score in each group.
    chosen = []
    start = 0
    while len(chosen) < size:
        end = start + 1
        while end < len(ranked) and np.isclose(
            fits[ranked[start]].mse_ln, fits[ranked[end]].mse_ln, rtol=1e-13, atol=0
        ):
            end += 1
        chosen.extend(sorted(ranked[start:end]))
        start = end
    chosen = chosen[:size]
    scaled = np.array([fits[i].scaled_sa for i in chosen])
    mean = np.exp(np.mean(np.log(scaled), axis=0))
    # Every row's fit has already validated target_sa and weights.
    log_misfit = np.log(np.asarray(target_sa, dtype=float)) - np.log(mean)
    w = np.ones_like(mean) if weights is None else np.asarray(weights, dtype=float)
    suite_mse = float(np.sum(w * log_misfit * log_misfit) / np.sum(w))
    return SuiteSelection(
        indices=np.array(chosen, dtype=int),
        scale_factors=np.array([fits[i].scale_factor for i in chosen]),
        mse_ln=np.array([fits[i].mse_ln for i in chosen]),
        scaled_sa=scaled,
        mean_sa=mean,
        suite_mse_ln=suite_mse,
    )
