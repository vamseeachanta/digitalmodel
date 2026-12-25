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
"""

from __future__ import annotations

from dataclasses import dataclass

import numpy as np

from digitalmodel.common.validate import finite_values, non_negative_values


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
