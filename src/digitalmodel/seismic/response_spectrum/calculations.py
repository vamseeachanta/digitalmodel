"""PR1 kinematic preprocessing for the response_spectrum workflow.

This module performs baseline correction, optional signal filtering, and
kinematic acceleration-to-velocity/displacement integration. The kinematic
path does not solve an equation of motion; :func:`compute_elastic_spectra`
drives the separate Newmark SDOF oscillator of
:func:`digitalmodel.seismic.spectrum.elastic_response_spectrum` with the
filtered acceleration.
"""

from __future__ import annotations

import copy
from dataclasses import dataclass
from typing import Any

import numpy as np
import pandas as pd
from scipy.integrate import cumulative_trapezoid

from digitalmodel.common.validate import finite_values, non_negative
from digitalmodel.seismic.baseline import polynomial_detrend, pre_event_mean
from digitalmodel.seismic.readers.ascii import AccelerogramRecord
from digitalmodel.seismic.spectrum import elastic_response_spectrum
from digitalmodel.signal_processing.signal_analysis.filters.frequency import (
    FrequencyFilter,
)


_COLUMNS = (
    "time_s",
    "acceleration_m_s2",
    "corrected_acceleration_m_s2",
    "filtered_acceleration_m_s2",
    "velocity_m_s",
    "displacement_m",
)
_RETAINED = ("timeseries", "summary", "processing_chain")
SPECTRUM_COLUMNS = ("period_s", "damping_ratio", "sd_m", "psv_m_s", "psa_m_s2", "sa_m_s2")
_SPECTRUM_KEYS = {"periods_s", "damping_ratios"}


def _copy_index(index: pd.Index) -> pd.Index:
    # RangeIndex.copy(deep=True) still shares the cached NumPy values.
    if isinstance(index, pd.RangeIndex):
        return pd.RangeIndex(index.start, index.stop, index.step, name=index.name)
    return index.copy(deep=True)


def _metadata_equal(left: Any, right: Any) -> bool:
    if isinstance(left, np.ndarray) or isinstance(right, np.ndarray):
        return np.array_equal(left, right)
    if isinstance(left, dict) and isinstance(right, dict):
        return left.keys() == right.keys() and all(
            _metadata_equal(left[key], right[key]) for key in left
        )
    if isinstance(left, (list, tuple)) and type(left) is type(right):
        return len(left) == len(right) and all(
            _metadata_equal(a, b) for a, b in zip(left, right)
        )
    return left == right


@dataclass(frozen=True, eq=False)
class KinematicResult:
    """Computed preprocessing result for one accelerogram.

    The time series, summary and processing chain are private copies, and
    each read returns a fresh copy, so neither caller aliases nor edits to a
    read can make them drift apart (#2313). The constructor accepts only a
    plain ``pd.DataFrame`` with the six kinematic columns, each of integer
    or float dtype with one finite value per record sample (checked with
    ``digitalmodel.common.validate.finite_values``), whose ``time_s`` and
    ``acceleration_m_s2`` columns equal the record's samples, and a summary
    equal to the one computed from the record. Copy, deepcopy and pickle
    reconstruct through the constructor.
    """

    record: AccelerogramRecord
    timeseries: pd.DataFrame
    summary: dict[str, Any]
    processing_chain: list[dict[str, Any]]
    method: str = "kinematic_cumtrapz"

    def __post_init__(self) -> None:
        get = object.__getattribute__
        record, frame = get(self, "record"), get(self, "timeseries")
        summary, chain = get(self, "summary"), get(self, "processing_chain")
        if not isinstance(record, AccelerogramRecord):
            raise TypeError("KinematicResult record must be an AccelerogramRecord")
        if type(frame) is not pd.DataFrame:
            raise TypeError("KinematicResult timeseries must be a plain pd.DataFrame")
        if tuple(frame.columns) != _COLUMNS:
            raise ValueError(f"KinematicResult timeseries columns must be {_COLUMNS}")
        if len(frame) != record.npts:
            raise ValueError(
                f"KinematicResult timeseries has {len(frame)} rows, "
                f"the record {record.npts} samples"
            )
        columns = {}
        for name in _COLUMNS:
            column = frame[name].to_numpy(copy=True)
            if column.dtype.kind not in "iuf":
                # An object column would let text such as "1.0" cast to a float.
                raise ValueError(
                    f"KinematicResult timeseries {name} must have an integer "
                    f"or float dtype, got {column.dtype}"
                )
            finite_values(f"KinematicResult timeseries {name}", column)
            columns[name] = column
        for name, samples in (
            ("time_s", record.time_s),
            ("acceleration_m_s2", record.acceleration_m_s2),
        ):
            if not np.array_equal(columns[name], samples):
                raise ValueError(f"KinematicResult timeseries {name} must equal the record")
        if type(summary) is not dict:
            raise TypeError("KinematicResult summary must be a dict")
        if summary != _summary(record):
            raise ValueError("KinematicResult summary must equal the record's summary")
        if type(chain) is not list or not all(type(step) is dict for step in chain):
            raise TypeError("KinematicResult processing_chain must be a list of dicts")
        if not isinstance(get(self, "method"), str):
            raise TypeError("KinematicResult method must be text")
        object.__setattr__(self, "timeseries", pd.DataFrame(columns, index=_copy_index(frame.index)))
        object.__setattr__(self, "summary", copy.deepcopy(summary))
        object.__setattr__(self, "processing_chain", copy.deepcopy(chain))

    def __getattribute__(self, name: str):
        value = object.__getattribute__(self, name)
        if name == "timeseries":
            frame = value.copy(deep=True)
            frame.index = _copy_index(value.index)
            frame.columns = value.columns.copy(deep=True)
            return frame
        if name in _RETAINED:
            return copy.deepcopy(value)
        return value

    def __eq__(self, other):
        if self is other:
            return True
        if type(self) is not type(other):
            return NotImplemented
        get = object.__getattribute__
        return (
            self.record == other.record
            and get(self, "timeseries").equals(get(other, "timeseries"))
            and get(self, "summary") == get(other, "summary")
            and _metadata_equal(get(self, "processing_chain"), get(other, "processing_chain"))
            and self.method == other.method
        )

    def __setstate__(self, state: dict) -> None:
        """Validate and detach results stored by the former dictionary protocol."""
        self.__init__(**state)

    def __reduce__(self):
        # Python pickle reference, object.__reduce__: rebuild through the
        # constructor; copy and deepcopy use the same protocol.
        # https://docs.python.org/3/library/pickle.html#object.__reduce__
        return type(self), (
            self.record, self.timeseries, self.summary,
            self.processing_chain, self.method,
        )


def compute_kinematics(
    record: AccelerogramRecord,
    *,
    baseline: dict[str, Any] | None = None,
    frequency_filter: dict[str, Any] | None = None,
) -> KinematicResult:
    """Baseline-correct, optionally filter, then integrate an accelerogram."""

    baseline = baseline or {"method": "pre_event_mean"}
    filter_cfg = frequency_filter or {}
    corrected, baseline_step = _apply_baseline(record, baseline)
    filtered, filter_step = _apply_filter(corrected, record.dt_s, filter_cfg)
    velocity = cumulative_trapezoid(filtered, record.time_s, initial=0.0)
    displacement = cumulative_trapezoid(velocity, record.time_s, initial=0.0)
    timeseries = pd.DataFrame(
        {
            "time_s": record.time_s,
            "acceleration_m_s2": record.acceleration_m_s2,
            "corrected_acceleration_m_s2": corrected,
            "filtered_acceleration_m_s2": filtered,
            "velocity_m_s": velocity,
            "displacement_m": displacement,
        }
    )
    return KinematicResult(
        record=record,
        timeseries=timeseries,
        summary=_summary(record),
        processing_chain=[baseline_step, filter_step],
    )


def _apply_baseline(
    record: AccelerogramRecord,
    config: dict[str, Any],
) -> tuple[np.ndarray, dict[str, Any]]:
    method = str(config.get("method", "pre_event_mean")).lower()
    if method == "none":
        return record.acceleration_m_s2.copy(), {"step": "baseline", "method": "none"}
    if method == "pre_event_mean":
        samples = int(config.get("samples", min(10, record.npts)))
        corrected, offset = pre_event_mean(record.acceleration_m_s2, samples=samples)
        return corrected, {
            "step": "baseline",
            "method": method,
            "samples": samples,
            "offset_m_s2": offset,
        }
    if method in {"polynomial", "poly"}:
        order = int(config.get("order", 1))
        corrected, coefficients = polynomial_detrend(
            record.time_s,
            record.acceleration_m_s2,
            order=order,
        )
        return corrected, {
            "step": "baseline",
            "method": "polynomial",
            "order": order,
            "coefficients": coefficients.tolist(),
        }
    raise ValueError(f"Unsupported response_spectrum baseline method: {method}")


def _apply_filter(
    acceleration_m_s2: np.ndarray,
    dt_s: float,
    config: dict[str, Any],
) -> tuple[np.ndarray, dict[str, Any]]:
    if config.get("enabled") is False or not config.get("band_hz"):
        return acceleration_m_s2.copy(), {"step": "filter", "method": "none"}
    low_hz, high_hz = [float(value) for value in config["band_hz"]]
    sampling_rate_hz = 1.0 / dt_s
    nyquist_hz = 0.5 * sampling_rate_hz
    effective_high_hz = min(high_hz, 0.99 * nyquist_hz)
    filtered = FrequencyFilter(order=int(config.get("order", 4))).bandpass_filter(
        acceleration_m_s2,
        low_hz,
        effective_high_hz,
        sampling_rate_hz,
    )
    return filtered, {
        "step": "filter",
        "method": "butterworth_bandpass",
        "band_hz": [low_hz, effective_high_hz],
        "requested_band_hz": [low_hz, high_hz],
        "order": int(config.get("order", 4)),
    }


def _summary(record: AccelerogramRecord) -> dict[str, Any]:
    return {
        "npts": record.npts,
        "dt_s": record.dt_s,
        "duration_s": float(record.time_s[-1] - record.time_s[0]),
        "pga_m_s2": record.pga_m_s2,
        "pga_g": record.pga_g,
    }


def compute_elastic_spectra(
    result: KinematicResult,
    config: dict[str, Any] | None,
) -> tuple[pd.DataFrame, dict[str, Any]] | None:
    """Elastic SD, PSV, PSA and SA of the filtered acceleration.

    ``config`` is the ``spectrum`` block: ``periods_s`` (required; positive,
    finite and no shorter than ten time steps, as
    ``elastic_response_spectrum`` requires) and ``damping_ratios`` (a list of
    finite non-negative fractions of critical damping, default ``[0.05]``).
    ``None`` or an empty block returns ``None``: no spectrum is computed.
    Returns one row per damping ratio and period, damping ratios in the
    given order, and the settings used.
    """

    if config is None or (type(config) is dict and not config):
        return None
    if type(config) is not dict:
        raise TypeError("response_spectrum spectrum must be a mapping")
    unknown = set(config) - _SPECTRUM_KEYS
    if unknown:
        raise ValueError(f"Unknown response_spectrum spectrum keys: {sorted(unknown)}")
    if "periods_s" not in config:
        raise ValueError("response_spectrum spectrum needs periods_s")
    periods = finite_values("spectrum periods_s", config["periods_s"]).ravel()
    dampings = config.get("damping_ratios", [0.05])
    if not isinstance(dampings, (list, tuple)) or not dampings:
        raise ValueError("spectrum damping_ratios must be a non-empty list")
    dampings = [non_negative("spectrum damping_ratios", value) for value in dampings]
    timeseries = result.timeseries
    time_s = timeseries["time_s"].to_numpy()
    acceleration = timeseries["filtered_acceleration_m_s2"].to_numpy()
    blocks = []
    for zeta in dampings:
        spectrum = elastic_response_spectrum(time_s, acceleration, periods, damping_ratio=zeta)
        blocks.append(pd.DataFrame({
            "period_s": spectrum.period_s,
            "damping_ratio": spectrum.damping_ratio,
            "sd_m": spectrum.sd_m,
            "psv_m_s": spectrum.psv_m_s,
            "psa_m_s2": spectrum.psa_m_s2,
            "sa_m_s2": spectrum.sa_m_s2,
        }, columns=list(SPECTRUM_COLUMNS)))
    settings = {
        "input": "filtered_acceleration_m_s2",
        "integrator": "newmark_average_acceleration",
        "periods_s": periods.astype(float).tolist(),
        "damping_ratios": dampings,
    }
    return pd.concat(blocks, ignore_index=True), settings
