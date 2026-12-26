"""Run the signal processing and extreme statistics benchmark (FFT, PSD, filters, statistics, UQ, motion forecast).

Every case in ``cases.yaml`` goes through the public API of its module. The
script prints one line per case (PASS or FAIL, worst error against tolerance)
and a pass count.

Usage::

    python benchmarks/signal_statistics/run.py [--cases PATH] [--id CASE_ID ...]

Exit status is 0 when the run completes, whatever the pass count: a failing
case is a finding to report, not a broken benchmark. ``--strict`` exits 1 when
any case fails.

Case format (see cases.yaml for the full description):

* ``call``: ``"package.module:function"`` or ``"package.module:Class.method"``.
* ``instance``: constructor spec for a method or property call.
* ``args`` / ``kwargs``: inputs. A value ``{new: "module:Callable", args, kwargs}``
  calls a class or function and passes the result; ``{const: "module:NAME"}``
  reads a module constant; ``{attr: NAME, of: SPEC}`` is an attribute (for
  example a bound method) of a built object; ``{array: [...]}`` is a numpy array;
  ``{linspace: [start, stop, num]}`` is ``numpy.linspace``; ``{numpy: int64, value: v}``
  is a NumPy scalar of that type (the unusual-input cases).
* ``adapter``: name of an adapter below, for cases whose inputs need more than
  one call (a wave built then integrated, a spectrum built then reduced); it
  takes ``inputs`` and returns a dict of outputs.
* ``outputs``: output name -> path into the result. Path steps are separated
  by ``.``; a step is an attribute, a mapping key or an integer index. An
  empty path is the result itself.
* ``expected``: output name -> expected value (number, string, bool or null).
* ``tolerance``: ``{rel: x}`` and/or ``{abs: x}``; a mapping keyed by output
  name overrides it for that output.
* ``units``: unit of every kwarg or adapter input and every expected output.
* ``assumed: true``: an expected value not confirmed by two sources; the case
  runs and prints but stays out of the score.
"""

from __future__ import annotations

import argparse
import importlib
import math
import sys
from functools import wraps
from pathlib import Path
from typing import Any, Callable

import numpy as np
import yaml

HERE = Path(__file__).resolve().parent
DEFAULT_CASES = HERE / "cases.yaml"


# ---------------------------------------------------------------------------
# Resolution of the case description into calls
# ---------------------------------------------------------------------------
def _resolve(target: str) -> Any:
    module_name, _, attr = target.partition(":")
    if not attr:
        raise ValueError(f"target {target!r} must be 'module:name'")
    obj: Any = importlib.import_module(module_name)
    for part in attr.split("."):
        obj = getattr(obj, part)
    return obj


def _build(value: Any) -> Any:
    if isinstance(value, dict):
        if "new" in value:
            factory = _resolve(value["new"])
            return factory(*[_build(v) for v in value.get("args", [])],
                           **{k: _build(v) for k, v in value.get("kwargs", {}).items()})
        if "const" in value:
            return _resolve(value["const"])
        if "attr" in value:
            return getattr(_build(value["of"]), value["attr"])
        if "array" in value:
            # Casting None to float would silently create the NaN under test.
            data = np.asarray(value["array"], dtype=object)
            if not all(_real(x) for x in data.flat):
                raise ValueError("array elements must be real numbers")
            return data.astype(float)
        if "numpy" in value:
            return getattr(np, value["numpy"])(value["value"])
        if "linspace" in value:
            start, stop, num = value["linspace"]
            return np.linspace(float(start), float(stop), int(num))
        return {k: _build(v) for k, v in value.items()}
    if isinstance(value, list):
        return [_build(v) for v in value]
    return value


def _step(obj: Any, step: str) -> Any:
    if step.lstrip("-").isdigit() and isinstance(obj, (list, tuple, np.ndarray)):
        return obj[int(step)]
    if step.lstrip("-").isdigit() and hasattr(obj, "iloc"):
        return obj.iloc[int(step)]  # pandas Series: position
    if isinstance(obj, dict):
        return obj[step]
    return getattr(obj, step)


def _extract(result: Any, path: str) -> Any:
    value = result
    for step in path.split("."):
        if step:
            value = _step(value, step)
    value = getattr(value, "value", value)  # enums report their value
    if isinstance(value, np.ndarray) and value.size == 1:
        value = value.reshape(-1)[0]
    if isinstance(value, np.generic):
        value = value.item()
    return value


# ---------------------------------------------------------------------------
# Adapters: cases that need more than one call
# ---------------------------------------------------------------------------
ADAPTERS: dict[str, tuple[Callable[[dict], dict], dict]] = {}


def _integer(value: Any, minimum: int) -> bool:
    return (isinstance(value, (int, np.integer)) and not isinstance(value, (bool, np.timedelta64))
            and value >= minimum)


def _real(value: Any) -> bool:
    return (isinstance(value, (int, float, np.integer, np.floating))
            and not isinstance(value, (bool, np.timedelta64)))


def _check_inputs(inp: dict) -> None:
    """Validate synthetic records before int(), NumPy or SciPy can coerce their inputs."""
    for key, value in inp.items():
        if key in {"method", "shape", "window", "window_function", "filter_type",
                   "btype", "direction", "detrend"}:
            valid = isinstance(value, str) and value.strip()
        elif key == "zero_phase":
            valid = isinstance(value, (bool, np.bool_))
        elif key == "signal":
            valid = len(value) and all(_real(x) and math.isfinite(x) for x in value)
        elif key in {"N", "n_bins", "n_samples", "window_size", "nperseg", "order"}:
            valid = _integer(value, 1)
        elif key in {"seed", "k", "k_keep", "k_drop"}:
            valid = _integer(value, 0)
            if valid and key != "seed":
                valid = value <= inp.get("window_size", inp["N"]) // 2
        else:
            valid = _real(value) and math.isfinite(value)
            if valid and key in {"fs", "tp", "gamma", "min_distance"}:
                valid = value > 0
            if valid and key in {"low", "high", "f1", "f2", "f_signal", "f_eval"}:
                valid = 0 <= value <= inp["fs"] / 2
            if valid and key == "overlap":
                valid = 0 <= value < 1
        if not valid:
            raise ValueError(f"invalid adapter input {key}")


def adapter(name: str, units: dict[str, str]):
    def register(fn):
        @wraps(fn)
        def checked(inp):
            if name != "refusal":  # the target itself must see deliberately invalid inputs
                _check_inputs(inp)
            return fn(inp)

        ADAPTERS[name] = (checked, units)
        return checked
    return register


def _record(inp: dict) -> np.ndarray:
    """Test record of N samples: shape sin, cos, const, ramp or ints (NumPy int64).

    ``k`` is the number of whole cycles in the record, so a sinusoid sits on DFT
    bin k (no leakage); ``A`` is its amplitude and ``offset`` a constant added.
    """
    n = int(inp["N"])
    i = np.arange(n)
    shape = inp.get("shape", "sin")
    a = inp.get("A", 1.0)
    if shape == "sin":
        x = a * np.sin(2 * math.pi * inp["k"] * i / n)
    elif shape == "cos":
        x = a * np.cos(2 * math.pi * inp["k"] * i / n)
    elif shape == "const":
        x = np.full(n, float(a))
    elif shape == "ramp":
        x = a * i.astype(float)
    elif shape == "ints":
        return (i + 1).astype(np.int64)
    else:
        raise ValueError(f"unknown shape {shape!r}")
    return x + inp.get("offset", 0.0)


_SPECTRUM_UNITS = {
    "method": "-", "fs": "Hz", "N": "-", "A": "m", "k": "-", "shape": "-", "offset": "m",
    "detrend": "-", "nperseg": "-", "window": "-",
    "amp_k": "m", "phase_k_deg": "deg", "dc": "m", "f_peak": "Hz", "mean_square": "m2",
    "psd_k": "m2/Hz", "n_bins": "-",
}


_FFT_GRID_METHODS = ("fft", "psd_fft", "periodogram")


@adapter("spectrum", _SPECTRUM_UNITS)
def _spectrum(inp: dict) -> dict:
    """SpectralAnalyzer.compute_spectrum / compute_psd on a test record.

    Check the complete one-sided grid before reading bins by position or
    integrating. Welch uses the segment length. The density is the psd
    column for compute_psd and power otherwise. Sum in floating point to
    avoid integer wraparound and propagate NaNs to the comparison.
    """
    from digitalmodel.signal_processing.signal_analysis import SpectralAnalyzer

    x = _record(inp)
    fs = inp["fs"]
    method = inp["method"]
    sa = SpectralAnalyzer(sampling_rate=fs, method="fft" if method == "psd_fft" else method)
    kwargs = {}
    for key in ("detrend", "nperseg", "window"):
        if key in inp:
            kwargs[key] = inp[key]
    if method == "psd_fft":
        s = sa.compute_psd(x, method="fft", **kwargs)
    else:
        s = sa.compute_spectrum(x, **kwargs)
    n = len(x)
    if method == "welch":
        n = min(n, inp.get("nperseg", 256))
    if len(s) != n // 2 + 1:
        raise ValueError(f"expected {n // 2 + 1} one-sided bins, got {len(s)}")
    df = fs / n
    freq = s["frequency"].to_numpy()
    if freq.dtype.kind not in "iuf" or not np.allclose(
        freq, np.arange(len(s)) * df, rtol=1e-12, atol=1e-12 * fs
    ):
        raise ValueError("frequency column is not the real-FFT grid k fs / N")
    density = s["psd" if method == "psd_fft" else "power"].to_numpy()
    if density.dtype.kind not in "iuf" or (density < 0).any():
        raise ValueError("power or density must be real and nonnegative")
    if s["magnitude"].dtype.kind not in "iuf":
        raise ValueError("magnitude must be real")
    # argmax can select a NaN as the highest peak even on a case that
    # does not score the integral.
    peak = float(freq[np.argmax(density)]) if np.isfinite(density).all() else math.nan
    out = {"dc": float(s["magnitude"].iloc[0]), "mean_square": float(density.sum(dtype=float) * df),
           "f_peak": peak, "n_bins": len(s)}
    if "k" in inp and method in _FFT_GRID_METHODS:
        kk = int(inp["k"])
        if not 0 <= kk < len(s):
            raise ValueError(f"bin k = {kk} is not among the {len(s)} returned bins")
        out["amp_k"] = float(s["magnitude"].iloc[kk])
        if method != "periodogram":
            if s["phase"].dtype.kind not in "iuf":
                raise ValueError("phase must be real")
            out["phase_k_deg"] = math.degrees(float(s["phase"].iloc[kk]))
        out["psd_k"] = float(density[kk])
    return out


_WINDOW_FFT_UNITS = {
    "fs": "Hz", "N": "-", "A": "m", "k": "-", "window_size": "-", "window_function": "-",
    "overlap": "-", "amp_peak": "m", "f_peak": "Hz", "dft_peak": "m",
}


@adapter("window_averaged_fft", _WINDOW_FFT_UNITS)
def _window_averaged_fft(inp: dict) -> dict:
    """SpectralAnalyzer.window_averaged_fft on a sinusoid with k cycles per window."""
    from digitalmodel.signal_processing.signal_analysis import SpectralAnalyzer

    n = int(inp["N"])
    w = int(inp["window_size"])
    x = inp["A"] * np.sin(2 * math.pi * inp["k"] * np.arange(n) / w)
    s = SpectralAnalyzer(sampling_rate=inp["fs"]).window_averaged_fft(
        x, window_size=w, overlap=inp.get("overlap", 0.5),
        window_function=inp.get("window_function", "hann"))
    i = int(np.argmax(s["magnitude"].to_numpy()))
    return {"amp_peak": float(s["magnitude"].iloc[i]), "f_peak": float(s["frequency"].iloc[i])}


@adapter("legacy_window_fft", _WINDOW_FFT_UNITS)
def _legacy_window_fft(inp: dict) -> dict:
    """Deprecated TimeSeriesComponents.fft_window_analysis (non-overlapping windows).

    dft_peak is the averaged |DFT| at the sinusoid bin; one window of a sinusoid
    of amplitude A on bin k has |X_k| = A * window_size / 2.
    """
    import warnings

    with warnings.catch_warnings():
        warnings.simplefilter("ignore", DeprecationWarning)
        from digitalmodel.signal_processing.time_series.time_series_components import (
            TimeSeriesComponents,
        )
    n = int(inp["N"])
    w = int(inp["window_size"])
    cfg = {"fft": {"window": {"size": w, "moving_average": {"flag": False}}, "filter": {}}}
    x = inp["A"] * np.sin(2 * math.pi * inp["k"] * np.arange(n) / w)
    df = TimeSeriesComponents(cfg=cfg).fft_window_analysis(None, x, 1.0 / inp["fs"])
    i = int(np.argmax(df["power"].to_numpy()))
    return {"dft_peak": float(abs(df["fft"].iloc[i])), "f_peak": float(df["fft_freq"].iloc[i])}


_ROUNDTRIP_UNITS = {
    "fs": "Hz", "N": "-", "seed": "-", "low": "Hz", "high": "Hz", "k_keep": "-", "k_drop": "-",
    "max_error": "m",
}


@adapter("spectrum_roundtrip", _ROUNDTRIP_UNITS)
def _spectrum_roundtrip(inp: dict) -> dict:
    """compute_spectrum -> filter_spectrum (optional) -> inverse_transform.

    Without a band: a seeded Gaussian record, error against itself. With a band:
    cos on bin k_keep plus cos on bin k_drop, error against the kept cosine.
    """
    from digitalmodel.signal_processing.signal_analysis import SpectralAnalyzer

    n = int(inp["N"])
    sa = SpectralAnalyzer(sampling_rate=inp["fs"])
    i = np.arange(n)
    if "low" in inp:
        keep = np.cos(2 * math.pi * inp["k_keep"] * i / n)
        x = keep + 0.5 * np.cos(2 * math.pi * inp["k_drop"] * i / n)
        s = sa.filter_spectrum(sa.compute_spectrum(x, detrend="none"), "bandpass",
                               inp["low"], inp["high"])
        target = keep
    else:
        x = np.random.default_rng(int(inp["seed"])).normal(size=n)
        s = sa.compute_spectrum(x, detrend="none")
        target = x
    return {"max_error": float(np.max(np.abs(sa.inverse_transform(s) - target)))}


_PEAKS_UNITS = {"fs": "Hz", "N": "-", "f1": "Hz", "f2": "Hz", "a2": "-", "threshold": "m2/Hz",
                "min_distance": "Hz", "n_peaks": "-"}


@adapter("spectrum_peaks", _PEAKS_UNITS)
def _spectrum_peaks(inp: dict) -> dict:
    """find_peaks on the FFT spectrum of two sinusoids (unit and a2 amplitude)."""
    from digitalmodel.signal_processing.signal_analysis import SpectralAnalyzer

    t = np.arange(int(inp["N"])) / inp["fs"]
    x = np.sin(2 * math.pi * inp["f1"] * t) + inp["a2"] * np.sin(2 * math.pi * inp["f2"] * t)
    sa = SpectralAnalyzer(sampling_rate=inp["fs"])
    peaks = sa.find_peaks(sa.compute_spectrum(x, detrend="none"), threshold=inp["threshold"],
                          min_distance=inp["min_distance"])
    return {"n_peaks": len(peaks)}


_FILTER_UNITS = {
    "filter_type": "-", "order": "-", "btype": "-", "fc": "Hz", "fc_high": "Hz", "fs": "Hz",
    "f_eval": "Hz", "rp": "dB", "rs": "dB", "gain": "-",
}


@adapter("filter_response", _FILTER_UNITS)
def _filter_response(inp: dict) -> dict:
    """FrequencyFilter.design_filter then get_frequency_response at f_eval."""
    from digitalmodel.signal_processing.signal_analysis.filters.frequency import FrequencyFilter

    ff = FrequencyFilter(inp["filter_type"], inp["order"])
    cutoff = (inp["fc"], inp["fc_high"]) if "fc_high" in inp else inp["fc"]
    kwargs = {k: inp[k] for k in ("rp", "rs") if k in inp}
    b, a = ff.design_filter(cutoff, inp["fs"], inp.get("btype", "lowpass"), **kwargs)
    _, h = ff.get_frequency_response(b, a, worN=np.array([inp["f_eval"]]), fs=inp["fs"])
    return {"gain": float(abs(h[0]))}


_FILTFILT_UNITS = {"order": "-", "fc": "Hz", "fs": "Hz", "f_signal": "Hz", "N": "-",
                   "zero_phase": "-", "gain": "-"}


@adapter("lowpass_steady_gain", _FILTFILT_UNITS)
def _lowpass_steady_gain(inp: dict) -> dict:
    """FrequencyFilter.lowpass_filter on a unit cosine; peak of the middle half."""
    from digitalmodel.signal_processing.signal_analysis.filters.frequency import FrequencyFilter

    n = int(inp["N"])
    x = np.cos(2 * math.pi * inp["f_signal"] * np.arange(n) / inp["fs"])
    y = FrequencyFilter("butterworth", inp["order"]).lowpass_filter(
        x, inp["fc"], inp["fs"], zero_phase=inp.get("zero_phase", True))
    return {"gain": float(np.max(np.abs(y[n // 4: 3 * n // 4])))}


_FFT_FILTER_UNITS = {"fs": "Hz", "N": "-", "k_keep": "-", "k_drop": "-", "low": "Hz",
                     "high": "Hz", "max_error": "m"}


@adapter("fft_filter", _FFT_FILTER_UNITS)
def _fft_filter(inp: dict) -> dict:
    """FrequencyFilter.fft_filter on cos(bin k_keep) + 0.5 cos(bin k_drop); error vs kept cosine."""
    from digitalmodel.signal_processing.signal_analysis.filters.frequency import FrequencyFilter

    n = int(inp["N"])
    i = np.arange(n)
    keep = np.cos(2 * math.pi * inp["k_keep"] * i / n)
    x = keep + 0.5 * np.cos(2 * math.pi * inp["k_drop"] * i / n)
    y = FrequencyFilter().fft_filter(x, inp["fs"], low_cutoff=inp.get("low"),
                                     high_cutoff=inp.get("high"))
    return {"max_error": float(np.max(np.abs(y - keep)))}


_SINE_STATS_UNITS = {"A": "m", "k": "-", "N": "-", "phase_deg": "deg", "rms": "m",
                     "crest_factor": "-", "kurtosis": "-", "skewness": "-", "std": "m",
                     "zero_crossings": "-", "envelope_min": "m", "envelope_max": "m",
                     "up_crossings": "-"}


@adapter("sine_statistics", _SINE_STATS_UNITS)
def _sine_statistics(inp: dict) -> dict:
    """TimeSeriesProcessor statistics, envelope and up-crossings of A sin(2 pi k n / N + phase)."""
    from digitalmodel.signal_processing.signal_analysis import TimeSeriesProcessor

    n = int(inp["N"])
    x = inp["A"] * np.sin(2 * math.pi * inp["k"] * np.arange(n) / n
                          + math.radians(inp.get("phase_deg", 0.0)))
    tp = TimeSeriesProcessor()
    st = tp.calculate_statistics(x)
    env, _ = tp.calculate_envelope(x)
    out = {key: float(st[key]) for key in ("rms", "crest_factor", "kurtosis", "skewness", "std")}
    out.update({"zero_crossings": int(st["zero_crossings"]), "envelope_min": float(env.min()),
                "envelope_max": float(env.max()),
                "up_crossings": len(tp.find_zero_crossings(x, "positive"))})
    return out


_CROSSING_UNITS = {"signal": "m", "direction": "-", "count": "-", "zero_crossings": "-"}


@adapter("zero_crossings", _CROSSING_UNITS)
def _zero_crossings(inp: dict) -> dict:
    """TimeSeriesProcessor.find_zero_crossings count and calculate_statistics zero_crossings."""
    from digitalmodel.signal_processing.signal_analysis import TimeSeriesProcessor

    tp = TimeSeriesProcessor()
    x = np.asarray(inp["signal"], dtype=float)
    return {"count": len(tp.find_zero_crossings(x, inp.get("direction", "both"))),
            "zero_crossings": int(tp.calculate_statistics(x)["zero_crossings"])}


_RAINFLOW_UNITS = {"signal": "MPa", "r3": "cycles", "r4": "cycles", "r6": "cycles",
                   "r8": "cycles", "r9": "cycles", "total": "cycles", "damage": "-",
                   "A": "MPa3", "m": "-"}


@adapter("rainflow_by_range", _RAINFLOW_UNITS)
def _rainflow_by_range(inp: dict) -> dict:
    """RainflowCounter.count_cycles grouped by range (the ASTM E1049 summary table),
    then FatigueDamageCalculator (Miner) on the counted cycles with N = A S^-m."""
    from digitalmodel.signal_processing.signal_analysis import RainflowCounter
    from digitalmodel.signal_processing.signal_analysis.fatigue.damage import (
        FatigueDamageCalculator,
    )

    cycles = RainflowCounter().count_cycles(inp["signal"], extract_info=False)
    by_range = cycles.groupby("range")["count"].sum()
    out = {f"r{int(r)}": float(c) for r, c in by_range.items() if float(r).is_integer()}
    out["total"] = float(cycles["count"].sum())
    if "A" in inp:
        out["damage"] = FatigueDamageCalculator("miners").calculate_damage(
            cycles, {"type": "power_law", "A": inp["A"], "m": inp["m"]})["total_damage"]
    return out


_LHS_UNITS = {"n_samples": "-", "seed": "-", "strata": "-"}


@adapter("lhs_strata", _LHS_UNITS)
def _lhs_strata(inp: dict) -> dict:
    """sample_lhs through a U(0, 1) prior: strata 0..n-1 holding exactly one sample."""
    from digitalmodel.uncertainty import Prior, sample_lhs

    n = int(inp["n_samples"])
    s = sample_lhs([Prior(name="u", dist="uniform", low=0.0, high=1.0)], n, int(inp["seed"]))
    return {"strata": _strata_with_one_sample(s["u"].to_numpy(), n)}


def _strata_with_one_sample(u: np.ndarray, n: int) -> int:
    """Number of the strata [i/n, (i+1)/n), i = 0..n-1, holding exactly one sample.

    It equals n only when the samples fill indices 0..n-1 once each: a value
    outside [0, 1), a NaN or a repeated stratum lowers the count, so a shifted
    set with the right cardinality does not pass. A column that is not exactly
    n values long raises ValueError (an LHS design has n points), so extra
    invalid rows cannot be dropped silently; the runner reports it as a failure.
    """
    if not _integer(n, 1):
        raise ValueError("LHS sample count must be a positive integer")
    if not isinstance(u, np.ndarray) and not all(_real(x) for x in u):
        raise ValueError("LHS samples must be real numbers")
    u = np.asarray(u)
    if u.dtype.kind not in "iuf" or u.shape != (int(n),):
        raise ValueError(f"LHS column has shape {u.shape}, expected ({int(n)},)")
    # Compare with the boundaries i/n directly: floor(u * n) can round a value
    # just below a boundary up into the next stratum (0.8999999999999999 * 10 = 9.0).
    edges = np.arange(int(n) + 1) / int(n)
    idx = np.searchsorted(edges, u[np.isfinite(u)], side="right") - 1
    counts = np.bincount(idx[(idx >= 0) & (idx < n)].astype(np.int64), minlength=n)
    return int(np.sum(counts == 1))


_JONSWAP_UNITS = {"hs": "m", "tp": "s", "gamma": "-", "n_bins": "-", "m0_bins": "m2",
                  "ratio_above": "-", "ratio_below": "-"}


@adapter("jonswap", _JONSWAP_UNITS)
def _jonswap(inp: dict) -> dict:
    """motion_forecast.wave_source: bin_spectrum variance and jonswap_spectrum shape ratios.

    ratio_above = S(wp) / S(1.2 wp) and ratio_below = S(wp) / S(0.8 wp) do not
    depend on the Hs normalisation, so they test the peak shape and sigma split.
    """
    from digitalmodel.motion_forecast.wave_source import bin_spectrum, jonswap_spectrum

    wp = 2 * math.pi / inp["tp"]
    n = int(inp.get("n_bins", 32))
    edges = np.linspace(0.4 * wp, 3.2 * wp, n + 1)
    omega = 0.5 * (edges[:-1] + edges[1:])
    s = bin_spectrum(omega, np.diff(edges), inp["hs"], inp["tp"], inp["gamma"])
    below, peak, above = jonswap_spectrum(
        np.array([0.8 * wp, wp, 1.2 * wp]), inp["hs"], inp["tp"], inp["gamma"])
    out = {"m0_bins": float(np.sum(s * np.diff(edges)))}
    if above > 0 and below > 0:
        out.update({"ratio_above": float(peak / above), "ratio_below": float(peak / below)})
    return out


_REFUSAL_UNITS = {"target": "-", "kwargs": "-", "instance": "-", "outcome": "-"}


@adapter("refusal", _REFUSAL_UNITS)
def _refusal(inp: dict) -> dict:
    """Call target(**kwargs); outcome is the exception class name, or 'returned'.

    For a method, ``instance`` builds the object and ``target`` names the method.
    """
    if "instance" in inp:
        func = getattr(_build(inp["instance"]), inp["target"])
    else:
        func = _resolve(inp["target"])
    kwargs = {k: _build(v) for k, v in inp["kwargs"].items()}
    try:
        func(**kwargs)
    except Exception as exc:  # the class of the refusal is the result
        return {"outcome": type(exc).__name__}
    return {"outcome": "returned"}


# ---------------------------------------------------------------------------
# Comparison and reporting
# ---------------------------------------------------------------------------
def _within(actual: Any, expected: Any, tol: dict) -> tuple[bool, float | None]:
    if isinstance(expected, (bool, str)) or expected is None:
        return isinstance(actual, type(expected)) and actual == expected, None
    if not _real(actual) or not _real(expected):
        return False, None
    if any(not _real(t) or not math.isfinite(t) or t < 0 for t in tol.values()):
        return False, None
    if isinstance(actual, (int, np.integer)) and isinstance(expected, (int, np.integer)):
        error = int(actual) - int(expected)
        expected = int(expected)
    else:
        if not math.isfinite(actual) or not math.isfinite(expected):
            return False, math.inf
        error = float(actual) - expected
    rel = abs(error) / abs(expected) if expected else (math.inf if error else 0.0)
    limit_ok = False
    if "abs" in tol and abs(error) <= tol["abs"]:
        limit_ok = True
    if "rel" in tol and rel <= tol["rel"]:
        limit_ok = True
    return limit_ok, rel


def _tolerance_for(case: dict, name: str) -> dict:
    tol = case.get("tolerance", {"rel": 1e-6})
    if name in tol and isinstance(tol[name], dict):
        return tol[name]
    return {k: v for k, v in tol.items() if k in ("rel", "abs")}


def _check_units(case: dict) -> None:
    units = case.get("units") or {}
    keys = set(case.get("expected", {}))
    if "adapter" in case:
        keys |= set(case.get("inputs", {}))
        _, declared = ADAPTERS[case["adapter"]]
        for key in keys:
            if key not in declared:
                raise ValueError(f"unknown adapter field {key!r}")
            if key in units and units[key] != declared[key]:
                raise ValueError(f"unit of {key!r} is {units[key]!r}; adapter takes {declared[key]!r}")
    else:
        keys |= set(case.get("kwargs", {}))
    missing = sorted(k for k in keys if k not in units)
    if missing:
        raise ValueError(f"units missing for {missing}")


def _no_numeric_strings(value: Any, where: str) -> None:
    """PyYAML reads 1.0e8 (no exponent sign) as a string; refuse it."""
    if isinstance(value, str):
        try:
            float(value)
        except ValueError:
            return
        raise ValueError(f"{where}: {value!r} is a string; write numbers like 1.0e+8")
    if isinstance(value, dict):
        for key, item in value.items():
            _no_numeric_strings(item, f"{where}.{key}")
    elif isinstance(value, list):
        for index, item in enumerate(value):
            _no_numeric_strings(item, f"{where}[{index}]")


def run_case(case: dict) -> dict:
    """Run one case; return its outputs, comparison rows and verdict."""
    if not case.get("expected"):
        raise ValueError("expected must name at least one output")
    _check_units(case)
    for key in ("args", "kwargs", "inputs", "expected", "instance"):
        _no_numeric_strings(case.get(key), key)
    if "adapter" in case:
        fn, _ = ADAPTERS[case["adapter"]]
        result = fn(dict(case["inputs"]))
        outputs = {name: result[name] for name in case["expected"]}
    else:
        target = case["call"]
        if "instance" in case:
            _module, _, attr = target.partition(":")
            _cls, _, member = attr.rpartition(".")
            obj = getattr(_build(case["instance"]), member)
            result = obj(*[_build(v) for v in case.get("args", [])],
                         **{k: _build(v) for k, v in case.get("kwargs", {}).items()}) \
                if callable(obj) else obj
        else:
            func = _resolve(target)
            result = func(*[_build(v) for v in case.get("args", [])],
                          **{k: _build(v) for k, v in case.get("kwargs", {}).items()})
        paths = case.get("outputs", {})
        outputs = {name: _extract(result, paths.get(name, name if paths else ""))
                   for name in case["expected"]}
    rows = []
    for name, expected in case["expected"].items():
        ok, rel = _within(outputs[name], expected, _tolerance_for(case, name))
        rows.append({"output": name, "expected": expected, "actual": outputs[name],
                     "rel_error": rel, "passes": ok})
    return {"id": case["id"], "passes": all(r["passes"] for r in rows), "rows": rows,
            "assumed": bool(case.get("assumed"))}


def load_cases(path: Path = DEFAULT_CASES) -> list[dict]:
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    cases = data["cases"]
    if not cases:
        raise ValueError("empty case list")
    if any(not isinstance(c.get("assumed", False), bool) for c in cases):
        raise ValueError("assumed must be a boolean")
    ids = [c["id"] for c in cases]
    duplicates = {i for i in ids if ids.count(i) > 1}
    if duplicates:
        raise ValueError(f"duplicate case ids: {sorted(duplicates)}")
    return cases


def run(cases: list[dict]) -> list[dict]:
    results = []
    for case in cases:
        try:
            results.append(run_case(case))
        except Exception as exc:  # a crash is a failing case, reported with its error
            results.append({"id": case["id"], "passes": False, "rows": [],
                            "assumed": bool(case.get("assumed")),
                            "error": f"{type(exc).__name__}: {exc}"})
    return results


def _fmt(value: Any) -> str:
    if isinstance(value, float):
        return f"{value:.6g}"
    return str(value)


def report(results: list[dict], out=sys.stdout) -> int:
    """Print every case; return the pass count over scored (not assumed) cases."""
    scored = [r for r in results if not r.get("assumed")]
    passed = sum(r["passes"] for r in scored)
    for r in results:
        tag = ("PASS" if r["passes"] else "FAIL") + (" (assumed, not scored)" if r.get("assumed") else "")
        if "error" in r:
            print(f"{tag}  {r['id']}: {r['error']}", file=out)
            continue
        worst = max((row["rel_error"] or 0.0 for row in r["rows"]), default=0.0)
        print(f"{tag}  {r['id']}  max rel error {worst:.2e}", file=out)
        for row in r["rows"]:
            if not row["passes"]:
                print(f"        {row['output']}: expected {_fmt(row['expected'])}, "
                      f"got {_fmt(row['actual'])}", file=out)
    print(f"\n{passed}/{len(scored)} cases pass", file=out)
    return passed


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--cases", type=Path, default=DEFAULT_CASES)
    parser.add_argument("--id", action="append", help="run only these case ids")
    parser.add_argument("--strict", action="store_true", help="exit 1 if any case fails")
    args = parser.parse_args(argv)
    try:
        cases = load_cases(args.cases)
    except ValueError as exc:
        parser.error(str(exc))
    if args.id:
        known = {c["id"] for c in cases}
        unknown = [i for i in args.id if i not in known]
        if unknown:  # a stale or renamed id must not shrink a strict run silently
            parser.error(f"unknown case id(s): {', '.join(unknown)}")
        cases = [c for c in cases if c["id"] in set(args.id)]
    results = run(cases)
    passed = report(results)
    scored = sum(not r.get("assumed") for r in results)
    return 1 if args.strict and passed < scored else 0


if __name__ == "__main__":
    sys.exit(main())
