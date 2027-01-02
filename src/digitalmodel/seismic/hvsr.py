# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Horizontal-to-vertical spectral ratio (HVSR) of three-component ambient noise.

Method (#1186), in the order applied:

1. Split the three uniformly sampled components (north, east, vertical) into
   consecutive non-overlapping windows of ``window_length_s``; samples left
   over at the end are dropped. At least two windows are required, because
   the window statistics below need a sample standard deviation.
2. In each window remove the mean, apply a Tukey (cosine) taper of the given
   fraction and take the FFT amplitude of each component.
3. Smooth each amplitude spectrum with the Konno and Ohmachi (1998) window
   (BSSA 88(1), 228-241), evaluated at the requested output frequencies fc:

       W(f, fc) = [sin(b*log10(f/fc)) / (b*log10(f/fc))]**4,  W(fc, fc) = 1,
       S(fc) = sum(W*|X|) / sum(W)   over FFT frequencies f > 0.

   The bandwidth coefficient b is a caller choice; no value is assumed.
   The weight formula is assumed from the Konno and Ohmachi (1998) paper, not
   checked against the publication: only its bibliographic record was
   confirmed (doi:10.1785/BSSA0880010228).
4. Combine the two horizontals, as the geometric mean sqrt(N*E) or the
   quadratic mean sqrt((N**2 + E**2)/2), and divide by the vertical
   (Nakamura, 1989, QR of RTRI 30(1), 25-33). This citation is assumed, not
   checked against the publication: no publisher or bibliographic record of
   the paper was confirmed.
5. Statistics across windows treat the amplitude and f0 as lognormal (Cox,
   Cheng, Vantassel and Manuel, 2020, Geophys. J. Int. 221(3), 2170-2183):
   median curve exp(mean(ln A)), sigma_ln = std(ln A), and the same for the
   per-window peak frequency f0_i. The sample standard deviation (ddof = 1) is
   this module's choice, not taken from Cox et al. (2020), whose publisher
   page does not state the estimator. f0_i is the output frequency
   of the largest ratio inside the caller's search band. The peak of the
   median curve inside the band is reported separately.

Not done here (open in #1186): the SESAME (2004) reliability and clear-peak
criteria and frequency-domain window rejection. Remove each component's
response first with ``instrument_response``. SESAME thresholds were not
checked against the guideline, so no criterion is evaluated or implied.
"""

from __future__ import annotations

from dataclasses import dataclass

import numpy as np

from digitalmodel.common.validate import finite_values, in_range, positive

HORIZONTAL_COMBINATIONS = ("geometric_mean", "quadratic_mean")


@dataclass(frozen=True)
class HVSRResult:
    """H/V curves per window and their lognormal statistics."""

    frequency_hz: np.ndarray
    window_curves: np.ndarray  # shape (n_windows, n_frequencies)
    median_curve: np.ndarray  # exp(mean(ln A)) across windows
    sigma_ln_curve: np.ndarray  # std(ln A), ddof = 1
    window_f0_hz: np.ndarray
    f0_median_hz: float  # exp(mean(ln f0_i))
    f0_sigma_ln: float  # std(ln f0_i), ddof = 1
    median_curve_peak_hz: float
    median_curve_peak_amplitude: float
    window_length_s: float
    n_windows: int
    horizontal_combination: str
    smoothing_b: float


def konno_ohmachi_weights(
    frequency_hz: list[float] | np.ndarray, center_hz: float, b: float
) -> np.ndarray:
    """Konno-Ohmachi weights W(f, fc); zero for f <= 0 (Konno and Ohmachi, 1998)."""
    frequency = finite_values("frequency_hz", frequency_hz)
    center = positive("center_hz", center_hz)
    b = positive("b", b)
    weights = np.zeros_like(frequency, dtype=float)
    valid = frequency > 0.0
    x = b * np.log10(frequency[valid] / center)
    with np.errstate(invalid="ignore", divide="ignore"):
        ratio = np.where(x == 0.0, 1.0, np.sin(x) / np.where(x == 0.0, 1.0, x))
    weights[valid] = ratio**4
    return weights


def konno_ohmachi_smooth(
    frequency_hz: list[float] | np.ndarray,
    amplitude: list[float] | np.ndarray,
    center_hz: list[float] | np.ndarray,
    b: float,
) -> np.ndarray:
    """Konno-Ohmachi smoothed amplitude at each centre frequency."""
    frequency = finite_values("frequency_hz", frequency_hz)
    values = finite_values("amplitude", amplitude)
    centers = finite_values("center_hz", center_hz)
    if frequency.ndim != 1 or values.shape != frequency.shape:
        raise ValueError("frequency_hz and amplitude must be 1-D arrays of equal length")
    if centers.ndim != 1 or centers.size == 0 or (centers <= 0.0).any():
        raise ValueError("center_hz must be a non-empty 1-D array of positive values")
    smoothed = np.empty(centers.size)
    for i, center in enumerate(centers):
        weights = konno_ohmachi_weights(frequency, float(center), b)
        total = weights.sum()
        if total <= 0.0:
            raise ValueError(f"no spectral line carries weight at {center!r} Hz")
        smoothed[i] = float(np.dot(weights, values) / total)
    return smoothed


def _tukey(n: int, fraction: float) -> np.ndarray:
    """Symmetric Tukey window: cosine tapers of total width fraction*(n-1) samples.

    w = 0.5*(1 + cos(pi*(2*k/(fraction*(n-1)) - 1))) for k <= fraction*(n-1)/2,
    mirrored at the end, 1 in between; fraction 0 is rectangular, 1 is Hann.
    """
    if fraction == 0.0:
        return np.ones(n)
    k = np.arange(n, dtype=float)
    span = fraction * (n - 1)
    taper = np.ones(n)
    rising = k <= span / 2.0
    falling = k >= (n - 1) - span / 2.0
    taper[rising] = 0.5 * (1.0 + np.cos(np.pi * (2.0 * k[rising] / span - 1.0)))
    taper[falling] = 0.5 * (1.0 + np.cos(np.pi * (2.0 * ((n - 1) - k[falling]) / span - 1.0)))
    return taper


def _combine(north: np.ndarray, east: np.ndarray, method: str) -> np.ndarray:
    if method == "geometric_mean":
        return np.sqrt(north * east)
    return np.sqrt((north**2 + east**2) / 2.0)


def hvsr(
    time_step_s: float,
    north: list[float] | np.ndarray,
    east: list[float] | np.ndarray,
    vertical: list[float] | np.ndarray,
    *,
    window_length_s: float,
    taper_fraction: float,
    smoothing_b: float,
    frequency_hz: list[float] | np.ndarray,
    horizontal_combination: str,
    f0_band_hz: tuple[float, float],
) -> HVSRResult:
    """H/V spectral ratio curves and lognormal statistics; see the module docstring."""
    dt = positive("time_step_s", time_step_s)
    components = [finite_values(name, values) for name, values in
                  (("north", north), ("east", east), ("vertical", vertical))]
    if any(c.ndim != 1 for c in components) or len({c.size for c in components}) != 1:
        raise ValueError("north, east and vertical must be 1-D arrays of equal length")
    window_length = positive("window_length_s", window_length_s)
    fraction = in_range("taper_fraction", taper_fraction, 0.0, 1.0)
    b = positive("smoothing_b", smoothing_b)
    if horizontal_combination not in HORIZONTAL_COMBINATIONS:
        raise ValueError(f"horizontal_combination must be one of {HORIZONTAL_COMBINATIONS}")
    centers = finite_values("frequency_hz", frequency_hz)
    nyquist = 0.5 / dt
    if centers.ndim != 1 or centers.size == 0:
        raise ValueError("frequency_hz must be a non-empty 1-D array")
    if (centers <= 0.0).any() or (centers > nyquist).any() or (np.diff(centers) <= 0.0).any():
        raise ValueError(f"frequency_hz must increase strictly within (0, {nyquist!r}] Hz")
    if len(f0_band_hz) != 2:
        raise ValueError("f0_band_hz must be (low, high) in Hz")
    low, high = (positive("f0_band_hz", value) for value in f0_band_hz)
    in_band = (centers >= low) & (centers <= high)
    if low >= high or not in_band.any():
        raise ValueError("f0_band_hz must be increasing and contain an output frequency")

    samples = int(round(window_length / dt))
    if samples < 2 or not np.isclose(samples * dt, window_length, rtol=1e-9, atol=0.0):
        raise ValueError("window_length_s must be a whole number (>= 2) of time steps")
    n_windows = components[0].size // samples
    if n_windows < 2:
        raise ValueError("the record must hold at least two windows")

    taper = _tukey(samples, fraction)
    fft_frequency = np.fft.rfftfreq(samples, dt)
    band_index = np.flatnonzero(in_band)
    curves = np.empty((n_windows, centers.size))
    for w in range(n_windows):
        spectra = []
        for component in components:
            segment = component[w * samples:(w + 1) * samples]
            # A rounded mean of identical samples can leak energy through the taper.
            if np.all(segment == segment[0]):
                spectra.append(np.zeros_like(centers))
                continue
            segment = (segment - segment.mean()) * taper
            amplitude = np.abs(np.fft.rfft(segment))
            spectra.append(konno_ohmachi_smooth(fft_frequency, amplitude, centers, b))
        north_s, east_s, vertical_s = spectra
        if (vertical_s <= 0.0).any():
            raise ValueError(f"vertical spectrum is zero in window {w}; H/V undefined")
        curves[w] = _combine(north_s, east_s, horizontal_combination) / vertical_s
    if (curves <= 0.0).any():
        raise ValueError("a horizontal spectrum is zero; ln(H/V) undefined")

    log_curves = np.log(curves)
    median_curve = np.exp(log_curves.mean(axis=0))
    sigma_ln_curve = log_curves.std(axis=0, ddof=1)
    window_f0 = centers[band_index[np.argmax(curves[:, band_index], axis=1)]]
    log_f0 = np.log(window_f0)
    peak = band_index[int(np.argmax(median_curve[band_index]))]
    return HVSRResult(
        frequency_hz=centers,
        window_curves=curves,
        median_curve=median_curve,
        sigma_ln_curve=sigma_ln_curve,
        window_f0_hz=window_f0,
        f0_median_hz=float(np.exp(log_f0.mean())),
        f0_sigma_ln=float(log_f0.std(ddof=1)),
        median_curve_peak_hz=float(centers[peak]),
        median_curve_peak_amplitude=float(median_curve[peak]),
        window_length_s=window_length,
        n_windows=n_windows,
        horizontal_combination=horizontal_combination,
        smoothing_b=b,
    )
