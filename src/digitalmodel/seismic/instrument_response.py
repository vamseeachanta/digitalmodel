# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Instrument-response removal from poles and zeros (#1186).

The response is the SEED poles-and-zeros form with the Laplace transform in
rad/s (SEED Reference Manual v2.4, Appendix C, eq. 6; blockette 53 with
transfer function type A, scaled by the blockette 58 sensitivity):

    H(f) = sensitivity * a0 * prod(s - z_k) / prod(s - p_k),   s = 2*pi*i*f,

with ``sensitivity`` in recorded units (counts) per ground-motion unit and
``a0`` the normalization factor of the poles and zeros. Poles and zeros are
passed as rows of (real, imaginary) in rad/s, so every input is a real array.

``remove_response`` divides the record's FFT by H(f) on the FFT frequencies.
A water level keeps the division bounded where |H| is small, following the
ObsPy ``obspy.signal.invsim.invert_spectrum`` convention: each nonzero |H|
below max|H| * 10**(-dB/20) is raised to that level with its phase kept, and
a line where |H| is exactly zero gets an inverse of zero (the line is removed). The record is not detrended, tapered, padded or pre-filtered here; the
FFT treats it as periodic, so the caller should remove the mean and taper it
first. Reading StationXML or miniSEED metadata (the optional obspy extra) is
not done here and stays open in #1186.
"""

from __future__ import annotations

import numpy as np

from digitalmodel.common.validate import finite_values, positive


def _roots(name: str, values: object) -> np.ndarray:
    """Rows of (real, imaginary) in rad/s as complex roots; an empty list is none."""
    rows = finite_values(name, values)
    if rows.size == 0:
        return np.empty(0, dtype=complex)
    if rows.ndim != 2 or rows.shape[1] != 2:
        raise ValueError(f"{name} must be rows of (real, imaginary) in rad/s")
    roots = rows[:, 0] + 1j * rows[:, 1]
    # A real instrument's roots are real or come in conjugate pairs.
    if not np.allclose(np.sort_complex(roots), np.sort_complex(roots.conj()), rtol=1e-9, atol=0.0):
        raise ValueError(f"{name} must be real or in complex-conjugate pairs")
    return roots


def paz_response(
    frequency_hz: list[float] | np.ndarray,
    zeros: list[list[float]] | np.ndarray,
    poles: list[list[float]] | np.ndarray,
    *,
    a0: float,
    sensitivity: float,
) -> np.ndarray:
    """Complex response H(f) in recorded units per ground-motion unit.

    frequency_hz: finite, >= 0, 1-D. zeros: finite rows (real, imag) rad/s.
    poles: finite rows with real part < 0 (a stable instrument). Complex
    zeros and poles must come in conjugate pairs. a0 and
    sensitivity: finite and positive.
    """
    frequency = finite_values("frequency_hz", frequency_hz)
    if frequency.ndim != 1 or (frequency < 0.0).any():
        raise ValueError("frequency_hz must be a 1-D array of values >= 0")
    z = _roots("zeros", zeros)
    p = _roots("poles", poles)
    if (p.real >= 0.0).any():
        raise ValueError("poles must have a negative real part (stable instrument)")
    gain = positive("sensitivity", sensitivity) * positive("a0", a0)
    s = 2j * np.pi * frequency
    numerator = np.prod(s[:, None] - z[None, :], axis=1)
    denominator = np.prod(s[:, None] - p[None, :], axis=1)
    return gain * numerator / denominator


def remove_response(
    time_step_s: float,
    record: list[float] | np.ndarray,
    zeros: list[list[float]] | np.ndarray,
    poles: list[list[float]] | np.ndarray,
    *,
    a0: float,
    sensitivity: float,
    water_level_db: float,
) -> np.ndarray:
    """Ground motion from a uniformly sampled record; see the module docstring.

    record: finite, 1-D, at least two samples. water_level_db: finite, > 0.
    Other inputs as ``paz_response``.
    """
    dt = positive("time_step_s", time_step_s)
    values = finite_values("record", record)
    if values.ndim != 1 or values.size < 2:
        raise ValueError("record must be a 1-D array of at least two samples")
    level_db = positive("water_level_db", water_level_db)
    frequency = np.fft.rfftfreq(values.size, dt)
    response = paz_response(frequency, zeros, poles, a0=a0, sensitivity=sensitivity)
    magnitude = np.abs(response)
    floor = float(magnitude.max()) * 10.0 ** (-level_db / 20.0)
    if floor <= 0.0:
        raise ValueError("the response is zero at every FFT frequency")
    clipped = response.copy()
    raised = (magnitude < floor) & (magnitude > 0.0)
    clipped[raised] *= floor / magnitude[raised]
    inverse = np.zeros_like(clipped)
    nonzero = magnitude > 0.0
    inverse[nonzero] = 1.0 / clipped[nonzero]
    return np.fft.irfft(np.fft.rfft(values) * inverse, n=values.size)
