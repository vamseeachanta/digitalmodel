# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Instrument-response removal from poles and zeros (#1186).

The response is the SEED poles-and-zeros form with the Laplace transform in
rad/s (SEED Reference Manual v2.4, Appendix C, eq. 6; blockette 53 with
transfer function type A, scaled by the blockette 58 sensitivity):

    H(f) = sensitivity * a0 * prod(s - z_k) / prod(s - p_k),   s = 2*pi*i*f,

with ``sensitivity`` in recorded units (counts) per ground-motion unit and
``a0`` the normalization factor of the poles and zeros. Poles and zeros are
passed as rows of (real, imaginary) in rad/s.

``remove_response`` divides the record's FFT by the sampled response. At DC
and, for even lengths, at Nyquist, the forward ``numpy.fft.irfft`` retains
only the real part of H. Use that signed real gain before computing the
water level. A real part within the rounding error of the product, below
8 * (number of roots + 1) * eps * |H|, is taken as zero, so equivalent pole
orderings give the same result. For odd lengths the last bin retains its complex response.

Following ObsPy's ``obspy.signal.invsim.invert_spectrum``, raise nonzero
magnitudes below max|H| * 10**(-dB/20) to that floor, preserving phase.
A zero gain removes the line. If all gains vanish, recovery is impossible.
The FFT treats the record as periodic. The caller should remove the mean
and taper first. No padding or pre-filtering is applied. StationXML and
miniSEED metadata support via a planned optional obspy extra remains open
in #1186.
"""

from __future__ import annotations

import numpy as np

from digitalmodel.common.validate import finite_values, positive

# Safety factor on the per-root rounding bound used at the real endpoints.
_ROUNDING_FACTOR = 8.0


def _roots(name: str, values: object) -> np.ndarray:
    """Read the named roots as pairs of finite real coordinates in rad/s.

    Roots must be real or conjugate pairs. Empty inputs have shape (0,) or (0, 2).
    """
    rows = finite_values(name, values)
    if rows.shape == (0,):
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

    frequency_hz is a 1-D array of finite nonnegative real frequencies.
    zeros and poles are finite real coordinate pairs (real, imaginary) in
    rad/s. Either may be empty, as [] or an array of shape (0, 2). Complex
    roots must occur in conjugate pairs and poles must have negative real
    parts. a0 and sensitivity are finite positive real scalars.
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
    """Recover ground motion from a uniformly sampled record in counts.

    record is a 1-D array of at least two finite real samples. time_step_s
    and water_level_db are finite positive real scalars. The calibration
    inputs follow ``paz_response``. At least one FFT bin must have nonzero
    gain after accounting for the real endpoints.
    """
    dt = positive("time_step_s", time_step_s)
    values = finite_values("record", record)
    if values.ndim != 1 or values.size < 2:
        raise ValueError("record must be a 1-D array of at least two samples")
    level_db = positive("water_level_db", water_level_db)
    frequency = np.fft.rfftfreq(values.size, dt)
    z = _roots("zeros", zeros)
    p = _roots("poles", poles)
    response = paz_response(frequency, zeros, poles, a0=a0, sensitivity=sensitivity)
    # At real-only bins the forward irfft applies Re(H), so invert that gain.
    # Each of the z.size + p.size factors and the final division round with
    # relative error of order eps, so |Re(H)| below _ROUNDING_FACTOR * (roots
    # + 1) * eps * |H| cannot be told from zero: treat it as zero. Otherwise
    # rounding noise of opposite sign, set by the root order, is inverted.
    tolerance = _ROUNDING_FACTOR * (z.size + p.size + 1) * np.finfo(float).eps
    endpoints = [0, -1] if values.size % 2 == 0 else [0]
    for k in endpoints:
        real = response[k].real
        response[k] = 0.0 if abs(real) <= tolerance * abs(response[k]) else real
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
