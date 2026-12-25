"""Time-domain spectral matching of a record to a target spectrum (#1184).

Each iteration measures, for every target period T_i, the oscillator's peak
pseudo-acceleration R_i = w_i² u_i(t_i), signed, at its peak time t_i, and
the shortfall dR_i = (Q_i - |R_i|) * sign(R_i) against the target Q_i. One
wavelet per period, centred on t_j, is added to the record with amplitudes b
solving C b = dR, where C_ij is the response of oscillator i at t_i to a
unit wavelet j. The response is linear in the record, so the update closes
every shortfall at the old peak times; peaks move, hence the iteration.

Wavelet (improved tapered cosine), with tau = t - t_j + dt_j:

    f_j(t) = cos(w'_j tau) * exp(-(tau / g_j)²),
    w'_j = w_j sqrt(1 - zeta²),  dt_j = atan(sqrt(1 - zeta²) / zeta) / w'_j,
    g_j = 1.178 * f_j^-0.93 (f_j in Hz).

Basis (assumed, not checked against the source; the paper could not be
opened): Al Atik and Abrahamson (2010), "An improved method for
nonstationary spectral matching", Earthquake Spectra 26(3), 601-617. A
wavelet that runs past either end of the record is cut there, which can
leave a small velocity or displacement drift; baseline correction
(:mod:`digitalmodel.seismic.baseline`) is left to the caller.
"""

from __future__ import annotations

import math
from dataclasses import dataclass

import numpy as np

from digitalmodel.common.validate import finite_values, in_range, positive
from digitalmodel.seismic.sdof import integrate_sdof


@dataclass(frozen=True)
class SpectralMatch:
    """Matched record, its PSA at the target periods and the match state."""

    acceleration_m_s2: np.ndarray
    psa_m_s2: np.ndarray
    max_abs_ln_misfit: float
    iterations: int
    converged: bool


def _peaks(time, acc, periods, zeta):
    index = np.empty(periods.size, dtype=int)
    value = np.empty(periods.size)
    for i, period in enumerate(periods):
        u = integrate_sdof(time, acc, natural_period_s=float(period),
                           damping_ratio=zeta).relative_displacement_m
        index[i] = int(np.argmax(np.abs(u)))
        value[i] = (2.0 * math.pi / period) ** 2 * u[index[i]]
    return index, value


def _wavelet(time, centre, period, zeta):
    w_damped = 2.0 * math.pi / period * math.sqrt(1.0 - zeta * zeta)
    tau = time - centre + math.atan(math.sqrt(1.0 - zeta * zeta) / zeta) / w_damped
    return np.cos(w_damped * tau) * np.exp(-((tau / (1.178 * period ** 0.93)) ** 2))


def match_to_target_spectrum(
    time_s: list[float] | np.ndarray,
    ground_acceleration_m_s2: list[float] | np.ndarray,
    periods_s: list[float] | np.ndarray,
    target_psa_m_s2: list[float] | np.ndarray,
    *,
    damping_ratio: float = 0.05,
    tolerance_ln: float = 0.05,
    max_iterations: int = 20,
) -> SpectralMatch:
    """Adjust the record with wavelets until its PSA matches the target.

    Accepted inputs: time_s and ground_acceleration_m_s2 as for
    :func:`digitalmodel.seismic.sdof.integrate_sdof`, with a record that
    is not zero at every sample. periods_s is a non-empty 1-D array of
    distinct finite periods > 0 (s), each at least 10 time steps;
    target_psa_m_s2 has one finite ordinate > 0 per period, in m/s².
    damping_ratio lies in the open interval (0, 1). tolerance_ln > 0 is the
    largest |ln(PSA / target)| that counts as matched; a misfit within
    rel_tol 1e-9 of it counts as on it. max_iterations is a Python or NumPy
    integer >= 1. Booleans, complex, masked entries, time values, NaN,
    infinity, None and text are refused for every input.

    Returns the matched record even when not converged; check ``converged``.

    Raises:
        ValueError: Any input outside the domain above.
    """
    time = finite_values("time_s", time_s)
    acc = finite_values("ground_acceleration_m_s2", ground_acceleration_m_s2)
    periods = finite_values("periods_s", periods_s)
    target = finite_values("target_psa_m_s2", target_psa_m_s2)
    if periods.ndim != 1 or periods.size == 0 or np.any(periods <= 0.0):
        raise ValueError("periods_s must be a non-empty 1-D array of positive periods")
    if np.unique(periods).size != periods.size:
        raise ValueError("periods_s must be distinct")
    if target.shape != periods.shape or np.any(target <= 0.0):
        raise ValueError("target_psa_m_s2 needs one positive ordinate per period")
    zeta = in_range("damping_ratio", damping_ratio, 0.0, 1.0,
                    low_inclusive=False, high_inclusive=False)
    tol = positive("tolerance_ln", tolerance_ln)
    if isinstance(max_iterations, (bool, np.bool_)) or not isinstance(
        max_iterations, (int, np.integer)
    ):
        raise ValueError(f"max_iterations must be an integer, got {max_iterations!r}")
    limit = int(positive("max_iterations", max_iterations))
    if time.ndim == 1 and time.size >= 2:
        if time[1] - time[0] > periods.min() / 10.0 * (1.0 + 1e-9):
            raise ValueError("time step exceeds T/10 for the shortest period")
    if acc.ndim == 1 and acc.size and not np.any(acc):
        raise ValueError("ground_acceleration_m_s2 must not be zero at every sample")
    acc = acc.copy()
    iterations = 0
    while True:
        index, peak = _peaks(time, acc, periods, zeta)
        misfit = float(np.max(np.abs(np.log(np.abs(peak) / target))))
        matched = misfit < tol or math.isclose(misfit, tol, rel_tol=1e-9)
        if matched or iterations == limit:
            return SpectralMatch(acc, np.abs(peak), misfit, iterations, matched)
        wavelets = [_wavelet(time, time[k], p, zeta) for k, p in zip(index, periods)]
        response = np.empty((periods.size, periods.size))
        for j, wave in enumerate(wavelets):
            for i, period in enumerate(periods):
                u = integrate_sdof(time, wave, natural_period_s=float(period),
                                   damping_ratio=zeta).relative_displacement_m
                response[i, j] = (2.0 * math.pi / period) ** 2 * u[index[i]]
        shortfall = (target - np.abs(peak)) * np.sign(peak)
        amplitude = np.linalg.lstsq(response, shortfall, rcond=None)[0]
        acc = acc + np.sum(amplitude[:, None] * np.array(wavelets), axis=0)
        iterations += 1
