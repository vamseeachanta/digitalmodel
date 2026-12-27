"""Roll RAO re-damping: SDOF peak fit, static-roll back-out, amplitude-dependent damping.

Port of a legacy workbook pair (issue #7832). Plain arrays in and out:
periods ``T`` in s, complex RAOs per DOF with roll in **deg/m** and sway in
**m/m**, spectra as a callable ``S(f)`` in m^2/Hz with ``f`` in Hz, sea-state
duration in **h**.

Notation: ``sdof_factor(T, Tn, zeta) = 1 - (Tn/T)^2 + 2i zeta Tn/T`` and
``RAO = X/sdof_factor``, where ``X`` is the wave "static roll" excitation.

* (A1) :func:`fit_roll_sdof` finds ``(Tn, zeta0)`` from the two grid points at
  the roll peak; the static roll at the points just outside them is
  interpolated linearly in T. The workbook GRG solve starts at
  ``(T_peak, 0.02)`` and accepts ``|res_i| + |res_j| < 1e-3`` deg/m; otherwise,
  or for a zero roll RAO, the fit is "not available" and the roll RAO is left
  unmodified.
* (A2) :func:`static_roll` gives ``X = R sdof_factor(Tn, zeta0)``, with ``|X|``
  at the two peak points replaced by the lo-hi interpolation.
* (A3) :func:`resample_raos` interpolates amplitude and phase separately,
  linearly in T, held at the nearest end. Linear phase interpolation is wrong
  across a +/-180 deg wrap; ``phase_wrap="workbook"`` (default) keeps that
  behaviour, ``"unwrap"`` unwraps the phase first.
  :func:`resample_roll` rebuilds roll as ``X(T_out)/sdof_factor``.
* (B) :func:`redamp_roll` with ``zeta = (p + q phi_a)/(2 pi)``
  (:func:`roll_damping`, ``q`` per **degree** of roll amplitude), and
  :func:`sway_correction` ``sway - z (roll_new - roll_in) pi/180``.
* (C) :func:`linearised_roll_amplitude` solves ``s_v(phi_a) = phi_a 2 pi/Tn``
  with moments ``m_n = int S(f) |R(1/f)|^2 (2 pi f)^n df`` by the workbook
  quadrature (:func:`spectral_moments`).

References, all unconfirmed in this round: SDOF response, e.g. Journee and
Massie, *Offshore Hydromechanics* (TU Delft, 2001), ch. 6; equivalent linear
roll damping from extinction coefficients, IMO MSC.1/Circ.1200 and ITTC
7.5-02-07-04.5 (check whether p and q are per cycle or per half cycle in the
coefficients' source); Rayleigh extreme ``sigma sqrt(2 ln(3600 D/Tz))``, e.g.
DNV-RP-C205.
"""

from __future__ import annotations

from dataclasses import dataclass
import math
from typing import Callable

import numpy as np
from scipy.optimize import brentq, fsolve

__all__ = [
    "RollFit",
    "fit_roll_sdof",
    "linearised_roll_amplitude",
    "redamp_roll",
    "resample_raos",
    "resample_roll",
    "roll_damping",
    "sdof_factor",
    "spectral_moments",
    "static_roll",
    "sway_correction",
]

_FIT_TOLERANCE = 1e-3  # deg/m, workbook acceptance of |res_i| + |res_j|
_STATISTICS = ("std", "significant", "extreme")


def sdof_factor(T, Tn: float, zeta: float) -> np.ndarray:
    """SDOF dynamic factor ``1 - (Tn/T)^2 + 2i zeta Tn/T`` (T, Tn in s)."""
    r = Tn / np.asarray(T, float)
    return 1.0 - r * r + 2j * zeta * r


def roll_damping(p: float, q: float, phi_a: float) -> float:
    """Linear roll damping ratio ``(p + q phi_a)/(2 pi)``; phi_a in deg, q per deg."""
    return (p + q * phi_a) / (2.0 * math.pi)


@dataclass(frozen=True)
class RollFit:
    """Result of the roll peak fit; ``available`` is False when the RAO is left as is."""

    Tn: float
    zeta0: float
    available: bool
    reason: str = ""
    peak_index: int = -1
    second_index: int = -1
    lo_index: int = -1
    hi_index: int = -1


def _not_available(reason: str) -> RollFit:
    return RollFit(math.nan, math.nan, False, reason)


def _grid(T) -> np.ndarray:
    T = np.asarray(T, float)
    if T.ndim != 1 or T.size < 2 or not np.all(np.isfinite(T)) or np.any(T <= 0):
        raise ValueError("T must be a 1-D array of at least two positive finite periods")
    if np.unique(T).size != T.size:
        raise ValueError("T must contain distinct periods")
    return T


def _response(T, values):
    response = np.asarray(values, complex)
    if (response.shape != np.shape(T) or response.ndim > 1
            or np.ma.is_masked(values) or not np.isfinite(response).all()):
        raise ValueError("expected one finite response per period")
    return response


def fit_roll_sdof(T, roll_rao) -> RollFit:
    """Fit ``(Tn, zeta0)`` to the two grid points at the roll peak (step A1)."""
    T = _grid(T)
    amp = np.abs(_response(T, roll_rao))
    if not np.any(amp > 0):
        return _not_available("zero roll RAO: not modified")
    order = np.argsort(T)
    i = int(np.argmax(amp[order]))
    if i in (0, T.size - 1):
        return _not_available("roll peak at the end of the period grid: not available")
    j = i + 1 if amp[order[i + 1]] >= amp[order[i - 1]] else i - 1
    lo, hi = min(i, j) - 1, max(i, j) + 1
    if lo < 0 or hi >= T.size:
        return _not_available("no grid point outside the peak pair: not available")
    ti, tj, tl, th = (T[order[k]] for k in (i, j, lo, hi))
    ai, aj, al, ah = (amp[order[k]] for k in (i, j, lo, hi))

    def residuals(v):
        tn, zeta = v
        s_lo = al * abs(sdof_factor(tl, tn, zeta))
        s_hi = ah * abs(sdof_factor(th, tn, zeta))
        def x(t):
            return s_lo + (s_hi - s_lo) * (t - tl) / (th - tl)

        return [x(ti) / abs(sdof_factor(ti, tn, zeta)) - ai,
                x(tj) / abs(sdof_factor(tj, tn, zeta)) - aj]

    sol = fsolve(residuals, [ti, 0.02], xtol=1e-13)
    # Magnitude residuals are even in damping. Phase needs the passive root.
    tn, zeta = float(sol[0]), abs(float(sol[1]))
    # acceptance is the workbook residual test, not the solver's own flag
    if not (sum(abs(r) for r in residuals(sol)) < _FIT_TOLERANCE and tn > 0
            and math.isfinite(zeta)):
        return _not_available("peak fit did not converge: not available")
    return RollFit(tn, zeta, True, "", *(int(order[k]) for k in (i, j, lo, hi)))


def static_roll(T, roll_rao, fit: RollFit) -> np.ndarray:
    """Static roll ``X`` in deg/m on the input grid (step A2)."""
    T = _grid(T)
    roll = _response(T, roll_rao)
    if not fit.available:
        raise ValueError(f"no static roll: {fit.reason}")
    X = roll * sdof_factor(T, fit.Tn, fit.zeta0)
    a_lo, a_hi = abs(X[fit.lo_index]), abs(X[fit.hi_index])
    t_lo, t_hi = T[fit.lo_index], T[fit.hi_index]
    for k in (fit.peak_index, fit.second_index):
        amp = a_lo + (a_hi - a_lo) * (T[k] - t_lo) / (t_hi - t_lo)
        X[k] = amp * np.exp(1j * np.angle(X[k]))
    return X


def _interp(T, rao, T_out, phase_wrap: str) -> np.ndarray:
    order = np.argsort(T)
    t, r = T[order], _response(T, rao)[order]
    phase = np.angle(r)
    if phase_wrap == "unwrap":
        phase = np.unwrap(phase)
    elif phase_wrap != "workbook":
        raise ValueError("phase_wrap must be 'workbook' or 'unwrap'")
    amp = np.interp(T_out, t, np.abs(r))
    return amp * np.exp(1j * np.interp(T_out, t, phase))


def resample_raos(T_in, raos: dict, T_out, phase_wrap: str = "workbook") -> dict:
    """Resample each complex RAO (amplitude and phase linearly in T, ends held)."""
    T_in, T_out = _grid(T_in), np.asarray(T_out, float)
    return {k: _interp(T_in, v, T_out, phase_wrap) for k, v in raos.items()}


def resample_roll(T_in, roll_rao, T_out, fit: RollFit, phase_wrap: str = "workbook"):
    """Roll at ``T_out`` rebuilt as ``X(T_out)/sdof_factor`` (step A3).

    Plain interpolation is used where ``X = 0`` or when the fit is not available.
    """
    T_in, T_out = _grid(T_in), np.asarray(T_out, float)
    plain = _interp(T_in, roll_rao, T_out, phase_wrap)
    if not fit.available:
        return plain
    X = _interp(T_in, static_roll(T_in, roll_rao, fit), T_out, phase_wrap)
    rebuilt = X / sdof_factor(T_out, fit.Tn, fit.zeta0)
    return np.where(X != 0, rebuilt, plain)


def redamp_roll(T, X, Tn: float, zeta: float) -> np.ndarray:
    """Re-damped roll RAO ``X/sdof_factor(T, Tn, zeta)`` in deg/m (step B1)."""
    return _response(T, X) / sdof_factor(T, Tn, zeta)


def sway_correction(sway, roll_in, roll_new, z_lever: float) -> np.ndarray:
    """Sway at the RAO point, m/m: ``sway - z (roll_new - roll_in) pi/180`` (step B2).

    ``z_lever`` = z(CoG) - z(RAO reference point), m; roll in deg/m.
    """
    return (np.asarray(sway, complex)
            - z_lever * (np.asarray(roll_new, complex) - np.asarray(roll_in, complex))
            * math.pi / 180.0)


def spectral_moments(T, rao, spectrum: Callable, extend_s: float = 3.0) -> tuple:
    """``(m0, m2, m4)`` of ``S(f) |R|^2`` by the workbook quadrature.

    Grid extended by ``extend_s`` beyond the longest period with the RAO held;
    each interval split into thirds with ``|R|`` linear in T; trapezoid weights
    ``|df|/3`` at third points and ``|f_{k+1} - f_{k-1}|/6`` at grid points.
    """
    T = _grid(T)
    order = np.argsort(T)
    t = np.append(T[order], T[order][-1] + extend_s)
    a = np.abs(_response(T, rao))[order]
    a = np.append(a, a[-1])
    frac = np.array([0.0, 1.0 / 3.0, 2.0 / 3.0, 1.0])
    wfrac = np.array([1.0 / 6.0, 1.0 / 3.0, 1.0 / 3.0, 1.0 / 6.0])
    nodes = (t[:-1, None] + frac * np.diff(t)[:, None]).ravel()
    amps = (a[:-1, None] + frac * np.diff(a)[:, None]).ravel()
    weights = (np.abs(np.diff(1.0 / t))[:, None] * wfrac).ravel()
    f = 1.0 / nodes
    samples = spectrum(f)
    density = np.asarray(samples, float)
    if (density.shape not in ((), f.shape) or np.ma.is_masked(samples)
            or not np.isfinite(density).all()):
        raise ValueError("spectrum must give finite density at each frequency")
    base = weights * density * amps**2
    omega = 2.0 * math.pi * f
    return tuple(float(np.sum(base * omega**n)) for n in (0, 2, 4))


def _roll_stats(T, rao, spectrum, duration_h):
    m0, m2, m4 = spectral_moments(T, rao, spectrum)
    sig, sig_v = math.sqrt(m0), math.sqrt(m2)
    tz = 2.0 * math.pi * math.sqrt(m0 / m2) if m2 > 0 else math.inf
    tz_v = 2.0 * math.pi * math.sqrt(m2 / m4) if m4 > 0 else math.inf

    def ext(s, tzx):
        return s * math.sqrt(2.0 * math.log(3600.0 * duration_h / tzx)) if s > 0 else 0.0

    return {"roll_std": sig, "roll_extreme": ext(sig, tz), "roll_Tz": tz,
            "rollvel_std": sig_v, "rollvel_extreme": ext(sig_v, tz_v), "rollvel_Tz": tz_v}


def linearised_roll_amplitude(
    T, X, Tn: float, p: float, q: float, spectrum: Callable, duration_h: float,
    statistic: str, *, zeta: float | None = None,
) -> tuple[float, float, dict]:
    """Roll amplitude ``phi_a`` (deg) consistent with the sea-state roll velocity (step C).

    ``statistic`` selects ``s_v``: ``"std"`` sigma_v, ``"significant"`` 2 sigma_v,
    ``"extreme"`` sigma_v sqrt(2 ln(3600 D/Tz_v)). Solves ``s_v = phi_a 2 pi/Tn``.
    With ``p = q = 0`` the damping ratio ``zeta`` must be given (fixed damping).
    Returns ``(phi_a, zeta, stats)``; stats in deg, deg/s and s.
    """
    if statistic not in _STATISTICS:
        raise ValueError(f"statistic must be one of {_STATISTICS}, got {statistic!r}")
    if not (duration_h > 0 and Tn > 0):
        raise ValueError("duration_h and Tn must be positive")
    factor = {"std": 1.0, "significant": 2.0}

    def s_v(z: float) -> tuple[float, dict]:
        stats = _roll_stats(T, redamp_roll(T, X, Tn, z), spectrum, duration_h)
        if statistic == "extreme":
            return stats["rollvel_extreme"], stats
        return factor[statistic] * stats["rollvel_std"], stats

    omega_n = 2.0 * math.pi / Tn
    if p == 0 and q == 0:
        if zeta is None:
            raise ValueError("p = q = 0: give the damping ratio zeta")
        value, stats = s_v(zeta)
        return value / omega_n, zeta, stats

    def g(phi: float) -> float:
        return s_v(roll_damping(p, q, phi))[0] - phi * omega_n

    upper = 10.0
    while g(upper) > 0:
        upper *= 2.0
        if upper > 1e6:
            raise ValueError("no roll amplitude found below 1e6 deg")
    lower = 0.0
    if p == 0 and np.any(np.asarray(T, float) == Tn):
        # At resonance the undamped response is singular. Start at the
        # amplitude tolerance and preserve exact zero for an unforced sea.
        lower = 1e-12
        value, stats = s_v(roll_damping(p, q, lower))
        if value == 0:
            return 0.0, 0.0, stats
        while g(lower) < 0:
            lower *= 0.5
    phi = brentq(g, lower, upper, xtol=1e-12, rtol=1e-14)
    z = roll_damping(p, q, phi)
    return phi, z, s_v(z)[1]
