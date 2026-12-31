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

Accepted inputs, checked with :mod:`digitalmodel.common.validate` before any
conversion: periods are a 1-D array of distinct finite positive reals
(``finite_values``); responses are finite real or complex arrays whose real
and imaginary parts each pass ``finite_values``; spectral density passes
``non_negative_values``; ``Tn`` and ``duration_h`` are ``positive``; damping
ratios, ``p``, ``q``, ``phi_a`` and ``extend_s`` are ``non_negative``;
``z_lever`` is ``finite``. Booleans, masked entries, NaN, infinity, None,
time values, text and (outside responses) complex values are refused.
"""

from __future__ import annotations

from dataclasses import dataclass
import math
from typing import Callable

import numpy as np
from scipy.optimize import brentq, fsolve

from digitalmodel.common import validate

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


def _sdof(T, Tn, zeta):
    # Unchecked kernel: the peak-fit solver evaluates it at trial values.
    r = Tn / T
    return 1.0 - r * r + 2j * zeta * r


def sdof_factor(T, Tn: float, zeta: float) -> np.ndarray:
    """SDOF dynamic factor ``1 - (Tn/T)^2 + 2i zeta Tn/T`` (T, Tn in s).

    Domain: ``T`` finite positive periods (any shape), ``Tn`` positive,
    ``zeta`` non-negative.
    """
    return _sdof(_periods("T", T), validate.positive("Tn", Tn),
                 validate.non_negative("zeta", zeta))


def roll_damping(p: float, q: float, phi_a: float) -> float:
    """Linear roll damping ratio ``(p + q phi_a)/(2 pi)``; phi_a in deg, q per deg.

    Domain: ``p``, ``q`` and ``phi_a`` non-negative.
    """
    p, q = validate.non_negative("p", p), validate.non_negative("q", q)
    return _damping(p, q, validate.non_negative("phi_a", phi_a))


def _damping(p, q, phi_a):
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


def _periods(name, T) -> np.ndarray:
    # finite_values refuses masked, NaN, bool, time, text and complex entries
    # before the float cast, so a hidden period cannot reach the arithmetic.
    T = validate.finite_values(name, T)
    if np.any(T <= 0):
        raise ValueError(f"{name} must be positive periods")
    return T


def _grid(T, name="T") -> np.ndarray:
    T = _periods(name, T)
    if T.ndim != 1 or T.size < 2:
        raise ValueError(f"{name} must be a 1-D array of at least two positive finite periods")
    if np.unique(T).size != T.size:
        raise ValueError(f"{name} must contain distinct periods")
    return T


def _parts(values):
    """Real and imaginary parts, keeping every non-complex cell for validation."""
    if np.ma.isMaskedArray(values) or (
            isinstance(values, np.ndarray) and values.dtype != object):
        if np.iscomplexobj(values):
            return values.real, values.imag
        return values, np.zeros(np.shape(values))
    cells = np.asarray(values, dtype=object)
    complex_types = (complex, np.complexfloating)
    real = [v.real if isinstance(v, complex_types) else v for v in cells.flat]
    imag = [v.imag if isinstance(v, complex_types) else 0.0 for v in cells.flat]
    return (np.array(real, dtype=object).reshape(cells.shape),
            np.array(imag, dtype=object).reshape(cells.shape))


def _complex_values(name, values) -> np.ndarray:
    try:
        real, imag = _parts(values)
    except (TypeError, ValueError) as exc:
        raise ValueError(f"{name} must be finite real or complex numbers") from exc
    real = validate.finite_values(f"{name} real part", real)
    imag = validate.finite_values(f"{name} imaginary part", imag)
    return real + 1j * imag


def _response(T, values, name="response"):
    response = _complex_values(name, values)
    if response.shape != np.shape(T) or response.ndim > 1:
        raise ValueError(f"expected one finite {name} per period")
    return response


def fit_roll_sdof(T, roll_rao) -> RollFit:
    """Fit ``(Tn, zeta0)`` to the two grid points at the roll peak (step A1)."""
    T = _grid(T)
    amp = np.abs(_response(T, roll_rao, "roll_rao"))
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
        s_lo = al * abs(_sdof(tl, tn, zeta))
        s_hi = ah * abs(_sdof(th, tn, zeta))
        def x(t):
            return s_lo + (s_hi - s_lo) * (t - tl) / (th - tl)

        return [x(ti) / abs(_sdof(ti, tn, zeta)) - ai,
                x(tj) / abs(_sdof(tj, tn, zeta)) - aj]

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
    roll = _response(T, roll_rao, "roll_rao")
    if not fit.available:
        raise ValueError(f"no static roll: {fit.reason}")
    X = roll * _sdof(T, fit.Tn, fit.zeta0)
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
    T_in, T_out = _grid(T_in, "T_in"), _periods("T_out", T_out)
    return {k: _interp(T_in, v, T_out, phase_wrap) for k, v in raos.items()}


def resample_roll(T_in, roll_rao, T_out, fit: RollFit, phase_wrap: str = "workbook"):
    """Roll at ``T_out`` rebuilt as ``X(T_out)/sdof_factor`` (step A3).

    Plain interpolation is used where ``X = 0`` or when the fit is not available.
    """
    T_in, T_out = _grid(T_in, "T_in"), _periods("T_out", T_out)
    plain = _interp(T_in, roll_rao, T_out, phase_wrap)
    if not fit.available:
        return plain
    X = _interp(T_in, static_roll(T_in, roll_rao, fit), T_out, phase_wrap)
    rebuilt = X / _sdof(T_out, fit.Tn, fit.zeta0)
    return np.where(X != 0, rebuilt, plain)


def redamp_roll(T, X, Tn: float, zeta: float) -> np.ndarray:
    """Re-damped roll RAO ``X/sdof_factor(T, Tn, zeta)`` in deg/m (step B1).

    Domain: ``T`` a 1-D array of finite positive periods, ``X`` one finite
    response per period, ``Tn`` positive, ``zeta`` non-negative.
    """
    T = _periods("T", T)
    if T.ndim != 1:
        raise ValueError("T must be a 1-D array of periods")
    return _response(T, X, "X") / sdof_factor(T, Tn, zeta)


def sway_correction(sway, roll_in, roll_new, z_lever: float) -> np.ndarray:
    """Sway at the RAO point, m/m: ``sway - z (roll_new - roll_in) pi/180`` (step B2).

    ``z_lever`` = z(CoG) - z(RAO reference point), m; roll in deg/m.
    Domain: ``roll_in`` and ``roll_new`` finite responses of one shape,
    ``sway`` a finite response of that shape or a scalar, ``z_lever`` finite.
    """
    sway = _complex_values("sway", sway)
    roll_in = _complex_values("roll_in", roll_in)
    roll_new = _complex_values("roll_new", roll_new)
    z_lever = validate.finite("z_lever", z_lever)
    if roll_in.shape != roll_new.shape or sway.shape not in ((), roll_in.shape):
        raise ValueError("sway, roll_in and roll_new must be responses at the same periods")
    return sway - z_lever * (roll_new - roll_in) * math.pi / 180.0


def spectral_moments(T, rao, spectrum: Callable, extend_s: float = 3.0) -> tuple:
    """``(m0, m2, m4)`` of ``S(f) |R|^2`` by the workbook quadrature.

    Grid extended by ``extend_s`` beyond the longest period with the RAO held;
    each interval split into thirds with ``|R|`` linear in T; trapezoid weights
    ``|df|/3`` at third points and ``|f_{k+1} - f_{k-1}|/6`` at grid points.
    Domain: a period grid, one finite response per period, ``extend_s``
    non-negative and a spectrum giving non-negative finite density.
    """
    extend_s = validate.non_negative("extend_s", extend_s)
    T = _grid(T)
    order = np.argsort(T)
    t = np.append(T[order], T[order][-1] + extend_s)
    a = np.abs(_response(T, rao, "rao"))[order]
    a = np.append(a, a[-1])
    frac = np.array([0.0, 1.0 / 3.0, 2.0 / 3.0, 1.0])
    wfrac = np.array([1.0 / 6.0, 1.0 / 3.0, 1.0 / 3.0, 1.0 / 6.0])
    nodes = (t[:-1, None] + frac * np.diff(t)[:, None]).ravel()
    amps = (a[:-1, None] + frac * np.diff(a)[:, None]).ravel()
    weights = (np.abs(np.diff(1.0 / t))[:, None] * wfrac).ravel()
    f = 1.0 / nodes
    try:
        density = validate.non_negative_values("spectrum density", spectrum(f))
    except ValueError as exc:
        raise ValueError("spectrum must give finite non-negative density") from exc
    if density.shape not in ((), f.shape):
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
    Domain: ``T`` a period grid, ``X`` one finite response per period, ``Tn``
    and ``duration_h`` positive, ``p``, ``q`` and ``zeta`` non-negative.
    """
    if not isinstance(statistic, str) or statistic not in _STATISTICS:
        raise ValueError(f"statistic must be one of {_STATISTICS}, got {statistic!r}")
    T = _grid(T)
    X = _response(T, X, "X")
    Tn, duration_h = validate.positive("Tn", Tn), validate.positive("duration_h", duration_h)
    p, q = validate.non_negative("p", p), validate.non_negative("q", q)
    if zeta is not None:
        zeta = validate.non_negative("zeta", zeta)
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
        return s_v(_damping(p, q, phi))[0] - phi * omega_n

    upper = 10.0
    while g(upper) > 0:
        upper *= 2.0
        if upper > 1e6:
            raise ValueError("no roll amplitude found below 1e6 deg")
    lower = 0.0
    if p == 0 and np.any(T == Tn):
        # At resonance the undamped response is singular. Start at the
        # amplitude tolerance and preserve exact zero for an unforced sea.
        lower = 1e-12
        value, stats = s_v(_damping(p, q, lower))
        if value == 0:
            return 0.0, 0.0, stats
        while g(lower) < 0:
            lower *= 0.5
    phi = brentq(g, lower, upper, xtol=1e-12, rtol=1e-14)
    z = _damping(p, q, phi)
    return phi, z, s_v(z)[1]
