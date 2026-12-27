"""
DNV RP F105 Section 3.4 — Wave-induced velocity at pipe elevation.

Computes the significant wave-induced flow velocity Uw and mean
zero-crossing period Tu from sea-state parameters using the JONSWAP
spectrum and linear wave theory transfer function.

Pipeline:
    1. JONSWAP spectrum  S(ω)  from Hs, Tp
    2. Dispersion relation  k(ω, h)  (iterative)
    3. Velocity transfer function  G(ω) = ω·cosh(k·z_pipe)/sinh(k·h)
    4. Velocity spectrum  Sv(ω) = S(ω) × G(ω)²
    5. Spectral moments  Mn = ∫ ωⁿ · Sv(ω) dω
    6. Significant velocity  Uw = 2√M₀
    7. Mean zero-crossing period  Tu = 2π√(M₀/M₂)

JONSWAP peak enhancement γ (DNV-RP-F105 Sec 3.4):
    φ = Tp / √Hs
    γ = 5.0               if φ ≤ 3.6
    γ = exp(5.75 − 1.15φ) if 3.6 < φ < 5.0
    γ = 1.0               if φ ≥ 5.0

Reference: DNV-RP-F105, "Free Spanning Pipelines", Section 3.4 (2006/2017).
"""
from __future__ import annotations

import math
from dataclasses import dataclass
from typing import Optional

import numpy as np

from digitalmodel._jonswap import normalising_factor
from digitalmodel.common import validate as _v

_trapezoid = getattr(np, "trapezoid", None) or np.trapz

# Gravitational acceleration [m/s²]
_G: float = 9.80665


# =========================================================================
# Data classes
# =========================================================================

@dataclass
class WaveVelocityResult:
    """Output of ``compute_wave_velocity``.

    Attributes
    ----------
    Uw_ms : float
        Significant wave-induced velocity at pipe elevation [m/s].
    Tu_s : float
        Mean zero-crossing period of the velocity process [s].
    gamma : float
        JONSWAP peak enhancement factor used.
    M0 : float
        Zeroth spectral moment of the velocity spectrum [m²/s²].
    M2 : float
        Second spectral moment of the velocity spectrum [m²/s⁴].
    """
    Uw_ms: float
    Tu_s: float
    gamma: float
    M0: float
    M2: float


# =========================================================================
# JONSWAP spectrum
# =========================================================================

def jonswap_gamma(Hs: float, Tp: float) -> float:
    """Auto-select JONSWAP peak enhancement factor γ per DNV-RP-F105.

    Parameters
    ----------
    Hs : float
        Significant wave height [m].
    Tp : float
        Peak spectral period [s].

    Returns
    -------
    float
        Peak enhancement factor γ.
    """
    _v.non_negative("Hs", Hs)  # 0: calm sea
    _v.positive("Tp", Tp)
    phi = Tp / math.sqrt(Hs) if Hs > 0 else 5.0
    if phi <= 3.6:
        return 5.0
    elif phi >= 5.0:
        return 1.0
    else:
        return math.exp(5.75 - 1.15 * phi)


def jonswap_spectrum(
    omega: np.ndarray,
    Hs: float,
    Tp: float,
    gamma: Optional[float] = None,
) -> np.ndarray:
    """JONSWAP wave energy spectrum S(ω) [m²·s/rad].

    Parameters
    ----------
    omega : ndarray
        Angular frequencies [rad/s].  Must be > 0.
    Hs : float
        Significant wave height [m].
    Tp : float
        Peak spectral period [s].
    gamma : float, optional
        Peak enhancement factor.  Auto-computed from Hs/Tp if omitted.

    Returns
    -------
    ndarray
        Spectral density S(ω) [m²·s/rad]. Full-spectrum energy is Hs²/16;
        a finite frequency grid retains its bandwidth loss. The source and
        numerical basis are in docs/domains/installation/jonswap-normalisation.md.
    """
    _v.non_negative("Hs", Hs)  # 0: calm sea
    _v.positive("Tp", Tp)
    _v.non_negative_values("omega", omega)
    if gamma is None:
        gamma = jonswap_gamma(Hs, Tp)

    wp = 2.0 * math.pi / Tp  # peak angular frequency
    g = _G

    # Spectral width parameter
    sigma = np.where(omega <= wp, 0.07, 0.09)

    # Peak enhancement exponent
    a = np.exp(-0.5 * ((omega - wp) / (sigma * wp)) ** 2)

    # SIMA JONSWAP Spectra sections 1-2 (accessed 2026-10-22):
    # beta=1.25, sigma=0.07/0.09; Hs²/16 fixes the energy scale.
    # Use the integrated shape instead of the approximate logarithmic fit.
    C_gamma = normalising_factor(gamma)

    # Alpha from Hs constraint
    alpha = (5.0 / 16.0) * Hs**2 * wp**4 / g**2

    with np.errstate(divide="ignore", invalid="ignore"):
        S_pm = (alpha * g**2 / omega**5) * np.exp(-1.25 * (wp / omega) ** 4)
        S = (S_pm * C_gamma) * gamma**a

    S = np.nan_to_num(S, nan=0.0, posinf=0.0, neginf=0.0)
    return S


# =========================================================================
# Dispersion relation
# =========================================================================

def solve_dispersion(omega: np.ndarray, depth: float, tol: float = 1e-8,
                     max_iter: int = 50) -> np.ndarray:
    """Solve the linear wave dispersion relation ω² = g·k·tanh(k·h).

    Uses Newton-Raphson iteration starting from the deep-water
    approximation k₀ = ω²/g, with g = 9.80665 m/s² (``_G``, standard
    gravity). The relation is exact linear theory, not an explicit
    approximation.

    Parameters
    ----------
    omega : ndarray
        Angular frequencies [rad/s].
    depth : float
        Water depth h [m].
    tol : float
        Stop when every relative Newton step |Δk|/k is below ``tol``.
    max_iter : int
        Maximum Newton iterations. Exhaustion raises RuntimeError.

    Returns
    -------
    ndarray
        Wave numbers k [1/m], same shape as ``omega``.

    Raises
    ------
    ValueError
        Names the input that is out of range: ``omega`` empty, not finite
        or not > 0; ``depth`` not finite or not > 0; ``tol`` not finite or
        not > 0; ``max_iter`` not an integer >= 0. These are domain checks
        on the calculation (k and L are undefined at omega = 0 or h <= 0),
        not limits taken from DNV-RP-C205 or DNV-RP-F105. ``omega`` whose
        omega^2, omega^2 / g or omega^2 h / g is not a finite normal float
        (below about 2.2e-308 or overflowing) is refused too (#6392).

    Examples
    --------
    Worked case of issue #5056 (T 10 s, h 50 m):

    >>> k = solve_dispersion(np.array([2.0 * math.pi / 10.0]), 50.0)
    >>> round(float(k[0]), 6), round(float(2.0 * math.pi / k[0]), 2)
    (0.041541, 151.25)
    """
    try:
        omega = np.asarray(omega, dtype=float)
    except (TypeError, ValueError):
        raise ValueError(
            f"omega must be real angular frequencies [rad/s], got {omega!r}"
        ) from None
    if omega.size == 0:
        raise ValueError("omega must contain at least one frequency, got an empty array")
    if not np.all(np.isfinite(omega)) or np.any(omega <= 0.0):
        raise ValueError(
            f"omega must be finite and > 0 rad/s, got {omega.tolist()!r}"
        )
    for name, value in (("depth", depth), ("tol", tol)):
        if (isinstance(value, (bool, np.bool_))
                or not isinstance(value, (int, float, np.integer, np.floating))):
            raise ValueError(f"{name} must be a real number, got {value!r}")
        number = float(value)
        if not math.isfinite(number) or number <= 0.0:
            raise ValueError(f"{name} must be finite and > 0, got {value!r}")
    if (isinstance(max_iter, (bool, np.bool_))
            or not isinstance(max_iter, (int, np.integer)) or max_iter < 0):
        raise ValueError(f"max_iter must be an integer >= 0, got {max_iter!r}")

    g = _G
    h = float(depth)

    # #6392: omega^2, omega^2 / g and omega^2 h / g must stay finite normal
    # floats, as in long_wave_limits.wavenumber (#6627) and
    # capytaine.screening.finite_depth_wave_number. An overflow gave
    # inf - inf = NaN in the Newton step; an underflow to 0 gave 0 / 0.
    _check_dispersion_range(omega, h, g)

    # Deep-water initial guess
    k = omega**2 / g

    for _ in range(max_iter):
        kh = k * h
        # Avoid overflow in tanh for very large kh
        kh_clipped = np.minimum(kh, 50.0)
        f = omega**2 - g * k * np.tanh(kh_clipped)
        # df/dk = -g * [tanh(kh) + kh * sech²(kh)]
        tanh_kh = np.tanh(kh_clipped)
        sech2_kh = 1.0 - tanh_kh**2
        df = -g * (tanh_kh + kh_clipped * sech2_kh)
        k_next = np.maximum(k - f / df, 1e-12)  # keep positive
        step = np.abs(k_next - k) / k_next  # relative step |dk|/k (#6389)
        k = k_next
        if np.max(step) < tol:
            return k
    raise RuntimeError(f"Dispersion failed to converge in {max_iter} iterations")


def _check_dispersion_range(omega: np.ndarray, depth: float, g: float) -> None:
    """Refuse omega whose omega^2, omega^2 / g or omega^2 h / g leaves float range (#6392).

    Each term must be finite and at least the smallest normal double
    (``np.finfo(float).tiny``, about 2.2e-308). This is a floating-point
    domain check, not a physical limit. ``depth = inf`` (deep water) skips
    the depth term.
    """
    tiny = np.finfo(float).tiny
    with np.errstate(over="ignore", under="ignore"):
        omega_squared = omega * omega
        terms = [("omega^2", omega_squared), ("omega^2 / g", omega_squared / g)]
        if math.isfinite(depth):
            terms.append(("omega^2 h / g", omega_squared / g * depth))
    for name, term in terms:
        bad = ~(np.isfinite(term) & (term >= tiny))
        if np.any(bad):
            raise ValueError(
                f"{name} is outside the floating-point range for omega "
                f"{omega[bad].tolist()!r} rad/s (depth={depth!r} m, g={g!r} m/s2)"
            )


# =========================================================================
# Velocity transfer function
# =========================================================================

def velocity_transfer(omega: np.ndarray, k: np.ndarray,
                      depth: float, z_pipe: float) -> np.ndarray:
    """Horizontal velocity transfer function G(ω) per linear wave theory.

    G(ω) = ω · cosh(k · z_pipe) / sinh(k · h)

    where z_pipe is measured from the seabed (positive upward), and h is
    the total water depth.

    Parameters
    ----------
    omega : ndarray
        Angular frequencies [rad/s].
    k : ndarray
        Wave numbers [1/m].
    depth : float
        Water depth h [m].
    z_pipe : float
        Pipe elevation above seabed [m].  For a pipe on the seabed
        with gap *e*, use z_pipe = e + D/2 (pipe centre) or e (pipe bottom).

    Returns
    -------
    ndarray
        Velocity transfer function G(ω) [1/s].
    """
    # Masked entries are excluded bins: only the unmasked values are checked.
    _v.non_negative_values("omega", omega.compressed() if np.ma.isMaskedArray(omega) else omega)
    _v.non_negative_values("k", k.compressed() if np.ma.isMaskedArray(k) else k)
    _v.positive("depth", depth)
    _v.finite("z_pipe", z_pipe)
    asarray = np.ma.asarray if np.ma.isMaskedArray(k) else np.asarray
    # Keep exponential operands at least float64 without narrowing wider types.
    k = asarray(k)
    k = k.astype(np.result_type(k.dtype, np.float64), copy=False)
    # Promote lengths before their sum and difference to avoid integer wraparound.
    z_pipe = z_pipe * 1.0
    depth = depth * 1.0
    # Scale both hyperbolic functions by 2*exp(-kh) before taking their ratio.
    # expm1 retains precision in the shallow-water denominator.
    # Negligible decaying terms may round to zero even when G is representable.
    with np.errstate(divide="ignore", invalid="ignore", under="ignore"):
        numerator = np.exp(k * (z_pipe - depth)) + np.exp(-k * (z_pipe + depth))
        denominator = -np.expm1(-2.0 * k * depth)
        G = omega * numerator / denominator

    G = np.nan_to_num(G, nan=0.0, posinf=0.0, neginf=0.0)
    return G


# =========================================================================
# Spectral moments
# =========================================================================

def spectral_moments(omega: np.ndarray, Sv: np.ndarray) -> tuple[float, float]:
    """Compute 0th and 2nd spectral moments of velocity spectrum.

    Mn = ∫ ωⁿ · Sv(ω) dω

    Parameters
    ----------
    omega : ndarray
        Angular frequencies [rad/s].
    Sv : ndarray
        Velocity spectral density [m²/s].

    Returns
    -------
    (M0, M2) : tuple[float, float]
        Zeroth and second spectral moments.
    """
    _v.non_negative_values("omega", omega)
    _v.non_negative_values("Sv", Sv)
    M0 = float(_trapezoid(Sv, omega))
    M2 = float(_trapezoid(omega**2 * Sv, omega))
    return M0, M2


# =========================================================================
# Main API
# =========================================================================

def _check_input(name: str, value: float, *, minimum: float,
                 strict: bool = False) -> None:
    """Raise ValueError naming *name* if *value* is not finite or below range."""
    try:
        number = float(value)
    except (TypeError, ValueError):
        raise ValueError(f"{name} must be a real number, got {value!r}") from None
    if isinstance(value, bool) or not math.isfinite(number):
        raise ValueError(f"{name} must be a finite number, got {value!r}")
    if number < minimum or (strict and number == minimum):
        relation = ">" if strict else ">="
        raise ValueError(f"{name} must be {relation} {minimum}, got {value!r}")


def compute_wave_velocity(
    Hs: float,
    Tp: float,
    water_depth_m: float,
    pipe_elevation_m: float,
    pipe_od_m: float = 0.0,
    gamma: Optional[float] = None,
    n_freq: int = 1024,
    omega_max_factor: float = 5.0,
) -> WaveVelocityResult:
    """Compute significant wave-induced velocity at pipe elevation.

    Follows the DNV-RP-F105 Section 3.4 procedure:
    JONSWAP → dispersion → velocity transfer → spectral moments → Uw, Tu.

    Parameters
    ----------
    Hs : float
        Significant wave height [m].
    Tp : float
        Peak spectral period [s].
    water_depth_m : float
        Water depth h [m].
    pipe_elevation_m : float
        Elevation above the seabed [m]. With ``pipe_od_m > 0`` this is the
        seabed gap (pipe bottom) and the velocity is evaluated at the pipe
        centre, ``pipe_elevation_m + pipe_od_m / 2``. With ``pipe_od_m == 0``
        the velocity is evaluated at ``pipe_elevation_m`` itself.
    pipe_od_m : float
        Pipe outer diameter [m] (default 0, no centre offset).
    gamma : float, optional
        JONSWAP peak enhancement factor.  Auto-selected if omitted.
    n_freq : int
        Number of frequency bins for integration (default 1024).
    omega_max_factor : float
        Upper integration limit = omega_max_factor × ωp (default 5.0).

    Returns
    -------
    WaveVelocityResult
        Contains Uw_ms, Tu_s, gamma, M0, M2. ``Hs == 0`` (calm sea) returns
        zero velocity and moments.

    Raises
    ------
    ValueError
        Names the input that is not finite or is out of range: ``Hs < 0``,
        ``Tp <= 0``, ``water_depth_m <= 0``, ``pipe_elevation_m < 0``,
        ``pipe_od_m < 0``, ``gamma <= 0``, ``n_freq < 2``,
        ``omega_max_factor <= 0.01`` (the grid starts at 0.01 ωp), or an
        evaluation point above the still-water level
        (``pipe_elevation_m + pipe_od_m / 2 > water_depth_m``). These are
        domain checks on the calculation, not limits taken from DNV-RP-F105.

    Examples
    --------
    >>> result = compute_wave_velocity(Hs=5.0, Tp=8.0, water_depth_m=120.0,
    ...                                pipe_elevation_m=0.5, pipe_od_m=0.2731)
    >>> print(f"Uw = {result.Uw_ms:.3f} m/s, Tu = {result.Tu_s:.2f} s")
    """
    _check_input("Hs", Hs, minimum=0.0)
    _check_input("Tp", Tp, minimum=0.0, strict=True)
    _check_input("water_depth_m", water_depth_m, minimum=0.0, strict=True)
    _check_input("pipe_elevation_m", pipe_elevation_m, minimum=0.0)
    _check_input("pipe_od_m", pipe_od_m, minimum=0.0)
    if gamma is not None:
        _check_input("gamma", gamma, minimum=0.0, strict=True)
    if isinstance(n_freq, bool) or not isinstance(n_freq, (int, np.integer)) or n_freq < 2:
        raise ValueError(f"n_freq must be an integer >= 2, got {n_freq!r}")
    _check_input("omega_max_factor", omega_max_factor, minimum=0.01, strict=True)

    # Pipe elevation: use centre of pipe if OD provided
    z_pipe = pipe_elevation_m
    if pipe_od_m > 0:
        z_pipe = pipe_elevation_m + pipe_od_m / 2.0
    if float(z_pipe) > float(water_depth_m):
        raise ValueError(
            "pipe_elevation_m + pipe_od_m/2 must not exceed water_depth_m: "
            f"{float(z_pipe)} m > {float(water_depth_m)} m"
        )

    if Hs == 0:
        # Calm sea: no wave excitation, so zero velocity and moments.
        return WaveVelocityResult(Uw_ms=0.0, Tu_s=0.0, gamma=1.0, M0=0.0, M2=0.0)

    if gamma is None:
        gamma = jonswap_gamma(Hs, Tp)

    wp = 2.0 * math.pi / Tp

    # Frequency array (skip ω=0 to avoid division by zero)
    omega_max = omega_max_factor * wp
    omega = np.linspace(0.01 * wp, omega_max, n_freq)

    # 1. JONSWAP spectrum
    S = jonswap_spectrum(omega, Hs, Tp, gamma)

    # 2. Dispersion relation
    k = solve_dispersion(omega, water_depth_m)

    # 3. Velocity transfer function
    G = velocity_transfer(omega, k, water_depth_m, z_pipe)

    # 4. Velocity spectrum
    Sv = S * G**2

    # 5. Spectral moments
    M0, M2 = spectral_moments(omega, Sv)

    # 6. Significant velocity and zero-crossing period
    Uw = 2.0 * math.sqrt(M0) if M0 > 0 else 0.0
    Tu = 2.0 * math.pi * math.sqrt(M0 / M2) if M2 > 0 else 0.0

    return WaveVelocityResult(
        Uw_ms=Uw,
        Tu_s=Tu,
        gamma=gamma,
        M0=M0,
        M2=M2,
    )
