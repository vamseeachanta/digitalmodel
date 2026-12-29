"""Natural frequencies of tensioned strings and tensioned beams.

Closed forms for uniform members and a WKB (phase-integral) solution for
members whose tension, bending stiffness or mass vary along the length, such
as risers, tendons, hanging slings and lift wires.

Uniform member, Euler-Bernoulli beam with constant axial tension ``T``::

    EI w'''' - T w'' + m w_tt = 0

With ``w = sin(k x) sin(omega t)`` the dispersion relation is
``EI k**4 + T k**2 = m omega**2``, so

    omega = k * sqrt(k**2 EI / m + T / m)

Pinned-pinned ends give ``k = n pi / L`` exactly (Blevins, *Formulas for
Natural Frequency and Mode Shape*, 1979, beams with axial load;
also DNV-RP-F105 (2017) Sec. 6.7 for the tension-corrected pipe span). For
both ends clamped or both ends free the beam wavenumbers are close to
``(2n + 1) pi / (2 L)`` (the asymptote of ``cos(beta L) cosh(beta L) = 1``,
first root 4.730 against 4.712); the same phase is used here for the
tensioned case, which is approximate. ``T = 0`` gives the untensioned beam.
``EI = 0`` gives the taut string ``f = n / (2 L) sqrt(T / m)`` for pinned
ends only. The clamped and free phase is the bending-dominated limit: as
tension comes to dominate, the true phase of a clamped member falls towards
``n pi``, so these ends overestimate a tension-dominated frequency by up to a
factor ``(2n + 1) / (2n)`` (1.5 for mode 1). They are therefore rejected when
any ``EI`` is zero; use pinned ends for a string.

Varying properties (WKB): solving the dispersion relation for the local
wavenumber

    k(x)**2 = (sqrt(T**2 + 4 EI m omega**2) - T) / (2 EI)
            = 2 m omega**2 / (T + sqrt(T**2 + 4 EI m omega**2))

(the second form is used for ``T >= 0``; it avoids the cancellation of the
first when tension dominates and tends to the string value as ``EI -> 0``),

the n-th natural frequency is the ``omega`` at which the phase integral
``integral k(x) dx`` over the length equals the mode phase (``n pi`` for
pinned ends, ``(2n + 1) pi / 2`` for clamped or free ends). The integral is
taken over piecewise-uniform segments. This is the approach used for long
tensioned risers in VIV screening (e.g. Vandiver, J. Fluids Struct. 7, 1993,
"Dimensionless parameters important to the prediction of vortex-induced
vibration of long, flexible cylinders in ocean currents").

Units: any consistent set (SI: N, m, kg/m, N m2 give rad/s and Hz).
"""

from __future__ import annotations

import math
import numbers
from typing import Sequence

__all__ = [
    "PINNED",
    "CLAMPED",
    "FREE",
    "mode_phase",
    "mode_eigenvalue_factor",
    "taut_string_natural_frequency",
    "tensioned_beam_circular_frequency",
    "tensioned_beam_natural_frequency",
    "mode_half_wavelength",
    "pipe_mass_per_length",
    "linear_tension_profile",
    "wkb_local_wavenumber",
    "wkb_phase_integral",
    "wkb_natural_circular_frequency",
]

PINNED = "pinned"
CLAMPED = "clamped"
FREE = "free"
_ENDS = {PINNED, CLAMPED, FREE}


def _finite(name: str, value: float) -> float:
    value = float(value)
    if not math.isfinite(value):
        raise ValueError(f"{name} must be finite, got {value!r}")
    return value


def _positive(name: str, value: float) -> float:
    value = _finite(name, value)
    if value <= 0.0:
        raise ValueError(f"{name} must be positive, got {value!r}")
    return value


def _non_negative(name: str, value: float) -> float:
    value = _finite(name, value)
    if value < 0.0:
        raise ValueError(f"{name} must be non-negative, got {value!r}")
    return value


def _mode(n: int) -> int:
    if not (float(n) == int(n) and int(n) >= 1):
        raise ValueError(f"mode number must be a whole number >= 1, got {n!r}")
    return int(n)


def mode_phase(n: int, ends: str = PINNED) -> float:
    """Phase ``k L`` of mode ``n``: ``n pi`` (pinned) or ``(2n + 1) pi / 2`` (clamped or free)."""
    n = _mode(n)
    if ends not in _ENDS:
        raise ValueError(f"ends must be one of {sorted(_ENDS)}, got {ends!r}")
    if ends == PINNED:
        return n * math.pi
    return (2 * n + 1) / 2 * math.pi


def mode_eigenvalue_factor(n: int, ends: str = PINNED) -> float:
    """Factor ``K = (k L)**2``: ``(n pi)**2`` or ``((2n + 1) pi / 2)**2``."""
    return mode_phase(n, ends) ** 2


def taut_string_natural_frequency(n: int, length: float, tension: float, mass_per_length: float) -> float:
    """Taut-string natural frequency ``f_n = n / (2 L) * sqrt(T / m)`` [Hz]."""
    n = _mode(n)
    return n / (2.0 * _positive("length", length)) * math.sqrt(
        _non_negative("tension", tension) / _positive("mass_per_length", mass_per_length)
    )


def tensioned_beam_circular_frequency(
    wavenumber: float, bending_stiffness: float, tension: float, mass_per_length: float
) -> float:
    """Circular frequency from the dispersion relation, ``k sqrt(k**2 EI / m + T / m)`` [rad/s]."""
    k = _non_negative("wavenumber", wavenumber)
    m = _positive("mass_per_length", mass_per_length)
    inner = k * k * _non_negative("bending_stiffness", bending_stiffness) / m + _finite("tension", tension) / m
    if inner < 0.0:
        raise ValueError("compression exceeds the buckling load for this wavenumber")
    return k * math.sqrt(inner)


def _is_scalar(value: object) -> bool:
    """True for any real scalar, including NumPy scalars and 0-d arrays (#6236)."""
    return isinstance(value, numbers.Real) or getattr(value, "ndim", None) == 0


def _per_segment(value: Sequence[float] | float, n: int) -> list:
    return [value] * n if _is_scalar(value) else list(value)


def _check_ends_for_string(ends: str, stiffnesses: Sequence[float]) -> None:
    if ends != PINNED and any(float(ei) == 0.0 for ei in stiffnesses):
        raise ValueError(
            f"ends={ends!r} uses the bending-dominated beam phase and has no zero-EI "
            "(string) limit; use pinned ends for a string"
        )


def tensioned_beam_natural_frequency(
    n: int,
    length: float,
    bending_stiffness: float,
    tension: float,
    mass_per_length: float,
    ends: str = PINNED,
) -> float:
    """Natural frequency [Hz] of a uniform tensioned beam.

    Exact for pinned ends. Clamped and free ends use the beam phase
    ``(2n + 1) pi / 2``, approximate under tension and rejected for ``EI = 0``.
    """
    _check_ends_for_string(ends, [bending_stiffness])
    k = mode_phase(n, ends) / _positive("length", length)
    return tensioned_beam_circular_frequency(k, bending_stiffness, tension, mass_per_length) / (2.0 * math.pi)


def mode_half_wavelength(n: int, length: float) -> float:
    """Half wavelength ``L / n`` of mode ``n`` of a pinned member."""
    return _positive("length", length) / _mode(n)


def pipe_mass_per_length(
    outer_diameter: float,
    inner_diameter: float,
    steel_density: float,
    contents_density: float = 0.0,
    surrounding_density: float = 0.0,
    added_mass_coefficient: float = 1.0,
) -> float:
    """Vibrating mass per length of a pipe: steel, contents and added mass.

    ``m = rho_s pi/4 (Do**2 - Di**2) + rho_i pi/4 Di**2 + Ca rho_e pi/4 Do**2``.
    ``Ca = 1`` is the potential-flow added-mass coefficient of a circular
    cylinder (DNV-RP-C205 (2021) Table A-1).
    """
    do = _positive("outer_diameter", outer_diameter)
    di = _non_negative("inner_diameter", inner_diameter)
    if di >= do:
        raise ValueError("inner_diameter must be less than outer_diameter")
    q = math.pi / 4.0
    return (
        q * (do**2 - di**2) * _non_negative("steel_density", steel_density)
        + q * do**2 * _non_negative("surrounding_density", surrounding_density)
        * _non_negative("added_mass_coefficient", added_mass_coefficient)
        + q * di**2 * _non_negative("contents_density", contents_density)
    )


def linear_tension_profile(
    tension_top: float, tension_bottom: float, length: float, segments: int
) -> tuple[list[float], list[float]]:
    """Segment mid-point positions (from the top) and tensions for a linear tension profile."""
    length = _positive("length", length)
    if int(segments) != segments or segments < 1:
        raise ValueError("segments must be a whole number >= 1")
    t_top = _finite("tension_top", tension_top)
    t_bot = _finite("tension_bottom", tension_bottom)
    dx = length / segments
    positions = [dx * (i + 0.5) for i in range(int(segments))]
    tensions = [(t_top - t_bot) / (-length) * x + t_top for x in positions]
    return positions, tensions


def wkb_local_wavenumber(
    circular_frequency: float, tension: float, bending_stiffness: float, mass_per_length: float
) -> float:
    """Local wavenumber from ``EI k**4 + T k**2 = m omega**2`` (positive real root).

    ``EI = 0`` gives the string value ``omega sqrt(m / T)``. For ``T >= 0``
    the rationalised root ``k**2 = 2 m omega**2 / (T + sqrt(T**2 + 4 EI m omega**2))``
    is used, which keeps its precision when ``T**2`` dwarfs ``4 EI m omega**2``.
    """
    w = _non_negative("circular_frequency", circular_frequency)
    t = _finite("tension", tension)
    ei = _non_negative("bending_stiffness", bending_stiffness)
    m = _positive("mass_per_length", mass_per_length)
    if ei == 0.0:
        return w * math.sqrt(m / _positive("tension", t))
    if w == 0.0:
        return math.sqrt(-t / ei) if t < 0 else 0.0
    disc = math.sqrt(t * t + 4.0 * ei * m * w * w)
    if t >= 0.0:
        return math.sqrt(2.0 * m * w * w / (t + disc))
    return math.sqrt((disc - t) / (2.0 * ei))


def wkb_phase_integral(
    circular_frequency: float,
    segment_lengths: Sequence[float],
    tensions: Sequence[float],
    bending_stiffnesses: Sequence[float] | float,
    masses_per_length: Sequence[float] | float,
) -> float:
    """Phase integral ``sum k_i dx_i`` over piecewise-uniform segments."""
    n = len(segment_lengths)
    if n == 0 or len(tensions) != n:
        raise ValueError("segment_lengths and tensions must be non-empty and of equal length")
    ei = _per_segment(bending_stiffnesses, n)
    ms = _per_segment(masses_per_length, n)
    if len(ei) != n or len(ms) != n:
        raise ValueError("property sequences must match segment_lengths")
    return math.fsum(
        wkb_local_wavenumber(circular_frequency, tensions[i], ei[i], ms[i]) * _positive("segment length", segment_lengths[i])
        for i in range(n)
    )


def wkb_natural_circular_frequency(
    n: int,
    segment_lengths: Sequence[float],
    tensions: Sequence[float],
    bending_stiffnesses: Sequence[float] | float,
    masses_per_length: Sequence[float] | float,
    ends: str = PINNED,
    rtol: float = 1e-13,
) -> float:
    """WKB natural circular frequency [rad/s] of mode ``n`` of a non-uniform tensioned member.

    Solves ``wkb_phase_integral(omega) = mode_phase(n, ends)`` by bisection;
    the phase integral increases monotonically with ``omega``. Clamped and
    free ends are rejected if any segment has ``EI = 0`` (see module notes).
    """
    target = mode_phase(n, ends)
    _check_ends_for_string(ends, _per_segment(bending_stiffnesses, 1))

    def residual(w: float) -> float:
        return wkb_phase_integral(w, segment_lengths, tensions, bending_stiffnesses, masses_per_length) - target

    lo, hi = 0.0, 1.0
    if residual(lo) >= 0:
        raise ValueError("No positive frequency at or beyond the WKB buckling limit")
    while residual(hi) < 0.0:
        lo, hi = hi, hi * 2.0
        if hi > 1e300:
            raise ValueError("no natural frequency found")
    for _ in range(400):
        mid = 0.5 * (lo + hi)
        if residual(mid) < 0.0:
            lo = mid
        else:
            hi = mid
        if hi - lo <= rtol * hi:
            break
    return 0.5 * (lo + hi)
