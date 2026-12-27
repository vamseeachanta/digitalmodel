# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Closed-form long-wave limits of free-floating body motion RAOs.

As the wave frequency tends to zero, a free-floating body follows the water surface:

- heave tends to the vertical particle excursion at the surface, 1 per unit wave amplitude;
- surge and sway tend to the horizontal particle excursion at the surface, coth(kh) per unit
  amplitude in water of depth h, resolved on the heading (cos and sin), for a small body
  whose draft is small relative to the depth or with kh much smaller than one;
- pitch and roll tend to the wave slope k, resolved on the heading. Optional amplification
  by 1/|1 - (w/wn)^2| assumes an undamped oscillator driven only by the hydrostatic
  wave-slope moment. It omits inertial excitation, effective-slope reduction and sway-roll /
  surge-pitch coupling, all of the same order as that correction. Heave uses the pure limit;
- yaw uses the slender-body assumption: sections along x follow the local sway excursion,
  giving k coth(kh) |sin(beta) cos(beta)|, tending to |sin(beta) cos(beta)|/h at finite depth.
  A body symmetric in plan following an irrotational excursion field has zero long-wave
  yaw instead. The slender-body value is an approximate comparator only.

These are plausibility comparators of the ``closed-form`` class for low-frequency results of a
diffraction program. A result inside the tolerance is ``not_implausible``; it is not validated.
Headings are the direction of wave travel from the body's +x axis, in degrees.
"""
from __future__ import annotations

import math
import numbers
import sys
from dataclasses import dataclass

import numpy as np

__all__ = ["LongWaveCheck", "dynamic_amplification", "expected_rao", "judge", "wavenumber"]

_TRANSLATIONS = ("surge", "sway", "heave")
_ROTATIONS = ("roll", "pitch")


def _real(value: object, message: str) -> float:
    """``value`` as a float; booleans, None, text and other non-reals raise ``ValueError``."""
    if isinstance(value, bool) or not isinstance(value, numbers.Real):
        raise ValueError(message)
    return float(value)


def _holds_boolean(value: object) -> bool:
    """True for a bool, a NumPy bool, a boolean array or column, or an array holding one.

    ``float()`` and NumPy arithmetic read ``np.array(True)``, ``np.array([True])``
    (a bool table column through ``.to_numpy()``) and an object array holding a
    bool as 1, so an ``isinstance`` test alone misses them (#6608 read).
    """
    if isinstance(value, (bool, np.bool_)):
        return True
    if hasattr(value, "to_numpy") and not isinstance(value, np.ndarray):
        # A categorical column reports kind "O" but is not object, and a
        # DataFrame has no single dtype; both hide a bool (#7354 read).
        value = value.to_numpy()
    dtype = getattr(value, "dtype", None)
    if getattr(dtype, "kind", None) == "b":
        return True
    if dtype is None and not isinstance(value, (list, tuple)):
        return False
    if dtype is not None and dtype != object:
        return False
    try:
        cells = np.asarray(value, dtype=object).ravel()
    except (TypeError, ValueError):
        return False
    return any(_holds_boolean(cell) for cell in cells)


def _normal_positive(value: float) -> bool:
    """True for a finite float of at least the smallest normal double (no subnormals)."""
    return math.isfinite(value) and value >= sys.float_info.min


def wavenumber(omega: float, depth: float, gravity: float = 9.80665) -> float:
    """Wavenumber k (rad/m) from the linear dispersion relation w^2 = g k tanh(k h).

    ``omega`` (rad/s) and ``gravity`` (m/s^2) must be finite positive real numbers and
    ``depth`` (m) a positive real number; ``math.inf`` means deep water. Python and NumPy
    integers and floats are accepted; booleans, None and text raise ``ValueError``.
    ``omega^2 / g`` and, at finite depth, ``omega^2 h / g`` must also be finite normal
    floats (at least ``sys.float_info.min``), and so must the result ``k``; otherwise
    ``ValueError`` names the term.
    Solved by Newton iteration to machine precision.
    A ``bool``, ``numpy.bool_`` or boolean array input raises ValueError (#6393).
    """
    for name, value in (
        ("frequency omega", omega), ("water depth", depth), ("gravity", gravity)
    ):
        if _holds_boolean(value):
            raise ValueError(f"{name} must be a number, not a boolean, got {value!r}")
    omega_msg = f"frequency must be finite and positive, got {omega!r}"
    omega = _real(omega, omega_msg)
    if not (math.isfinite(omega) and omega > 0.0):
        raise ValueError(omega_msg)
    depth_msg = f"water depth must be positive, got {depth!r}"
    depth = _real(depth, depth_msg)
    if not (depth > 0.0) or math.isnan(depth):
        raise ValueError(depth_msg)
    gravity_msg = f"gravity must be finite and positive, got {gravity!r}"
    gravity = _real(gravity, gravity_msg)
    if not (math.isfinite(gravity) and gravity > 0.0):
        raise ValueError(gravity_msg)
    omega_squared = omega * omega
    if _normal_positive(omega_squared):
        k_deep = omega_squared / gravity
    else:
        # omega^2 alone overflows or loses digits as a subnormal, but omega^2 / g may
        # still be a normal float: scale by sqrt(g) first (r * r, since float ** raises
        # OverflowError). If the quotient is itself out of range, it is refused below.
        r = omega / math.sqrt(gravity)
        k_deep = r * r
    if not _normal_positive(k_deep):
        raise ValueError(
            f"omega^2 / g = {k_deep!r} 1/m is outside the floating-point range "
            f"(omega={omega!r} rad/s, gravity={gravity!r} m/s^2)"
        )
    if math.isinf(depth):
        return k_deep
    target = k_deep * depth
    if not _normal_positive(target):
        raise ValueError(
            f"omega^2 h / g = {target!r} is outside the floating-point range "
            f"(omega={omega!r} rad/s, depth={depth!r} m, gravity={gravity!r} m/s^2)"
        )
    # Solve x tanh(x) = w^2 h / g for x = k h.
    x = math.sqrt(target) if target < 1.0 else target
    for _ in range(100):
        t = math.tanh(x)
        f = x * t - target
        df = t + x * (1.0 - t * t)
        step = f / df
        x -= step
        if abs(step) <= 1e-15 * max(1.0, x):
            break
    k = x / depth
    if not _normal_positive(k):
        raise ValueError(
            f"k = {k!r} rad/m is outside the floating-point range "
            f"(omega={omega!r} rad/s, depth={depth!r} m, gravity={gravity!r} m/s^2)"
        )
    return k


def dynamic_amplification(omega: float, natural_frequency: float) -> float:
    """Quasi-static dynamic amplification 1/|1 - (w/wn)^2| of an undamped oscillator."""
    omega = _real(omega, "omega must be real")
    natural_frequency = _real(natural_frequency, "natural_frequency must be real")
    if not (math.isfinite(omega) and omega >= 0.0):
        raise ValueError(f"omega must be finite and >= 0 rad/s, got {omega!r}")
    if not (math.isfinite(natural_frequency) and natural_frequency > 0.0):
        raise ValueError(
            f"natural_frequency must be finite and > 0 rad/s, got {natural_frequency!r}"
        )
    r2 = (omega / natural_frequency) ** 2
    if abs(1.0 - r2) < 1e-12:
        raise ValueError("frequency equals the natural frequency; amplification is unbounded")
    return 1.0 / abs(1.0 - r2)


def expected_rao(mode: str, omega: float, heading_deg: float, depth: float,
                 gravity: float = 9.80665, natural_frequency: float | None = None) -> float:
    """Long-wave limit of the RAO magnitude for ``mode`` (per metre of wave amplitude).

    Translations are dimensionless (m/m); rotations are in rad/m. Providing
    ``natural_frequency`` (rad/s) opts roll/pitch into the hydrostatic-moment-only
    oscillator approximation described above. Otherwise the pure slope limit is returned.
    """
    heading_deg = _real(heading_deg, "heading_deg must be real")
    if not math.isfinite(heading_deg):
        raise ValueError("heading_deg must be finite")
    beta = math.radians(heading_deg)
    sine, cosine = math.sin(beta), math.cos(beta)
    # Cardinal-heading zeros must not depend on trigonometric roundoff.
    sine = 0.0 if abs(sine) < 1e-12 else sine
    cosine = 0.0 if abs(cosine) < 1e-12 else cosine
    k = wavenumber(omega, depth, gravity)
    coth = 1.0 if math.isinf(depth) else 1.0 / math.tanh(k * depth)
    if mode == "heave":
        return 1.0
    if mode == "surge":
        return coth * abs(cosine)
    if mode == "sway":
        return coth * abs(sine)
    if mode in _ROTATIONS:
        factor = abs(sine) if mode == "roll" else abs(cosine)
        amplification = (
            1.0 if natural_frequency is None
            else dynamic_amplification(omega, natural_frequency)
        )
        return k * factor * amplification
    if mode == "yaw":
        return k * coth * abs(sine * cosine)
    raise ValueError(f"unknown mode {mode!r}")


@dataclass(frozen=True)
class LongWaveCheck:
    """Comparator result; an inapplicable or zero comparison has no relative difference."""

    observed: float
    expected: float
    tolerance: float
    relative_difference: float | None
    verdict: str  # "not_applicable", "not_implausible" or "implausible"
    absolute_tolerance: float | None = None
    reference_amplitude: float | None = None
    basis: str | None = None  # relative, floor or absolute; None when not applicable


def judge(observed: float, expected: float, tolerance: float, *,
          body_length: float, omega: float, depth: float,
          minimum_wavelength_ratio: float = 10.0,
          absolute_tolerance: float | None = None,
          reference_amplitude: float | None = None) -> LongWaveCheck:
    """Compare only when wavelength exceeds the stated multiple of body length.

    The default screening criterion is wavelength > 10 body lengths (kL < 2*pi/10).
    This is an explicit applicability screen, not an error bound; callers may fix a
    stricter ratio in advance. ``body_length`` and ``depth`` are metres, ``omega``
    is rad/s. With ``reference_amplitude``, the allowed absolute difference is
    ``max(tolerance * max(abs(observed), abs(expected)),
    (tolerance / 4) * reference_amplitude)`` (QA amendment A1, rule T1). Fix that positive
    reference before observing results, e.g. the largest comparator magnitude
    for the same quantity across the compared headings at this period. It has
    the same units as the RAO; never derive it from observed values or errors.

    Without a reference, nonzero comparators use the same larger-magnitude
    relative allowance. An exact zero
    requires ``absolute_tolerance`` in RAO units instead. The two tolerance bases
    are mutually exclusive. ``relative_difference`` remains the signed difference
    divided by expected (None for zero) and is informational. Both relative routes
    judge on the larger magnitude, with the reference floor applied when supplied.
    """
    inputs = (observed, expected, tolerance, body_length, minimum_wavelength_ratio)
    if not all(math.isfinite(_real(value, "comparison inputs must be real")) for value in inputs):
        raise ValueError("comparison inputs must be finite")
    if tolerance < 0 or body_length <= 0 or minimum_wavelength_ratio <= 1:
        raise ValueError("tolerance must be nonnegative, length positive and wavelength ratio > 1")
    if absolute_tolerance is not None and (
        not math.isfinite(_real(absolute_tolerance, "absolute tolerance must be real")) or absolute_tolerance < 0
    ):
        raise ValueError("absolute tolerance must be finite and nonnegative")
    if reference_amplitude is not None:
        if not math.isfinite(_real(reference_amplitude, "reference amplitude must be real")) or reference_amplitude <= 0:
            raise ValueError("reference amplitude must be finite and positive")
        if absolute_tolerance is not None:
            raise ValueError("provide either reference amplitude or absolute tolerance")
    wavelength = 2 * math.pi / wavenumber(omega, depth)
    if wavelength <= minimum_wavelength_ratio * body_length:
        return LongWaveCheck(observed, expected, tolerance, None, "not_applicable",
                             absolute_tolerance, reference_amplitude)
    if reference_amplitude is not None:
        relative = tolerance * max(abs(observed), abs(expected))
        floor = 0.25 * tolerance * reference_amplitude
        allowed = max(relative, floor)
        basis = "relative" if relative >= floor else "floor"
        difference = observed - expected
        verdict = ("not_implausible" if abs(difference) <= allowed or math.isclose(
                       abs(difference), allowed, rel_tol=1e-12, abs_tol=0.0)
                   else "implausible")
        rel = difference / expected if expected != 0.0 else None
        return LongWaveCheck(observed, expected, tolerance, rel, verdict,
                             reference_amplitude=reference_amplitude, basis=basis)
    if expected == 0.0:
        if absolute_tolerance is None:
            raise ValueError("a zero comparator requires an absolute tolerance")
        verdict = "not_implausible" if abs(observed) <= absolute_tolerance else "implausible"
        return LongWaveCheck(observed, expected, tolerance, None, verdict, absolute_tolerance, basis="absolute")
    rel = (observed - expected) / expected
    difference = abs(observed - expected)
    allowed = tolerance * max(abs(observed), abs(expected))
    verdict = ("not_implausible" if difference <= allowed or math.isclose(
                   difference, allowed, rel_tol=1e-12, abs_tol=0.0)
               else "implausible")
    return LongWaveCheck(observed, expected, tolerance, rel, verdict, basis="relative")
