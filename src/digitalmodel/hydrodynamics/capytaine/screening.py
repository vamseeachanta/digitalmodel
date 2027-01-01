# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Dimensional transformations and comparisons for diffraction screening.

Physical relations carry their sources below. Interpolation, comparison
normalisation and resonance bands are screening assumptions rather than
additional measured data.
"""

from __future__ import annotations

import numbers

import numpy as np
from scipy.optimize import brentq

from digitalmodel.common import validate


def normalised_difference(computed: np.ndarray, held: np.ndarray) -> np.ndarray:
    """Return percent differences relative to the held maximum over periods.

    The normalisation is assumed, based on previous experience. Period is
    axis zero. A zero held reference gives NaN, identifying an undefined
    relative comparison rather than introducing an artificial denominator.

    Args:
        computed: Computed values with period on axis zero.
        held: Reference values with identical dimensions.

    Returns:
        Percent differences, or NaN where the held maximum is zero.
    """
    dtype = complex if np.iscomplexobj(computed) or np.iscomplexobj(held) else float
    computed = np.asarray(computed, dtype=dtype)
    held = np.asarray(held, dtype=dtype)
    if computed.shape != held.shape or held.ndim == 0:
        raise ValueError("Comparison arrays must have matching period dimensions")
    scale = np.max(np.abs(held), axis=0)
    result = np.full(held.shape, np.nan, dtype=dtype)
    np.divide(100.0 * (computed - held), scale, out=result, where=scale > 0.0)
    return result


def rigid_body_mass_matrix(mass: float, cog: np.ndarray, inertia_at_cog: np.ndarray) -> np.ndarray:
    """Transfer rigid-body inertia from the centre of mass to the body origin.

    Moebs, Ling and Sanny (2016), University Physics Volume 1, section 10.5,
    equation 10.20, gives the parallel-axis theorem. The tensor and cross
    blocks follow from kinetic energy with v_CG = v_origin + omega cross r.
    https://openstax.org/books/university-physics-volume-1/pages/10-5-calculating-moments-of-inertia

    Args:
        mass: Body mass in kg.
        cog: Centre-of-mass offset from the origin, in m.
        inertia_at_cog: Three-by-three inertia tensor in kg.m2.

    Returns:
        Six-by-six mass matrix about the origin.
    """
    r = np.asarray(cog, dtype=float)
    inertia = np.asarray(inertia_at_cog, dtype=float)
    if mass <= 0.0 or not np.isfinite(mass) or r.shape != (3,) or inertia.shape != (3, 3):
        raise ValueError("Mass, centre of mass and inertia tensor have invalid dimensions")
    if not np.all(np.isfinite(r)) or not np.all(np.isfinite(inertia)):
        raise ValueError("Mass properties must be finite")
    if not np.allclose(inertia, inertia.T, rtol=1e-12, atol=0):
        raise ValueError("Inertia tensor must be symmetric")
    # Each principal moment integrates the squared distances along two axes.
    i, j, k = np.linalg.eigvalsh(inertia)
    if i < 0 or k > (i + j) * (1 + 1e-12):
        raise ValueError("Principal moments must be nonnegative and satisfy triangle inequalities")
    x, y, z = r
    cross = np.array([[0.0, -z, y], [z, 0.0, -x], [-y, x, 0.0]])
    transform = np.block([[np.eye(3), -cross], [np.zeros((3, 3)), np.eye(3)]])
    centred = np.zeros((6, 6))
    centred[:3, :3] = mass * np.eye(3)
    centred[3:, 3:] = inertia
    return transform.T @ centred @ transform


def finite_depth_wave_number(period: float, depth: float, gravity: float) -> float:
    """Solve omega squared = g k tanh(k h) for a positive wave number.

    MIT (2005), Marine Hydrodynamics, Lecture 20, section 6.2.4, page 6,
    equation (6), supplies the finite-depth dispersion relation.
    https://ocw.mit.edu/courses/2-20-marine-hydrodynamics-13-021-spring-2005/5d48a5937971d973fd8ca90c051a83f8_lecture20.pdf

    Args:
        period: Wave period in s.
        depth: Water depth in m.
        gravity: Acceleration of gravity in m/s2.

    Accepted inputs are real scalars (Python or NumPy integers and floats)
    that are finite and positive. NaN, infinity, None, booleans, text and
    arrays raise ValueError. NumPy time deltas also raise ValueError. The
    terms omega^2, omega^2 / g and omega^2 h / g must also be finite normal
    floats (at least the smallest normal double, about 2.2e-308); otherwise
    ValueError names the term (issue 6392). A root k = (k h) / h that
    overflows (a subnormal depth) also raises ValueError.

    The root is solved in the dimensionless form x tanh(x) = omega^2 h / g,
    x = k h, to a relative tolerance (brentq rtol of four machine epsilons)
    inside a factor-two bracket, so the residual stays near machine precision
    relative to omega squared at long periods too (issue 6390) and no
    intermediate product can overflow or underflow.

    Returns:
        Wave number in rad/m.
    """
    values = (period, depth, gravity)
    if not all(isinstance(v, numbers.Real) and not isinstance(v, (bool, np.bool_, np.timedelta64))
               for v in values):
        raise ValueError("Dispersion inputs must be real scalars, not booleans or time deltas")
    period, depth, gravity = (float(v) for v in values)
    if not all(np.isfinite(value) and value > 0.0 for value in (period, depth, gravity)):
        raise ValueError("Dispersion inputs must be finite and positive")
    omega = 2.0 * np.pi / period
    omega_squared = omega * omega
    terms = (("omega^2", omega_squared), ("omega^2 / g", omega_squared / gravity),
             ("omega^2 h / g", omega_squared / gravity * depth))
    for name, term in terms:
        if not (np.isfinite(term) and term >= np.finfo(float).tiny):
            raise ValueError(f"{name} = {term!r} is outside the floating-point range "
                             f"(period={period!r} s, depth={depth!r} m, gravity={gravity!r} m/s2)")
    # Solve the dimensionless form x tanh(x) = D for x = k h, with
    # D = omega^2 h / g in [tiny, MAX]. The residual x tanh(x) / D - 1 is of
    # order one, so neither it nor brentq's internal products can overflow
    # or underflow (g k overflowed or k * f underflowed before; after-merge
    # read of PR 6659). Since tanh(x) <= 1 and tanh(x) <= x, the root is at
    # least max(D, sqrt(D)); for D above about 19, tanh(D) rounds to one and
    # D is the root itself, so the doubling stays below about 3 * max(D, 1).
    scaled_depth = terms[2][1]
    residual = lambda x: x * np.tanh(x) / scaled_depth - 1.0
    lower = max(scaled_depth, np.sqrt(scaled_depth))
    if residual(lower) >= 0.0:
        root = lower
    else:
        upper = 2.0 * lower
        while residual(upper) < 0.0:
            lower, upper = upper, 2.0 * upper
        eps = np.finfo(float).eps
        root = brentq(residual, lower, upper, xtol=np.finfo(float).tiny, rtol=4.0 * eps)
    wave_number = root / depth
    if not np.isfinite(wave_number):
        raise ValueError(f"wave number k = (k h) / h = {root!r} / {depth!r} overflows; the depth is "
                         f"too small (period={period!r} s, depth={depth!r} m, gravity={gravity!r} m/s2)")
    return float(wave_number)


def natural_period(periods: np.ndarray, added_mass: np.ndarray, mass: float, stiffness: float) -> float:
    """Iterate the diagonal natural period on the stored added-mass curve.

    Moebs, Ling and Sanny (2016), University Physics Volume 1, section 15.1,
    equation 15.10, gives T = 2 pi sqrt(m/k). The effective mass is M + A(T).
    Linear interpolation is assumed, based on previous experience. A result
    outside the stored periods is not bracketed by the added-mass data and
    raises ValueError.
    https://openstax.org/books/university-physics-volume-1/pages/15-1-simple-harmonic-motion

    Args:
        periods: Stored periods in s.
        added_mass: Diagonal added mass at those periods.
        mass: Corresponding rigid-body mass or moment of inertia.
        stiffness: Corresponding restoring coefficient.

    Returns:
        Converged natural period in s.
    """
    periods = np.asarray(periods, dtype=float)
    added_mass = np.asarray(added_mass, dtype=float)
    if periods.ndim != 1 or periods.shape != added_mass.shape or periods.size < 2:
        raise ValueError("Natural-period interpolation needs matching stored curves")
    if not (np.all(np.isfinite(periods) & (periods > 0.0)) and np.all(np.isfinite(added_mass))):
        raise ValueError("Stored periods must be finite and positive and added mass finite")
    if not all(np.isfinite(v) and v > 0.0 for v in (mass, stiffness)):
        raise ValueError("Natural-period mass and stiffness must be positive")
    order = np.argsort(periods)
    value = 2.0 * np.pi * np.sqrt(mass / stiffness)
    for _ in range(100):
        effective = mass + np.interp(value, periods[order], added_mass[order])
        if not np.isfinite(effective) or effective <= 0.0:
            raise ValueError("The interpolated effective mass is not positive")
        updated = 2.0 * np.pi * np.sqrt(effective / stiffness)
        if abs(updated - value) <= 1e-6 * updated:
            low, high = float(periods.min()), float(periods.max())
            slack = 1e-6 * high  # iteration tolerance
            if not low - slack <= updated <= high + slack:
                raise ValueError(
                    f"Natural period not bracketed: {updated:.4g} s is outside "
                    f"the stored periods {low:g} to {high:g} s"
                )
            return float(updated)
        value = updated
    raise ValueError("The stored added-mass natural-period iteration did not converge")


def drag_band_flags(periods: np.ndarray, natural_periods: list[float]) -> np.ndarray:
    """Flag periods within twenty percent of a heave, roll or pitch period.

    The plus/minus twenty-percent band is assumed, based on previous experience.
    A period T is flagged when |T - Tn| <= 0.2 Tn for any natural period Tn.
    Both band edges are inside the band. The comparison allows a relative
    tolerance of sixteen machine epsilons of Tn (about 3.6e-15 Tn), so an
    edge that is exact in decimal, such as 4.8 s and 7.2 s for Tn = 6 s, is
    flagged for every Tn whatever the float rounding (issue 6742).

    Accepted inputs: periods is an array or sequence of finite, positive
    real numbers (``validate.finite_values``, then a positivity check);
    each natural period is a finite, positive real scalar
    (``validate.positive``). Booleans, None, NaN, infinity, complex values,
    masked entries, timedelta and datetime values and text raise
    ValueError or TypeError. An empty list of natural periods flags nothing.

    Args:
        periods: Wave periods in s.
        natural_periods: Heave, roll and pitch natural periods in s.

    Returns:
        Boolean flags with the same shape as periods.
    """
    periods = validate.finite_values("Wave periods", periods)
    if not np.all(periods > 0.0):
        raise ValueError("Wave periods must be finite and positive")
    half_width = 0.2 + 16.0 * np.finfo(float).eps
    flagged = np.zeros(periods.shape, dtype=bool)
    for natural in natural_periods:
        natural = validate.positive("natural period", natural)
        flagged |= np.abs(periods - natural) <= half_width * natural
    return flagged
