"""Midship deflection of a floating hull girder from still-water bending (#9477).

Kept apart from ``hull_girder_screening`` so the reports that pin that file's
digest stay reproducible.
"""

from __future__ import annotations

from dataclasses import dataclass
from math import isfinite

import numpy as np
from numpy.polynomial import Polynomial

from digitalmodel.naval_architecture.hull_girder_screening import (
    G_M_S2,
    StillWaterResult,
)


@dataclass(frozen=True)
class GirderDeflection:
    """Bending deflection from the chord through the two ends, upward positive.

    Hogging lifts midship above the ends (positive), sagging lowers it.
    """

    x_m: tuple[float, ...]
    deflection_m: tuple[float, ...]
    midship_x_m: float
    midship_deflection_m: float
    max_deflection_m: float  # signed value of the largest magnitude along the length
    x_max_deflection_m: float
    youngs_modulus_pa: float
    second_moment_m4: float


def _hermite_at(x0, x1, m0, m1, v0, v1, xq):
    """Cubic Hermite M and dM/dx at xq; exact for the quadratic M of a strip."""
    h = x1 - x0
    t = (xq - x0) / h
    m = ((2 * t**3 - 3 * t**2 + 1) * m0 + (t**3 - 2 * t**2 + t) * h * v0
         + (-2 * t**3 + 3 * t**2) * m1 + (t**3 - t**2) * h * v1)
    v = ((6 * t**2 - 6 * t) * m0 / h + (3 * t**2 - 4 * t + 1) * v0
         + (-6 * t**2 + 6 * t) * m1 / h + (3 * t**2 - 2 * t) * v1)
    return m, v


def _interior_extreme(x0, x1, m0, m1, v0, v1, rel_slope0, rel0, scale):
    """Largest |deflection| at an interior zero-slope point of one segment.

    In local s = x - x0 the Hermite moment is a cubic, so the deflection
    relative to the chord is a quintic and its slope a quartic. Returns
    (x, deflection) or (None, 0.0) if the slope has no root inside.
    """
    h = x1 - x0
    if h <= 0:  # repeated station at a strip boundary
        return None, 0.0
    moment = Polynomial([
        m0,
        v0,
        (3 * (m1 - m0) / h - 2 * v0 - v1) / h,
        (2 * (m0 - m1) / h + v0 + v1) / h**2,
    ])
    rel_slope = rel_slope0 + scale * moment.integ()
    rel = rel0 + rel_slope.integ()
    best_x, best_w = None, 0.0
    for root in rel_slope.roots():
        if abs(root.imag) > 1e-9 * max(h, 1.0):
            continue
        s_root = float(root.real)
        if 0.0 < s_root < h:
            w_root = float(rel(s_root))
            if best_x is None or abs(w_root) > abs(best_w):
                best_x, best_w = x0 + s_root, w_root
    return best_x, best_w


def hull_girder_deflection(
    result: StillWaterResult, *, youngs_modulus_pa: float, second_moment_m4: float
) -> GirderDeflection:
    """Integrate EI w'' = -M twice and measure w from the chord through the ends.

    Euler-Bernoulli bending of a free-floating girder with one second moment
    of area along the length (a prismatic box barge). Shear deflection,
    variation of the section along the length and wave loads are not
    included. Between stations M is the cubic Hermite of the station moments
    and shears (dM/dx = shear), so a uniform-load strip is integrated exactly.
    Moments in t m are converted with ``G_M_S2``. The caller gives E and I;
    there are no defaults.

    ``max_deflection_m`` is the largest magnitude along the whole length: the
    stations and every point inside a segment where the deflection curve is
    parallel to the end chord (the roots of the quartic slope), so it does
    not depend on where the stations fall.
    """
    for name, value in (("youngs_modulus_pa", youngs_modulus_pa),
                        ("second_moment_m4", second_moment_m4)):
        if not isfinite(value) or value <= 0:
            raise ValueError(f"{name} must be finite and positive")
    x = list(result.x_m)
    m = list(result.bending_moment_t_m)
    v = list(result.shear_force_t)
    mid = x[0] + 0.5 * (x[-1] - x[0])
    if mid not in x:
        k = next(i for i in range(1, len(x)) if x[i] > mid)
        mq, vq = _hermite_at(x[k - 1], x[k], m[k - 1], m[k], v[k - 1], v[k], mid)
        x.insert(k, mid)
        m.insert(k, mq)
        v.insert(k, vq)

    scale = -G_M_S2 * 1e3 / (youngs_modulus_pa * second_moment_m4)  # t m -> 1/m
    slope = [0.0]
    w = [0.0]
    for i in range(1, len(x)):
        h = x[i] - x[i - 1]
        m0, m1, v0, v1 = m[i - 1], m[i], v[i - 1], v[i]
        one = h * (m0 + m1) / 2 + h**2 * (v0 - v1) / 12
        two = h**2 * (7 * m0 + 3 * m1) / 20 + h**3 * (v0 / 20 - v1 / 30)
        w.append(w[-1] + slope[-1] * h + scale * two)
        slope.append(slope[-1] + scale * one)

    xs = np.asarray(x)
    chord = w[0] + (w[-1] - w[0]) * (xs - xs[0]) / (xs[-1] - xs[0])
    rel = np.asarray(w) - chord
    i_max = int(np.argmax(np.abs(rel)))
    x_max, w_max = float(xs[i_max]), float(rel[i_max])
    chord_slope = (w[-1] - w[0]) / (xs[-1] - xs[0])
    for i in range(1, len(x)):
        x_in, w_in = _interior_extreme(
            x[i - 1], x[i], m[i - 1], m[i], v[i - 1], v[i],
            slope[i - 1] - chord_slope, float(rel[i - 1]), scale,
        )
        if x_in is not None and abs(w_in) > abs(w_max):
            x_max, w_max = x_in, w_in
    return GirderDeflection(
        x_m=tuple(float(val) for val in xs),
        deflection_m=tuple(float(val) for val in rel),
        midship_x_m=float(mid),
        midship_deflection_m=float(rel[x.index(mid)]),
        max_deflection_m=float(w_max),
        x_max_deflection_m=float(x_max),
        youngs_modulus_pa=float(youngs_modulus_pa),
        second_moment_m4=float(second_moment_m4),
    )
