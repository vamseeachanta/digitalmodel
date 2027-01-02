# ABOUTME: Undrained horizontal-torsion sliding envelope of a rectangular mudmat base (#7319).
# ABOUTME: Closed-form plastic interface solution: uniform shear su, rotation about a point.
"""Horizontal load plus torsion on a rectangular base sliding on undrained clay.

At sliding failure the whole base-soil interface carries the shear stress su,
directed normal to the radius from an instantaneous centre of rotation. With
H along B (the x axis, half-width a = B/2; L along y, b = L/2) the centre lies
on the y axis at (0, y0). Integrating the interface stress gives

    H_c(y0) = su * integral of -(y - y0) / r dA
    T_c(y0) = su * integral of r dA - y0 * H_c(y0),  r = |(x, y - y0)|

over the base. y0 = 0 is pure torsion, T_max = su * integral of r dA about the
centroid (a square: (sqrt 2 + asinh 1) / 6 su B^3); y0 -> infinity is pure
sliding, H_max = su B L. A load (H, T) is checked on its radial path: y0 is
found where T_c / H_c = T / H, and the utilisation is H / H_c (= T / T_c).

This is the lower- and upper-bound interface solution of Dunne (2016),
"Finite element limit analysis of offshore mudmat foundations subject to
combined loads", Proc. 25th European Young Geotechnical Engineers
Conference, Sibiu, pp. 267-274, Section 3.1, Eqs. (1)-(5) (ISSMGE online
library, open access); the paper reports that its bounds coincide and agree
with finite element limit analysis. The integrals are evaluated here in closed
form. The base is rigid, the interface fully rough and su uniform over it;
uplift and soil failure below the base are not checked (``mudmat_vhm`` covers
bearing). Accepted input: B and L finite and positive, su finite and
positive, H finite and >= 0, T finite (its sign does not matter).
"""

from __future__ import annotations

import math

from digitalmodel.common import validate as _v

REFERENCE = ("Dunne (2016), Proc. 25th EYGEC Sibiu, Section 3.1 Eqs. (1)-(5): "
             "undrained horizontal-torsion interface sliding of a rectangular base")


def _p(u: float, v: float) -> float:
    """Integral of sqrt(x^2 + y^2) over [0, u] x [0, |v|], signed by v."""
    w = abs(v)
    if w == 0.0:
        return 0.0
    d = math.hypot(u, w)
    value = (2.0 * u * w * d + u ** 3 * math.asinh(w / u) + w ** 3 * math.asinh(u / w)) / 6.0
    return math.copysign(value, v)


def _q(a: float, c: float) -> float:
    """Integral of sqrt(x^2 + c^2) over x in [0, a]."""
    c = abs(c)
    return 0.5 * (a * math.hypot(a, c) + c * c * math.asinh(a / c)) if c > 0.0 else 0.5 * a * a


def _resultants(a: float, b: float, y0: float) -> tuple[float, float]:
    """H_c / su and T_c / su for rotation about (0, y0)."""
    # P = integral r dA, H = P', T = P - y0 H. Avoid cancellation at both limits.
    if y0 < 1e-6 * b:
        # Taylor expansion about pure torsion, P''(0) = 4 q'(b).
        horizontal = 4 * b * math.asinh(a / b) * y0
        return horizontal, 4 * _p(a, b) - 0.5 * y0 * horizontal
    if y0 > 100 * max(a, b):
        # Expand r in 1/y0, averaging x², y² and x⁴ over the rectangle.
        # T/area = <x²>/y0 + (2<x²y²> - <x⁴>/2)/y0³ + O(y0^-5).
        area = 4 * a * b
        x2 = (a / y0)**2 / 3
        correction = x2 * (2 * (b / y0)**2 / 3 - 0.3 * (a / y0)**2)
        return area * (1 - x2 / 2 - 0.75 * correction), area * y0 * (x2 + correction)
    low, high = -b - y0, b - y0
    horizontal = 2.0 * (_q(a, low) - _q(a, high))
    polar = 2.0 * (_p(a, high) - _p(a, low))
    return horizontal, polar - y0 * horizontal


def horizontal_torsion_sliding(
    *, width_b_m: float, length_l_m: float, su_kpa: float,
    horizontal_load_kn: float, torsion_knm: float,
) -> dict[str, float | str]:
    """Sliding capacity of a rectangular base under H (along B) and torsion T.

    All inputs are finite real scalars. Width and length (m) and undrained
    strength (kPa) must be positive. H (kN) is non-negative and T (kN·m)
    may have either sign.

    Returns sliding_capacity_kn (H_max), torsion_capacity_knm (T_max), the
    capacities horizontal_capacity_kn and torsion_path_capacity_knm on the
    load's radial path, rotation_centre_m (infinite for T = 0 or a radius
    beyond float range), utilisation and reference. If rounding would hide
    an overload at either limit, utilisation is the next float above one.
    """
    width = _v.positive("width_b_m", width_b_m)
    length = _v.positive("length_l_m", length_l_m)
    su = _v.positive("su_kpa", su_kpa)
    horizontal = _v.non_negative("horizontal_load_kn", horizontal_load_kn)
    torsion = abs(_v.finite("torsion_knm", torsion_knm))
    a, b = 0.5 * width, 0.5 * length
    h_max, t_max = su * width * length, su * _resultants(a, b, 0.0)[1]
    out = {"sliding_capacity_kn": h_max, "torsion_capacity_knm": t_max, "reference": REFERENCE}
    if torsion == 0.0:
        utilisation = horizontal / h_max
        return {**out, "horizontal_capacity_kn": h_max, "torsion_path_capacity_knm": 0.0,
                "rotation_centre_m": math.inf, "utilisation": utilisation}
    if horizontal == 0.0:
        return {**out, "horizontal_capacity_kn": 0.0, "torsion_path_capacity_knm": t_max,
                "rotation_centre_m": 0.0, "utilisation": torsion / t_max}

    # Both loads are nonzero. Meeting either pure-load limit leaves no
    # capacity for the other load, even if the reduction rounds away.
    outside = horizontal >= h_max or torsion >= t_max
    ratio = torsion / horizontal
    k = 4.0 * su * b * math.asinh(a / b)
    u = (ratio / a) * (3.0 / a)  # leading estimate of 1/y0 from T/H = <x²>/y0
    if u * max(a, b) < 1e-4:
        # Near sliding, invert the large-y0 series instead of bisecting
        # next to 1. T_c/H_c = <x²> u [1 + (2 b²/3 - 2 a²/15) u² + O(u⁴)].
        # The fourth power of the scaled reciprocal is below 1e-16 here.
        u *= 1.0 + (2.0 / 15.0 * (a * u)**2 - 2.0 / 3.0 * (b * u)**2)
        y0 = 1.0 / u if u else math.inf
        # Same expansion as _resultants, keeping the loss separate from H_max.
        au2 = (a * u)**2
        correction = 2.0 * (b * u)**2 / 3.0 - 0.3 * au2
        loss = h_max * (au2 / 6.0) * (1.0 + 1.5 * correction)
        h_c = h_max - loss
        t_c = h_max * (a / 3.0) * (a * u) * (1.0 + correction)
        if math.isinf(y0):  # T/H or 1/y0 can underflow for nonzero T
            t_c = torsion * (h_c / horizontal)
        utilisation = horizontal / h_c
        outside = outside or loss > h_max - horizontal
    elif ratio > t_max / (1e-4 * b * k):
        # Near pure torsion the two q terms cancel. Expand about y0 = 0:
        # H_c = k y0 + O(y0^3), dT_c = -y0 dH_c. Solve the resulting
        # quadratic on the load ray, keeping the small loss separate from T_max.
        y0 = (2.0 * t_max / k) / (ratio + math.hypot(ratio, math.sqrt(2.0 * t_max / k)))
        h_c = k * y0
        loss = 0.5 * y0 * h_c
        t_c = t_max - loss
        utilisation = torsion / t_c
        outside = outside or loss > t_max - torsion
    else:
        scale = math.hypot(a, b)
        low, high = 0.0, 1.0  # y0 = scale * s / (1 - s); T_c / H_c falls as s rises
        for _ in range(200):
            middle = 0.5 * (low + high)
            if middle == low or middle == high:
                break
            h_c, t_c = _resultants(a, b, scale * middle / (1.0 - middle))
            if t_c > ratio * h_c:
                low = middle
            else:
                high = middle
        y0 = scale * low / (1.0 - low)
        h_c, t_c = (su * value for value in _resultants(a, b, y0))
        # Keep the returned pair on the load ray using the better resolved capacity.
        if y0 < scale:
            utilisation = torsion / t_c
            h_c = t_c / ratio
        else:
            utilisation = horizontal / h_c
            t_c = ratio * h_c

    if outside and utilisation <= 1.0:
        utilisation = math.nextafter(1.0, math.inf)
    return {**out, "horizontal_capacity_kn": h_c, "torsion_path_capacity_knm": t_c,
            "rotation_centre_m": y0, "utilisation": utilisation}
