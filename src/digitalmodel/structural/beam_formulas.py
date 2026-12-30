"""Closed-form beam reactions, shears, moments and deflections (AISC beam diagrams).

The cases follow AISC Steel Construction Manual (13th to 15th ed.), Table 3-23
"Shears, Moments and Deflections" (same expressions in Roark's Formulas for
Stress and Strain, Table 8.1). Each function returns a dict with the keys
listed in its docstring. Any consistent units; ``E I`` is the flexural
rigidity, ``l`` the span, ``x`` the position measured from the left support
(or from the free end for cantilevers), loads positive downwards.
Station values use the loaded segment containing x. The older dx_beyond,
dx_mid and Mx_beyond keys are aliases for the corresponding station values.

Implemented cases (AISC case numbers):

* 1  simple beam, uniform load ``w``;
* 7  simple beam, point load ``P`` at centre;
* 8  simple beam, point load ``P`` at ``a`` from the left (``b = l - a``);
* 9  simple beam, two equal loads ``P`` at ``a`` from each support;
* 12 cantilever (free end at ``x = 0``), uniform load;
* 13 cantilever, point load at the free end;
* 14 cantilever, point load at ``a`` from the free end (``b = l - a``);
* 15 propped cantilever (fixed at right), uniform load;
* 16 propped cantilever, point load at centre;
* 23 fixed-fixed, uniform load;
* 24 fixed-fixed, point load at centre;
* 25 fixed-fixed, point load at ``a`` from the left;
* 29 two equal continuous spans, uniform load on both.
"""

from __future__ import annotations

import math

from digitalmodel.common.validate import finite, in_range, non_negative, positive

__all__ = [
    "rectangle_second_moment",
    "simple_uniform",
    "simple_center_load",
    "simple_point_load",
    "simple_two_symmetric_loads",
    "cantilever_uniform",
    "cantilever_end_load",
    "cantilever_point_load",
    "propped_uniform",
    "propped_center_load",
    "fixed_uniform",
    "fixed_center_load",
    "fixed_point_load",
    "two_span_uniform",
]


#: Exact propped-cantilever (and two-span) uniform-load coefficient: the
#: maximum deflection is ``w l^4 / (PROPPED_UNIFORM_DMAX_DIVISOR * E I)`` at
#: ``x / l = (1 + sqrt(33)) / 16`` from the pinned end. The tables round the
#: divisor to 185 (exact 184.63), which makes the tabulated maximum deflection 0.2 % low.
_XI = (1.0 + math.sqrt(33.0)) / 16.0
PROPPED_UNIFORM_DMAX_DIVISOR = 48.0 / (_XI * (1.0 - 3.0 * _XI**2 + 2.0 * _XI**3))


def _span(l: float, x: float, ei: float, *, half: bool = False) -> tuple[float, float, float]:
    """Convert before taking powers so fixed-width integer dimensions cannot wrap."""
    l = positive("l", l)
    return l, in_range("x", x, 0, l / 2 if half else l), positive("ei", ei)


def rectangle_second_moment(width: float, depth: float) -> float:
    """Second moment of a solid rectangle about its width axis, ``b d^3 / 12``."""
    return positive("width", width) * positive("depth", depth)**3 / 12.0


def simple_uniform(w: float, l: float, x: float, ei: float) -> dict[str, float]:
    """Case 1. Keys: R, Vx, Mmax, Mx, dmax, dx."""
    w = finite("w", w)
    l, x, ei = _span(l, x, ei)
    return {"R": w * l / 2, "Vx": w * (l / 2 - x), "Mmax": w * l**2 / 8, "Mx": w * x / 2 * (l - x),
            "dmax": 5 * w * l**4 / (384 * ei), "dx": w * x / (24 * ei) * (l**3 - 2 * l * x**2 + x**3)}


def simple_center_load(p: float, l: float, x: float, ei: float) -> dict[str, float]:
    """Case 7 (``x <= l/2``). Keys: R, Mmax, Mx, dmax, dx."""
    p = finite("p", p)
    l, x, ei = _span(l, x, ei, half=True)
    return {"R": p / 2, "Mmax": p * l / 4, "Mx": p * x / 2, "dmax": p * l**3 / (48 * ei),
            "dx": p * x / (48 * ei) * (3 * l**2 - 4 * x**2)}


def simple_point_load(p: float, a: float, b: float, x: float, ei: float) -> dict[str, float]:
    """Case 8. Keys: R1, R2, Mmax, Mx, dmax, da, dx, dx_beyond.

    ``dmax`` is taken with the longer segment as ``a`` in the tabulated
    expression, so it is the same for a load at ``a`` or at ``b``.
    """
    p, ei = finite("p", p), positive("ei", ei)
    a, b = positive("a", a), positive("b", b)
    l = a + b
    x = in_range("x", x, 0, l)
    big, small = max(a, b), min(a, b)
    # Take the free body from the support on the same side of the load.
    s, opposite = (x, b) if x <= a else (l - x, a)
    mx = p * opposite * s / l
    dx = mx / (6 * ei) * (l**2 - opposite**2 - s**2)
    return {"R1": p * b / l, "R2": p * a / l, "Mmax": p * a * b / l, "Mx": mx,
            "dmax": p * big * small * (big + 2 * small) * math.sqrt(3 * big * (big + 2 * small)) / (27 * ei * l),
            "da": p * a**2 * b**2 / (3 * ei * l), "dx": dx, "dx_beyond": dx}


def simple_two_symmetric_loads(p: float, a: float, l: float, x: float, ei: float) -> dict[str, float]:
    """Case 9. Keys: R, Mmax, Mx, dmax, dx, dx_mid."""
    p, a = finite("p", p), positive("a", a)
    l, x, ei = _span(l, x, ei)
    if 2 * a > l:
        raise ValueError("2 a must not exceed l")
    s = min(x, l - x)
    if s <= a:
        dx = p * s / (6 * ei) * (3 * l * a - 3 * a**2 - s**2)
    else:
        dx = p * a / (6 * ei) * (3 * l * s - 3 * s**2 - a**2)
    return {"R": p, "Mmax": p * a, "Mx": p * min(s, a),
            "dmax": p * a / (24 * ei) * (3 * l**2 - 4 * a**2), "dx": dx, "dx_mid": dx}


def cantilever_uniform(w: float, l: float, x: float, ei: float) -> dict[str, float]:
    """Case 12. Keys: R, Vx, Mmax, Mx, dmax, dx."""
    w = finite("w", w)
    l, x, ei = _span(l, x, ei)
    return {"R": w * l, "Vx": w * x, "Mmax": w * l**2 / 2, "Mx": w * x**2 / 2, "dmax": w * l**4 / (8 * ei),
            "dx": w / (24 * ei) * (x**4 - 4 * l**3 * x + 3 * l**4)}


def cantilever_end_load(p: float, l: float, x: float, ei: float) -> dict[str, float]:
    """Case 13. Keys: R, Mmax, Mx, dmax, dx."""
    p = finite("p", p)
    l, x, ei = _span(l, x, ei)
    return {"R": p, "Mmax": p * l, "Mx": p * x, "dmax": p * l**3 / (3 * ei),
            "dx": p / (6 * ei) * (2 * l**3 - 3 * l**2 * x + x**3)}


def cantilever_point_load(p: float, a: float, b: float, x: float, ei: float) -> dict[str, float]:
    """Case 14. Keys: R, Mmax, Mx, dmax, da, dx, dx_beyond."""
    p, ei = finite("p", p), positive("ei", ei)
    a, b = non_negative("a", a), positive("b", b)
    l = a + b
    x = in_range("x", x, 0, l)
    if x <= a:
        dx = p * b**2 / (6 * ei) * (3 * l - 3 * x - b)
    else:
        dx = p * (l - x) ** 2 / (6 * ei) * (3 * b - l + x)
    return {"R": p, "Mmax": p * b, "Mx": p * max(x - a, 0.0), "dmax": p * b**2 / (6 * ei) * (3 * l - b),
            "da": p * b**3 / (3 * ei), "dx": dx, "dx_beyond": dx}


def propped_uniform(w: float, l: float, x: float, ei: float) -> dict[str, float]:
    """Case 15. Keys: R1, R2, Vx, Mmax, M1, Mx, dmax, dx."""
    w = finite("w", w)
    l, x, ei = _span(l, x, ei)
    r1 = 3 * w * l / 8
    return {"R1": r1, "R2": 5 * w * l / 8, "Vx": r1 - w * x, "Mmax": w * l**2 / 8, "M1": 9 * w * l**2 / 128,
            "Mx": r1 * x - w * x**2 / 2, "dmax": w * l**4 / (PROPPED_UNIFORM_DMAX_DIVISOR * ei),
            "dx": w * x / (48 * ei) * (l**3 - 3 * l * x**2 + 2 * x**3)}


def propped_center_load(p: float, l: float, x: float, ei: float) -> dict[str, float]:
    """Case 16. Keys: R1, R2, Mmax, M1, Mx, Mx_beyond, dmax, d_load, dx, dx_beyond."""
    p = finite("p", p)
    l, x, ei = _span(l, x, ei)
    if x <= l / 2:
        mx = 5 * p * x / 16
        dx = p * x / (96 * ei) * (3 * l**2 - 5 * x**2)
    else:
        mx = p * (l / 2 - 11 * x / 16)
        dx = p / (96 * ei) * (x - l) ** 2 * (11 * x - 2 * l)
    return {"R1": 5 * p / 16, "R2": 11 * p / 16, "Mmax": 3 * p * l / 16, "M1": 5 * p * l / 32,
            "Mx": mx, "Mx_beyond": mx, "dmax": p * l**3 / (48 * ei * math.sqrt(5)),
            "d_load": 7 * p * l**3 / (768 * ei), "dx": dx, "dx_beyond": dx}


def fixed_uniform(w: float, l: float, x: float, ei: float) -> dict[str, float]:
    """Case 23. Keys: R, Vx, Mmax (ends), M1 (centre), Mx, dmax, dx."""
    w = finite("w", w)
    l, x, ei = _span(l, x, ei)
    return {"R": w * l / 2, "Vx": w * (l / 2 - x), "Mmax": w * l**2 / 12, "M1": w * l**2 / 24,
            "Mx": w / 12 * (6 * l * x - l**2 - 6 * x**2), "dmax": w * l**4 / (384 * ei),
            "dx": w * x**2 / (24 * ei) * (l - x) ** 2}


def fixed_center_load(p: float, l: float, x: float, ei: float) -> dict[str, float]:
    """Case 24 (``x <= l/2``). Keys: R, Mmax, Mx, dmax, dx."""
    p = finite("p", p)
    l, x, ei = _span(l, x, ei, half=True)
    return {"R": p / 2, "Mmax": p * l / 8, "Mx": p / 8 * (4 * x - l), "dmax": p * l**3 / (192 * ei),
            "dx": p * x**2 / (48 * ei) * (3 * l - 4 * x)}


def fixed_point_load(p: float, a: float, b: float, x: float, ei: float) -> dict[str, float]:
    """Case 25 (``x <= a``). Keys: R1, R2, M1, M2, Ma, Mx, dmax, da, dx.

    ``dmax`` uses the longer segment as ``a`` in the tabulated expression, so
    it is the same for a load at ``a`` or at ``b``.
    """
    p, ei = finite("p", p), positive("ei", ei)
    a, b = positive("a", a), positive("b", b)
    l = a + b
    x = in_range("x", x, 0, a)
    big, small = max(a, b), min(a, b)
    r1 = p * b**2 / l**3 * (3 * a + b)
    m1 = p * a * b**2 / l**2
    return {"R1": r1, "R2": p * a**2 / l**3 * (a + 3 * b), "M1": m1, "M2": p * a**2 * b / l**2,
            "Ma": 2 * p * a**2 * b**2 / l**3, "Mx": r1 * x - m1,
            "dmax": 2 * p * big**3 * small**2 / (3 * ei * (3 * big + small) ** 2), "da": p * a**3 * b**3 / (3 * ei * l**3),
            "dx": p * b**2 * x**2 / (6 * ei * l**3) * (3 * a * l - 3 * a * x - b * x)}


def two_span_uniform(w: float, l: float, ei: float) -> dict[str, float]:
    """Case 29, each span ``l``. Keys: R1, R2, V2, M1 (centre support), M2 (span), dmax."""
    w, l, ei = finite("w", w), positive("l", l), positive("ei", ei)
    return {"R1": 3 * w * l / 8, "R2": 10 * w * l / 8, "V2": 5 * w * l / 8, "M1": w * l**2 / 8,
            "M2": 9 * w * l**2 / 128, "dmax": w * l**4 / (PROPPED_UNIFORM_DMAX_DIVISOR * ei)}
