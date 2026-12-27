"""Still-water longitudinal bending of a floating dock during a lift (#5868).

The dock is a free-free beam of length L. Weights are uniform blocks along
it, from the aft end at x = 0: the dock lightship, each ballast tank, and the
ship's keel-block reaction over the blocked length. The block reaction comes
from ``floating_dock_screen.dock_stage`` (ship mass less the ship's own
displaced mass) or ``docking_critical_instant``; it is not the ship mass.

Buoyancy is that of a wall-sided box at a small trim: linear along the length,
with total equal to the total weight and centroid at the weight's LCG. That
needs the LCG in the middle third of the length, so that buoyancy stays
non-negative at both ends; outside it the bottom lifts clear and the screen
refuses the case.

The shear is V(x) = integral of (buoyancy - weight) from 0 to x and the moment
M(x) = integral of V. Both are exact for these load shapes; each extreme of M
lies at an end, a block edge or a zero of V, and all of those are checked.
Hogging is positive, sagging negative; results are in kN.m with g = 9.80665.

Accepted domain: length real, finite and positive; loads a list or tuple
of (x_start, x_end, mass) lists or tuples of finite reals with 0 <= x_start < x_end <= L and
mass >= 0, and at least one positive mass. An edge within rel 1e-9 of 0 or L
counts as on it. Booleans, None, NaN, infinity, text, complex, masked and
time values are refused (``digitalmodel.common.validate``).

Not covered: the dock's section modulus and any allowable moment (these come
from the dock's class rules or operating manual and are caller inputs),
wave bending and hull form outside a box. A block reaction that is not
uniform enters as strips from ``keel_block_load.uniform_strips``.
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from typing import Sequence

import numpy as np

from digitalmodel.common.validate import finite, non_negative, positive

__all__ = ["G", "DockBending", "dock_still_water_bending", "still_water_moment"]

G = 9.80665  # m/s2, standard gravity


@dataclass(frozen=True)
class DockBending:
    total_mass_t: float
    lcg_m: float
    buoyancy_aft_t_per_m: float
    buoyancy_fwd_t_per_m: float
    max_hogging_kn_m: float
    x_hogging_m: float
    max_sagging_kn_m: float
    x_sagging_m: float


def _on_dock(name: str, x: object, length: float) -> float:
    value = finite(name, x)
    for edge in (0.0, length):
        if math.isclose(value, edge, rel_tol=1e-9, abs_tol=1e-9 * length):
            return edge
    if not 0.0 < value < length:
        raise ValueError(f"{name} must lie on the dock, 0 to {length} m, got {x!r}")
    return value


def _loads(length: float, loads: object) -> list[tuple[float, float, float]]:
    if isinstance(loads, (str, bytes)) or not isinstance(loads, Sequence):
        raise TypeError("loads must be a sequence of (x_start_m, x_end_m, mass_t)")
    out = []
    for i, load in enumerate(loads):
        if isinstance(load, (str, bytes)) or not isinstance(load, Sequence) or len(load) != 3:
            raise TypeError(f"load {i} must be (x_start_m, x_end_m, mass_t), got {load!r}")
        a = _on_dock(f"load {i} x_start_m", load[0], length)
        b = _on_dock(f"load {i} x_end_m", load[1], length)
        if not a < b:
            raise ValueError(f"load {i} needs x_start_m < x_end_m, got {a} and {b}")
        out.append((a, b, non_negative(f"load {i} mass_t", load[2])))
    if not any(m > 0.0 for _, _, m in out):
        raise ValueError("loads must hold at least one positive mass")
    return out


def _buoyancy(length: float, loads: list[tuple[float, float, float]]):
    total = math.fsum(m for _, _, m in loads)
    lcg = math.fsum(m * (a + b) / 2.0 for a, b, m in loads) / total
    slope = 12.0 * total * (lcg - length / 2.0) / length**3
    aft = total / length - slope * length / 2.0
    fwd = total / length + slope * length / 2.0
    for name, end in (("aft", aft), ("fwd", fwd)):
        if math.isclose(end, 0.0, abs_tol=1e-9 * total / length):
            continue
        if end < 0.0:
            raise ValueError(
                f"LCG {lcg:.6g} m lies outside the middle third of {length} m: "
                f"{name} end buoyancy would be negative")
    aft = 0.0 if math.isclose(aft, 0.0, abs_tol=1e-9 * total / length) else aft
    fwd = 0.0 if math.isclose(fwd, 0.0, abs_tol=1e-9 * total / length) else fwd
    return total, lcg, aft, (fwd - aft) / length, fwd


def _moment_t_m(x: float, loads, b0: float, b1: float) -> float:
    """Hogging-positive moment in t.m at x from the aft end."""
    sag = b0 * x * x / 2.0 + b1 * x**3 / 6.0
    for a, b, m in loads:
        w = m / (b - a)
        if x > b:
            sag -= m * (x - (a + b) / 2.0)
        elif x > a:
            sag -= w * (x - a) ** 2 / 2.0
    return -sag


def _shear_t(x: float, loads, b0: float, b1: float) -> float:
    v = b0 * x + b1 * x * x / 2.0
    for a, b, m in loads:
        v -= m / (b - a) * min(max(x - a, 0.0), b - a)
    return v


def still_water_moment(length_m: object, loads: object, x_m: object) -> float:
    """Return the hogging-positive still-water moment (kN.m) at ``x_m``."""
    length = positive("length_m", length_m)
    parsed = _loads(length, loads)
    _, _, b0, b1, _ = _buoyancy(length, parsed)
    return G * _moment_t_m(_on_dock("x_m", x_m, length), parsed, b0, b1)


def dock_still_water_bending(length_m: object, loads: object) -> DockBending:
    """Return the largest hogging and sagging moments of a dock (see module doc)."""
    length = positive("length_m", length_m)
    parsed = _loads(length, loads)
    total, lcg, b0, b1, fwd = _buoyancy(length, parsed)
    edges = sorted({0.0, length, *(e for a, b, _ in parsed for e in (a, b))})
    xs = list(edges)
    for lo, hi in zip(edges, edges[1:]):
        # V is quadratic between edges: three points fix it exactly.
        pts = np.array([lo, (lo + hi) / 2.0, hi])
        coef = np.polyfit(pts - lo, [_shear_t(p, parsed, b0, b1) for p in pts], 2)
        for r in np.roots(coef) if np.any(coef) else []:
            if abs(r.imag) <= 1e-12 * (hi - lo) and 0.0 < r.real < hi - lo:
                xs.append(lo + float(r.real))
    ms = [_moment_t_m(x, parsed, b0, b1) for x in xs]
    i_hog, i_sag = int(np.argmax(ms)), int(np.argmin(ms))
    return DockBending(
        total_mass_t=total, lcg_m=lcg,
        buoyancy_aft_t_per_m=b0, buoyancy_fwd_t_per_m=fwd,
        max_hogging_kn_m=G * max(ms[i_hog], 0.0), x_hogging_m=xs[i_hog],
        max_sagging_kn_m=G * max(-ms[i_sag], 0.0), x_sagging_m=xs[i_sag],
    )
