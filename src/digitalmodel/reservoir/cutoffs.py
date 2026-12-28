# ABOUTME: Petrophysical cutoffs - net/pay flags, net-to-gross and pay summaries.
# ABOUTME: Pure numpy; sample thickness from depth spacing, NaN samples never count as net.
"""Petrophysical cutoff functions.

Net reservoir uses a porosity (and optional Vsh) cutoff; net pay adds a water
saturation cutoff. Samples with a NaN curve value fail every cutoff. Thickness
is the sum of sample intervals (midpoint-bounded) of the flagged samples.
"""

from __future__ import annotations

from math import ulp

import numpy as np

from digitalmodel.common.validate import finite_values, non_negative, non_negative_values


def _arr(name: str, x) -> np.ndarray:
    a = np.asarray(x, dtype=float)
    if a.ndim != 1:
        raise ValueError(f"{name} must be one-dimensional")
    return a


def sample_thickness(depth) -> np.ndarray:
    """Per-sample thickness from monotonic depths (midpoint boundaries)."""
    d = _arr("depth", depth)
    if d.size < 2:
        raise ValueError("depth needs at least 2 samples")
    if not np.all(np.isfinite(d)) or np.any(np.diff(d) <= 0):
        raise ValueError("depth must be finite and strictly increasing")
    edges = np.concatenate(([d[0]], 0.5 * (d[:-1] + d[1:]), [d[-1]]))
    return np.diff(edges)


def net_flag(porosity, vsh=None, phi_min: float = 0.10, vsh_max: float = 0.40) -> np.ndarray:
    """Boolean net-reservoir flag: porosity >= phi_min and Vsh <= vsh_max."""
    phi = _arr("porosity", porosity)
    flag = phi >= phi_min
    if vsh is not None:
        v = _arr("vsh", vsh)
        if v.shape != phi.shape:
            raise ValueError("vsh and porosity must have the same length")
        flag &= v <= vsh_max
    return flag


def pay_flag(porosity, sw, vsh=None, phi_min: float = 0.10,
             sw_max: float = 0.60, vsh_max: float = 0.40) -> np.ndarray:
    """Boolean net-pay flag: net reservoir and Sw <= sw_max."""
    s = _arr("sw", sw)
    net = net_flag(porosity, vsh, phi_min, vsh_max)
    if s.shape != net.shape:
        raise ValueError("sw and porosity must have the same length")
    return net & (s <= sw_max)


def net_to_gross(depth, flag) -> float:
    """Net-to-gross = flagged thickness / gross thickness (0..1)."""
    f = np.asarray(flag, dtype=bool)
    dz = sample_thickness(depth)
    if f.shape != dz.shape:
        raise ValueError("flag and depth must have the same length")
    return float(dz[f].sum() / dz.sum())


def pay_zones(depth, flag, min_thickness: float = 0.0) -> list[dict]:
    """Return contiguous intervals at or above the inclusive thickness limit.

    Supply at least two strictly increasing finite real depths and matching
    one-dimensional numeric 0/1 flags (convert boolean masks to integers).
    The minimum is a finite nonnegative real in the same units as depth.
    """
    min_thickness = non_negative("min_thickness", min_thickness)
    d = finite_values("depth", depth)
    f = non_negative_values("flag", flag)
    if np.any((f != 0) & (f != 1)):
        raise ValueError("flag must contain only numeric 0 or 1")
    dz = sample_thickness(d)
    if f.shape != dz.shape:
        raise ValueError("flag and depth must have the same length")
    # Midpoint edges, as in sample_thickness; d +/- dz/2 is wrong for uneven spacing.
    edges = np.concatenate(([d[0]], 0.5 * (d[:-1] + d[1:]), [d[-1]]))
    zones, start = [], None
    for i, on in enumerate(np.append(f, False)):
        if on and start is None:
            start = i
        elif not on and start is not None:
            top, base = edges[start], edges[i]
            # Allow for decimal depths rounding on input, rounding of both
            # midpoints and their difference, and the stated minimum.
            tolerance = 3 * ulp(max(abs(top), abs(base))) + ulp(min_thickness)
            if base - top >= min_thickness - tolerance and base > top:
                zones.append({"top": float(top), "base": float(base),
                              "thickness": float(base - top)})
            start = None
    return zones


def cutoff_summary(depth, porosity, sw, vsh=None, **cutoffs) -> dict:
    """Gross, net, pay thickness, N/G and mean porosity/Sw over pay."""
    kw_net = {k: v for k, v in cutoffs.items() if k in ("phi_min", "vsh_max")}
    net = net_flag(porosity, vsh, **kw_net)
    pay = pay_flag(porosity, sw, vsh, **cutoffs)
    dz = sample_thickness(depth)
    phi, s = _arr("porosity", porosity), _arr("sw", sw)
    pay_h = float(dz[pay].sum())
    return {
        "gross": float(dz.sum()),
        "net": float(dz[net].sum()),
        "pay": pay_h,
        "net_to_gross": float(dz[net].sum() / dz.sum()),
        "pay_to_gross": pay_h / float(dz.sum()),
        "mean_porosity_pay": float(np.average(phi[pay], weights=dz[pay])) if pay.any() else float("nan"),
        "mean_sw_pay": float(np.average(s[pay], weights=dz[pay])) if pay.any() else float("nan"),
    }
