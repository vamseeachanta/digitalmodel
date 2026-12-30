# ABOUTME: Petrophysical cutoffs - net/pay flags, net-to-gross and pay summaries.
# ABOUTME: Sample thickness from depth spacing, NaN samples never count as net.
"""Petrophysical cutoff functions.

Net reservoir uses a porosity (and optional Vsh) cutoff; net pay adds a water
saturation cutoff. Samples with a NaN curve value fail every cutoff. Thickness
is the sum of sample intervals (midpoint-bounded) of the flagged samples.
"""

from __future__ import annotations

import numpy as np
import pandas as pd

from digitalmodel.common.validate import finite, finite_values, non_negative


def _arr(name: str, x) -> np.ndarray:
    a = np.asarray(x, dtype=float)
    if a.ndim != 1:
        raise ValueError(f"{name} must be one-dimensional")
    return a


def sample_thickness(depth) -> np.ndarray:
    """Per-sample thickness from monotonic depths (midpoint boundaries)."""
    return np.diff(_sample_edges(depth))


def _sample_edges(depth) -> np.ndarray:
    """Return midpoint edges for at least two strictly increasing finite depths."""
    d = finite_values("depth", depth)
    if d.ndim != 1:
        raise ValueError("depth must be one-dimensional")
    if d.size < 2:
        raise ValueError("depth needs at least 2 samples")
    if np.any(np.diff(d) <= 0):
        raise ValueError("depth must be finite and strictly increasing")
    return np.concatenate(([d[0]], 0.5 * (d[:-1] + d[1:]), [d[-1]]))


def net_flag(porosity, vsh=None, phi_min: float = 0.10, vsh_max: float = 0.40) -> np.ndarray:
    """Boolean net-reservoir flag: porosity >= phi_min and Vsh <= vsh_max."""
    phi = _arr("porosity", porosity)
    flag = (phi >= 0) & (phi <= 1) & (phi >= phi_min)
    if vsh is not None:
        v = _arr("vsh", vsh)
        if v.shape != phi.shape:
            raise ValueError("vsh and porosity must have the same length")
        flag &= (v >= 0) & (v <= 1) & (v <= vsh_max)
    return flag


def pay_flag(porosity, sw, vsh=None, phi_min: float = 0.10,
             sw_max: float = 0.60, vsh_max: float = 0.40) -> np.ndarray:
    """Boolean net-pay flag: net reservoir and Sw <= sw_max."""
    s = _arr("sw", sw)
    net = net_flag(porosity, vsh, phi_min, vsh_max)
    if s.shape != net.shape:
        raise ValueError("sw and porosity must have the same length")
    return net & (s >= 0) & (s <= 1) & (s <= sw_max)


def _flags(flag) -> np.ndarray:
    """Read boolean or numeric flags individually so blanks cannot coerce a log to text.

    Only True or 1 contributes. Blanks, masks and nulls are gaps.
    """
    if isinstance(flag, np.ndarray) and flag.dtype.kind in "biu":
        return np.ma.filled(flag == 1, False)
    result = []
    for value in flag:
        if value is None or value is pd.NA or np.ma.is_masked(value):
            result.append(False)
        elif isinstance(value, str) and not value.strip():
            result.append(False)
        elif isinstance(value, (bool, np.bool_)):
            result.append(bool(value))
        elif isinstance(value, (float, np.floating)) and np.isnan(value):
            result.append(False)
        else:
            result.append(finite("flag", value) == 1)
    return np.asarray(result, dtype=bool)


def net_to_gross(depth, flag) -> float:
    """Net-to-gross = flagged thickness / gross thickness (0..1)."""
    f = _flags(flag)
    dz = sample_thickness(depth)
    if f.shape != dz.shape:
        raise ValueError("flag and depth must have the same length")
    return float(dz[f].sum() / dz.sum())


def pay_zones(depth, flag, min_thickness: float = 0.0) -> list[dict]:
    """Group aligned flags on increasing finite depths, with a finite nonnegative minimum."""
    min_thickness = non_negative("min_thickness", min_thickness)
    f = _flags(flag)
    edges = _sample_edges(depth)
    if f.shape != (len(edges) - 1,):
        raise ValueError("flag and depth must have the same length")
    zones, start = [], None
    for i, on in enumerate(np.append(f, False)):
        if on and start is None:
            start = i
        elif not on and start is not None:
            top, base = edges[start], edges[i]
            if base - top >= min_thickness and base > top:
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
