"""Mooring pretension balance as a small constrained optimization (#5871).

Line pretensions are chosen as close as possible to a target value while the
lines hold the vessel in plan equilibrium (surge, sway, yaw) against a steady
load. Each line stays within ``[t_min, t_max]``.

    minimise   sum_i (T_i - target)^2
    subject to A T + load = 0,   t_min <= T_i <= t_max

Line ``i`` acts at fairlead ``(x_i, y_i)`` and pulls the vessel along heading
``h_i`` (degrees, anticlockwise from +x). Its column of ``A`` is
``(cos h_i, sin h_i, x_i sin h_i - y_i cos h_i)``.

The default solver is ``scipy.optimize`` (SLSQP). ``solver="gekko"`` runs the
same problem in GEKKO with its local IPOPT build (``remote=False``); GEKKO is
an optional install and is not a project dependency. A layout that cannot
balance the load within the bounds returns ``feasible=False`` with the
bounded least-squares tensions and their force residual.
"""

from __future__ import annotations

import math
import time
from collections.abc import Mapping, Sequence
from typing import Any

import numpy as np

from digitalmodel.marine_ops._checks import finite, finite_all, positive

COLUMNS = ("x", "y", "heading_deg")
_TOL = 1e-6


def _matrix(lines: Mapping[str, Sequence[float]]) -> np.ndarray:
    for key in COLUMNS:
        if key not in lines:
            raise ValueError(f"lines is missing column '{key}'")
    cols = [np.asarray(lines[key], dtype=float).ravel() for key in COLUMNS]
    n = cols[0].size
    if n == 0 or any(c.size != n for c in cols):
        raise ValueError("lines columns must be non-empty and the same length")
    for key, col in zip(COLUMNS, cols):
        finite_all(key, col)
    x, y, h = cols[0], cols[1], np.radians(cols[2])
    return np.vstack([np.cos(h), np.sin(h), x * np.sin(h) - y * np.cos(h)])


def _independent_rows(a: np.ndarray, b: np.ndarray) -> tuple[np.ndarray, np.ndarray]:
    """Drop equilibrium rows the layout cannot act on (e.g. no yaw lever)."""
    u, s, _ = np.linalg.svd(a, full_matrices=False)
    keep = s > _TOL * max(s[0], 1.0)
    basis = u[:, keep]
    return basis.T @ a, basis.T @ b


def _scipy(a, b, target, t_min, t_max):
    from scipy.optimize import minimize

    n = a.shape[1]
    res = minimize(
        lambda t: float(np.sum((t - target) ** 2)),
        np.full(n, target),
        jac=lambda t: 2.0 * (t - target),
        method="SLSQP",
        bounds=[(t_min, t_max)] * n,
        constraints=[{"type": "eq", "fun": lambda t: a @ t - b, "jac": lambda t: a}],
        options={"ftol": 1e-12, "maxiter": 500},
    )
    return res.x, bool(res.success)


def _gekko(a, b, target, t_min, t_max):
    from gekko import GEKKO

    m = GEKKO(remote=False)
    t = [m.Var(value=target, lb=t_min, ub=t_max) for _ in range(a.shape[1])]
    for row, rhs in zip(a, b):
        m.Equation(sum(float(c) * ti for c, ti in zip(row, t)) == float(rhs))
    m.Minimize(sum((ti - target) ** 2 for ti in t))
    try:
        m.solve(disp=False)
    except Exception:  # GEKKO raises on solver failure  # noqa: BLE001
        return np.full(a.shape[1], target), False
    finally:
        m.cleanup()
    return np.array([ti.value[0] for ti in t], dtype=float), True


def balance_pretension(
    lines: Mapping[str, Sequence[float]],
    target: float,
    t_min: float,
    t_max: float,
    load: Sequence[float] = (0.0, 0.0, 0.0),
    solver: str = "scipy",
) -> dict[str, Any]:
    """Return line pretensions nearest ``target`` that balance ``load``.

    ``lines`` holds equal-length columns ``x``, ``y`` (m) and ``heading_deg``.
    ``target``, ``t_min`` and ``t_max`` are line tensions (kN); ``load`` is
    the steady (Fx kN, Fy kN, Mz kN.m) on the vessel. Returns ``tension``
    (kN per line), ``residual`` (norm of the unbalanced load), ``feasible``,
    ``solver`` and ``seconds`` (solve wall time).
    """
    if solver not in ("scipy", "gekko"):
        raise ValueError(f"solver must be 'scipy' or 'gekko', got {solver!r}")
    target, t_min, t_max = float(target), float(t_min), float(t_max)
    finite(target=target)
    positive(t_max=t_max)
    finite(t_min=t_min)
    if not 0.0 <= t_min <= t_max:
        raise ValueError(f"need 0 <= t_min <= t_max, got t_min={t_min}, t_max={t_max}")
    load_v = np.asarray(load, dtype=float).ravel()
    if load_v.size != 3:
        raise ValueError("load must be (Fx, Fy, Mz)")
    finite_all("load", load_v)

    a_full = _matrix(lines)
    a, b = _independent_rows(a_full, -load_v)
    start = time.perf_counter()
    tension, ok = (_scipy if solver == "scipy" else _gekko)(a, b, target, t_min, t_max)
    residual = float(np.linalg.norm(a_full @ tension + load_v))
    if not ok or residual > _TOL * max(1.0, float(np.abs(load_v).max()), target):
        from scipy.optimize import lsq_linear

        tension = lsq_linear(a_full, -load_v, bounds=(t_min, t_max)).x
        residual = float(np.linalg.norm(a_full @ tension + load_v))
        ok = residual <= _TOL * max(1.0, target)
    return {
        "tension": [float(v) for v in tension],
        "residual": residual,
        "feasible": bool(ok and math.isfinite(residual)),
        "solver": solver,
        "seconds": time.perf_counter() - start,
    }
