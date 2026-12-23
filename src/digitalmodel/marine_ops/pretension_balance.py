"""Mooring pretension balance as a small constrained optimization (#5871).

Line pretensions are chosen as close as possible to a target value while the
lines hold the vessel in plan equilibrium (surge, sway, yaw) against a steady
load. Each line stays within ``[t_min, t_max]``.

    minimise   sum_i (T_i - target)^2
    subject to A T + load = 0,   t_min <= T_i <= t_max

Line ``i`` acts at fairlead ``(x_i, y_i)`` and pulls the vessel along heading
``h_i`` (degrees, anticlockwise from +x). Its column of ``A`` is
``(cos h_i, sin h_i, x_i sin h_i - y_i cos h_i)``.

The yaw row is divided by a lever length ``L`` (the largest fairlead radius,
at least 1 m) so that all three rows are in kN before the rank is assessed.
Every answer is checked against the original equations: the force residual
(kN) and the yaw-moment residual (kN.m) each have their own tolerance.

The default solver is ``scipy.optimize`` (SLSQP). ``solver="gekko"`` runs the
same problem in GEKKO with ``remote=False``; GEKKO is an optional install and
is not a project dependency. If the requested solver fails or its answer does
not meet the equations, the tensions are recomputed: bounded least squares
finds the smallest attainable unbalance, then SLSQP finds the tensions nearest
the target that attain it. ``solver`` in the result names the solver whose
tensions are returned. A layout that cannot balance the load within the bounds
returns ``feasible=False`` with those tensions and their residuals.
"""

from __future__ import annotations

import math
import time
from collections.abc import Mapping, Sequence
from typing import Any

import numpy as np

from digitalmodel.marine_ops._checks import finite, finite_all, positive

COLUMNS = ("x", "y", "heading_deg")
_TOL = 1e-6  # relative equilibrium tolerance
_RANK_TOL = 1e-10  # relative singular-value cutoff on the scaled rows


def _matrix(lines: Mapping[str, Sequence[float]]) -> tuple[np.ndarray, float]:
    """Return the equilibrium matrix (kN, kN, kN.m rows) and lever length L (m)."""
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
    lever = max(1.0, float(np.max(np.hypot(x, y))))
    return np.vstack([np.cos(h), np.sin(h), x * np.sin(h) - y * np.cos(h)]), lever


def _independent_rows(a: np.ndarray, b: np.ndarray) -> np.ndarray:
    """Orthonormal basis of the row space of the scaled rows ``a`` (all kN).

    Only directions the layout cannot act on at all (e.g. sway for lines that
    all lie along x) fall below the cutoff; near-dependent but real
    constraints are kept, and every answer is still checked against ``a``.
    """
    u, s, _ = np.linalg.svd(a, full_matrices=False)
    return u[:, s > _RANK_TOL * max(float(s[0]), 1.0)]


def _scipy(a, b, target, t_min, t_max, start=None):
    from scipy.optimize import minimize

    n = a.shape[1]
    # SLSQP's ftol is absolute: scale the objective to order 1 so that 1e-12
    # stays above round-off (unscaled, ~1e4 kN^2 stops at "positive
    # directional derivative" on a correct vertex answer).
    w = 1.0 / (n * max(1.0, abs(target), t_max) ** 2)
    res = minimize(
        lambda t: w * float(np.sum((t - target) ** 2)),
        np.full(n, target) if start is None else np.asarray(start, dtype=float),
        jac=lambda t: 2.0 * w * (t - target),
        method="SLSQP",
        bounds=[(t_min, t_max)] * n,
        constraints=[{"type": "eq", "fun": lambda t: a @ t - b, "jac": lambda t: a}],
        options={"ftol": 1e-12, "maxiter": 500},
    )
    return res.x, bool(res.success)


def _gekko(a, b, target, t_min, t_max):
    from gekko import GEKKO

    m = GEKKO(remote=False)
    try:
        t = [m.Var(value=target, lb=t_min, ub=t_max) for _ in range(a.shape[1])]
        for row, rhs in zip(a, b):
            m.Equation(sum(float(c) * ti for c, ti in zip(row, t)) == float(rhs))
        m.Minimize(sum((ti - target) ** 2 for ti in t))
        m.solve(disp=False)
        return np.array([ti.value[0] for ti in t], dtype=float), True
    except Exception:  # GEKKO raises on solver failure  # noqa: BLE001
        return np.full(a.shape[1], target), False
    finally:
        m.cleanup()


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
    the steady (Fx kN, Fy kN, Mz kN.m) on the vessel. Returns:

    - ``tension``: kN per line;
    - ``residual``: unbalanced force, norm of (Fx, Fy) in kN;
    - ``moment_residual``: unbalanced yaw moment in kN.m;
    - ``feasible``: both residuals within tolerance (``1e-6`` times
      ``max(1, target, |Fx|, |Fy|)`` kN and ``max(1, target L, |Mz|)`` kN.m);
    - ``optimal``: the returned tensions are the nearest to ``target`` among
      those that attain the smallest unbalance (solver converged);
    - ``solver``: solver whose tensions are returned (``"scipy"``,
      ``"gekko"``, ``"lsq_linear"`` or ``"fixed"`` when ``t_min == t_max``);
    - ``seconds``: solve wall time.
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

    a_full, lever = _matrix(lines)
    n = a_full.shape[1]
    scale = np.array([1.0, 1.0, 1.0 / lever])
    a_s, b_s = a_full * scale[:, None], -load_v * scale  # all rows in kN
    force_tol = _TOL * max(1.0, abs(target), float(np.abs(load_v[:2]).max()))
    moment_tol = _TOL * max(1.0, abs(target) * lever, abs(float(load_v[2])))

    def unbalance(t: np.ndarray) -> tuple[float, float]:
        r = a_full @ t + load_v
        return float(np.hypot(r[0], r[1])), abs(float(r[2]))

    def balanced(t: np.ndarray) -> bool:
        f, m = unbalance(t)
        return f <= force_tol and m <= moment_tol

    start = time.perf_counter()
    if t_min == t_max:
        # Only one tension vector is allowed; evaluate it directly.
        tension, used, optimal = np.full(n, t_min), "fixed", True
    else:
        basis = _independent_rows(a_s, b_s)
        a_r, b_r = basis.T @ a_s, basis.T @ b_s
        tension, ok = (_scipy if solver == "scipy" else _gekko)(
            a_r, b_r, target, t_min, t_max
        )
        tension = np.clip(tension, t_min, t_max)
        used, optimal = solver, ok
        if not (ok and balanced(tension)):
            from scipy.optimize import lsq_linear

            # Smallest attainable unbalance, then the point nearest the target
            # that attains it (the attained a_s @ t is unique for least squares).
            t_ls = np.clip(
                lsq_linear(a_s, b_s, bounds=(t_min, t_max), tol=1e-12).x, t_min, t_max
            )
            r_ls = float(np.linalg.norm(a_s @ t_ls - b_s))
            t_nt, ok_nt = _scipy(
                a_r, basis.T @ (a_s @ t_ls), target, t_min, t_max, start=t_ls
            )
            t_nt = np.clip(t_nt, t_min, t_max)
            r_nt = float(np.linalg.norm(a_s @ t_nt - b_s))
            if ok_nt and r_nt <= r_ls + force_tol:
                tension, used, optimal = t_nt, "scipy", True
            else:
                tension, used, optimal = t_ls, "lsq_linear", False

    force_res, moment_res = unbalance(tension)
    return {
        "tension": [float(v) for v in tension],
        "residual": force_res,
        "moment_residual": moment_res,
        "feasible": bool(balanced(tension) and math.isfinite(force_res + moment_res)),
        "optimal": bool(optimal),
        "solver": used,
        "seconds": time.perf_counter() - start,
    }
