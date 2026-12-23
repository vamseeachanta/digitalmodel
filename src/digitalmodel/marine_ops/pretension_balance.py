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

The default solver is ``scipy.optimize`` (SLSQP, on variables scaled to order
one). ``solver="gekko"`` runs the same problem in GEKKO with ``remote=False``;
GEKKO is an optional install and is not a project dependency. Both see only
the independent rows: directions with a singular value at or below 1e-12 of
the largest are dropped (round-off is about 1e-16). Every answer is then
checked: it must meet the equations and the first-order (KKT) optimality
conditions. If the requested solver fails either check, the tensions are
recomputed exactly: bounded least squares (``lsq_linear``, BVLS) finds the
smallest attainable unbalance, then an active-set step finds the tensions
nearest the target that attain it. ``solver`` in the result names the method
whose tensions are returned. A layout that cannot balance the load within the
bounds returns ``feasible=False`` with those tensions and their residuals.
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
_RANK_TOL = 1e-12  # relative singular-value cutoff on the scaled rows
_NOISE = 64 * np.finfo(float).eps  # relative round-off floor per sqrt(line)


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


def _independent_rows(a: np.ndarray) -> tuple[np.ndarray, float, bool]:
    """Orthonormal basis of the row space of the scaled rows ``a`` (all kN).

    Directions with a singular value at or below ``_RANK_TOL`` times the
    largest are dropped. Trigonometric round-off is about 1e-16 relative, so
    only directions the layout cannot act on at all (e.g. sway for lines that
    all lie along x) are dropped as round-off; a moment arm that differs by
    2**-26 m on a 100 m lever (relative 3.7e-11) is kept. Returns the basis,
    the absolute cutoff (for the pseudo-inverses of the exact retry) and
    whether the drop was clean: ``False`` when a dropped singular value lies
    above the round-off floor ``_NOISE * sqrt(n)`` (relative), so a real but
    unresolvable equation was discarded and the answer is indeterminate.
    """
    u, s, _ = np.linalg.svd(a, full_matrices=False)
    s0 = max(float(s[0]), 1.0)
    cut = _RANK_TOL * s0
    floor = _NOISE * math.sqrt(a.shape[1]) * s0
    clean = not bool(np.any((s > floor) & (s <= cut)))
    return u[:, s > cut], cut, clean


def _pinv(a: np.ndarray, cut: float) -> np.ndarray:
    """Pseudo-inverse with an absolute singular-value cutoff ``cut``."""
    if a.size == 0:
        return np.zeros((a.shape[1], a.shape[0]))
    u, s, vt = np.linalg.svd(a, full_matrices=False)
    keep = s > cut
    return (vt[keep].T / s[keep]) @ u[:, keep].T


def _scipy(a, b, target, t_min, t_max, start=None):
    """SLSQP on scaled variables u = (T - target) / s, s = max(1, t_max - t_min).

    SLSQP's ftol is absolute and its stopping test uses the directional
    derivative, so both the objective and the variables are scaled to order
    one (unscaled, a 20000 kN range gave gradients of 2.5e-7 and a false
    stop at the start point). The caller still verifies the answer.
    """
    from scipy.optimize import minimize

    n = a.shape[1]
    s = max(1.0, t_max - t_min)
    lo, hi = (t_min - target) / s, (t_max - target) / s
    rhs = (b - a @ np.full(n, target)) / s
    u0 = np.zeros(n) if start is None else (np.asarray(start, dtype=float) - target) / s
    res = minimize(
        lambda u: float(u @ u) / n,
        np.clip(u0, lo, hi),
        jac=lambda u: 2.0 * u / n,
        method="SLSQP",
        bounds=[(lo, hi)] * n,
        constraints=[{"type": "eq", "fun": lambda u: a @ u - rhs, "jac": lambda u: a}],
        options={"ftol": 1e-14, "maxiter": 500},
    )
    return target + s * res.x, bool(res.success)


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


def _stationary(t, a, target, t_min, t_max, cut, tol) -> bool:
    """First-order (KKT) check of ``min |T - target|^2`` on ``a T = const``.

    The gradient ``T - target`` must equal ``a^T mu`` on the free lines, and
    the remaining bound multipliers must have the right sign: at least
    ``-tol`` at the lower bound and at most ``tol`` at the upper bound (kN).
    The problem is convex, so a point that passes and satisfies the equations
    is the minimum.
    """
    lo = t <= t_min + tol
    hi = t >= t_max - tol
    free = ~(lo | hi)
    g = t - target
    mu = _pinv(a[:, free].T, cut) @ g[free]
    nu = g - a.T @ mu
    return bool(
        np.all(np.abs(nu[free]) <= tol)
        and np.all(nu[lo & ~hi] >= -tol)
        and np.all(nu[hi & ~lo] <= tol)
    )


def _nearest(a, t0, target, t_min, t_max, cut, tol):
    """Tensions nearest ``target`` with ``a T = a t0`` and bounds (active set).

    Primal active-set method for this convex QP, started from the feasible
    point ``t0``. Lines at a bound are held there; each step moves the free
    lines toward the target inside the null space of their columns, up to the
    first bound reached. When no step is possible, the bound multiplier with
    the wrong sign is released. Returns ``(T, converged)``; ``converged``
    means the KKT conditions hold at ``T`` (so ``T`` is optimal).
    """
    n = t0.size
    t = np.clip(t0.astype(float), t_min, t_max)
    snap = 1e-12 * max(1.0, abs(target), t_max)
    lo, hi = t <= t_min + snap, t >= t_max - snap
    t[lo], t[hi] = t_min, t_max
    for _ in range(50 * (n + 3)):
        free = ~(lo | hi)
        af = a[:, free]
        d = target - t[free]
        p = d - _pinv(af, cut) @ (af @ d)
        if np.max(np.abs(p), initial=0.0) <= tol * 1e-3:
            g = t - target
            mu = _pinv(af.T, cut) @ g[free]
            nu = g - a.T @ mu
            bad = np.where(lo, -nu, 0.0) + np.where(hi, nu, 0.0)
            k = int(np.argmax(bad))
            if bad[k] <= tol * 1e-3:
                return t, True
            lo[k] = hi[k] = False
            continue
        idx = np.flatnonzero(free)
        with np.errstate(divide="ignore", invalid="ignore"):
            room = np.where(
                p < 0,
                (t_min - t[idx]) / p,
                np.where(p > 0, (t_max - t[idx]) / p, np.inf),
            )
        j = int(np.argmin(room))
        alpha = min(1.0, max(0.0, float(room[j])))
        t[idx] = t[idx] + alpha * p
        if alpha < 1.0:
            k = idx[j]
            if p[j] < 0:
                t[k], lo[k] = t_min, True
            else:
                t[k], hi[k] = t_max, True
    return t, False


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
      those that attain the smallest unbalance, verified by the KKT check;
    - ``solver``: method whose tensions are returned: ``"scipy"`` or
      ``"gekko"`` when the requested solver passed both checks,
      ``"active_set"`` for the exact retry, ``"lsq_linear"`` if the retry did
      not converge (then ``optimal`` is False), or ``"fixed"`` when
      ``t_min == t_max``;
    - ``rank``: number of independent equilibrium directions kept (0 when
      ``t_min == t_max``);
    - ``determinate``: False when an equilibrium direction above round-off
      but below the 1e-12 relative cutoff was dropped (e.g. two moment arms
      differing by 3e-10 m on a 100 m lever); ``optimal`` is then False;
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
    kkt_tol = _TOL * max(1.0, abs(target), t_max)  # kN, gradient and bounds

    def unbalance(t: np.ndarray) -> tuple[float, float]:
        r = a_full @ t + load_v
        return float(np.hypot(r[0], r[1])), abs(float(r[2]))

    def balanced(t: np.ndarray) -> bool:
        f, m = unbalance(t)
        return f <= force_tol and m <= moment_tol

    start = time.perf_counter()
    rank, determinate = 0, True
    if t_min == t_max:
        # Only one tension vector is allowed; evaluate it directly.
        tension, used, optimal = np.full(n, t_min), "fixed", True
    else:
        basis, cut, determinate = _independent_rows(a_s)
        rank = basis.shape[1]
        a_r, b_r = basis.T @ a_s, basis.T @ b_s
        tension, ok = (_scipy if solver == "scipy" else _gekko)(
            a_r, b_r, target, t_min, t_max
        )
        tension = np.clip(np.nan_to_num(tension, nan=target), t_min, t_max)
        used = solver
        optimal = bool(
            ok
            and balanced(tension)
            and _stationary(tension, a_s, target, t_min, t_max, cut, kkt_tol)
        )
        if not optimal:
            from scipy.optimize import lsq_linear

            # Retry. (1) Bounded least squares: the smallest attainable
            # unbalance; the attained a_s @ t is unique. (2) Active set: the
            # tensions nearest the target that attain it, verified by KKT.
            ls = lsq_linear(a_s, b_s, bounds=(t_min, t_max), method="bvls", tol=1e-12)
            t_ls = np.clip(ls.x, t_min, t_max)
            t_as, ok_as = _nearest(a_s, t_ls, target, t_min, t_max, cut, kkt_tol)
            if ok_as and float(np.linalg.norm(a_s @ (t_as - t_ls))) <= force_tol:
                tension, used, optimal = t_as, "active_set", bool(ls.success)
            else:
                tension, used, optimal = t_ls, "lsq_linear", False

        # A dropped equation above round-off may decide the split: the
        # tensions are not established, whatever the solver reported.
        optimal = optimal and determinate

    force_res, moment_res = unbalance(tension)
    return {
        "tension": [float(v) for v in tension],
        "residual": force_res,
        "moment_residual": moment_res,
        "feasible": bool(balanced(tension) and math.isfinite(force_res + moment_res)),
        "optimal": bool(optimal),
        "solver": used,
        "rank": rank,
        "determinate": determinate,
        "seconds": time.perf_counter() - start,
    }
