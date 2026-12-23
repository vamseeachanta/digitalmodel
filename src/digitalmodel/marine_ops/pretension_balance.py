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
the largest are dropped. A dropped direction is round-off only if it lies
within a proven bound on the matrix error (headings that are multiples of
90 degrees give exact entries, so their bound is zero); the singular values
are counted exactly in rational arithmetic, and a real direction that was
dropped makes the split indeterminate. Every answer is then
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
from fractions import Fraction
from typing import Any

import numpy as np

from digitalmodel.marine_ops._checks import finite, finite_all, positive

COLUMNS = ("x", "y", "heading_deg")
_TOL = 1e-6  # relative equilibrium tolerance
_RANK_TOL = 1e-12  # relative singular-value cutoff on the scaled rows
_EPS = float(np.finfo(float).eps)
_QUADRANT_COS = np.array([1.0, 0.0, -1.0, 0.0])
_QUADRANT_SIN = np.array([0.0, 1.0, 0.0, -1.0])


def _matrix(
    lines: Mapping[str, Sequence[float]],
) -> tuple[np.ndarray, np.ndarray, float]:
    """Return the equilibrium matrix (kN, kN, kN.m rows), its error bound and L (m).

    Headings are reduced with ``fmod(h, 360)`` (exact). Multiples of 90 deg
    get exact cosines and sines, so their columns are exact and their error
    bound is zero. Otherwise each trigonometric value is within
    ``4 eps (1 + |rad|)`` of the true one (radian conversion and a few-ulp
    library sine), and the moment ``x s - y c`` adds the propagated error
    plus ``3 eps (|x s| + |y c|)`` for its two products and subtraction.
    """
    for key in COLUMNS:
        if key not in lines:
            raise ValueError(f"lines is missing column '{key}'")
    cols = [np.asarray(lines[key], dtype=float).ravel() for key in COLUMNS]
    n = cols[0].size
    if n == 0 or any(c.size != n for c in cols):
        raise ValueError("lines columns must be non-empty and the same length")
    for key, col in zip(COLUMNS, cols):
        finite_all(key, col)
    x, y = cols[0], cols[1]
    deg = np.fmod(cols[2], 360.0)  # exact
    rad = np.radians(deg)
    quarter = deg / 90.0  # exact for multiples of 90 in (-360, 360)
    exact = quarter == np.floor(quarter)
    k = np.mod(np.where(exact, quarter, 0.0).astype(int), 4)
    c = np.where(exact, _QUADRANT_COS[k], np.cos(rad))
    s = np.where(exact, _QUADRANT_SIN[k], np.sin(rad))
    moment = x * s - y * c  # exact when one of c, s is 0 and the other +-1
    e_trig = np.where(exact, 0.0, 4.0 * _EPS * (1.0 + np.abs(rad)))
    e_moment = np.where(
        exact,
        0.0,
        (np.abs(x) + np.abs(y)) * e_trig + 3.0 * _EPS * (np.abs(x * s) + np.abs(y * c)),
    )
    lever = max(1.0, float(np.max(np.hypot(x, y))))
    return np.vstack([c, s, moment]), np.vstack([e_trig, e_trig, e_moment]), lever


class _ExactRank:
    """Counts singular values of the scaled matrix above its round-off bound.

    The float matrix ``A`` (rows scaled exactly by ``(1, 1, 1/L)``) differs
    from the true one by at most ``E`` entrywise, so by Weyl's inequality a
    direction that is structurally zero has a singular value of at most
    ``|E|_F``. The count of singular values above ``|E|_F`` is made exactly:
    the Gram matrix ``G = A A^T`` (3 x 3) is formed in rational arithmetic,
    and the positive eigenvalues of ``G - |E|_F^2 I`` are counted by
    Descartes' rule on its characteristic polynomial (exact, as all its roots
    are real). That count is a lower bound on the true rank: when it exceeds
    the rank kept after the cutoff, a real equation was dropped.
    """

    def __init__(self, a: np.ndarray, err: np.ndarray, lever: float) -> None:
        inv = 1 / Fraction(lever)
        self._cols = [
            (Fraction(float(c)), Fraction(float(s)), Fraction(float(m)) * inv)
            for c, s, m in a.T
        ]
        scaled = err * np.array([1.0, 1.0, 1.0 / lever])[:, None]
        self._err2 = np.sum(scaled**2, axis=0)
        self._cache: dict[bytes, int] = {}

    def count(self, mask: np.ndarray) -> int:
        """Singular values of the columns in ``mask`` above their error bound."""
        key = np.asarray(mask, dtype=bool).tobytes()
        if key not in self._cache:
            idx = np.flatnonzero(mask)
            noise = math.sqrt(float(np.sum(self._err2[idx]))) * (1.0 + 1e-6)
            tau = Fraction(noise) ** 2
            cols = [self._cols[i] for i in idx]
            g = [
                [sum((col[i] * col[j] for col in cols), Fraction(0)) for j in range(3)]
                for i in range(3)
            ]
            for i in range(3):
                g[i][i] -= tau
            c1 = g[0][0] + g[1][1] + g[2][2]
            c2 = (
                g[0][0] * g[1][1]
                - g[0][1] * g[1][0]
                + g[0][0] * g[2][2]
                - g[0][2] * g[2][0]
                + g[1][1] * g[2][2]
                - g[1][2] * g[2][1]
            )
            c3 = (
                g[0][0] * (g[1][1] * g[2][2] - g[1][2] * g[2][1])
                - g[0][1] * (g[1][0] * g[2][2] - g[1][2] * g[2][0])
                + g[0][2] * (g[1][0] * g[2][1] - g[1][1] * g[2][0])
            )
            signs = [v > 0 for v in (Fraction(1), -c1, c2, -c3) if v != 0]
            self._cache[key] = sum(a != b for a, b in zip(signs, signs[1:]))
        return self._cache[key]

    def lost(self, mask: np.ndarray, kept: int) -> bool:
        """True when the columns in ``mask`` have more real directions than ``kept``."""
        return kept < 3 and self.count(mask) > kept


def _independent_rows(
    a: np.ndarray, exact: _ExactRank
) -> tuple[np.ndarray, float, bool]:
    """Orthonormal basis of the row space of the scaled rows ``a`` (all kN).

    Directions with a singular value at or below ``_RANK_TOL`` times the
    largest are dropped; a moment arm that differs by 2**-26 m on a 100 m
    lever (relative 3.7e-11) is kept. Returns the basis, the absolute cutoff
    (for the pseudo-inverses of the exact retry) and whether the drop was
    clean: ``False`` when ``exact`` proves that a dropped direction is above
    round-off, so a real but unresolvable equation was discarded and the
    answer is indeterminate.
    """
    u, s, _ = np.linalg.svd(a, full_matrices=False)
    s0 = max(float(s[0]), 1.0)
    cut = _RANK_TOL * s0
    kept = int(np.sum(s > cut))
    clean = not exact.lost(np.ones(a.shape[1], dtype=bool), kept)
    return u[:, s > cut], cut, clean


def _kept(a: np.ndarray, cut: float) -> int:
    """Number of singular values of ``a`` above the absolute cutoff ``cut``."""
    if a.size == 0:
        return 0
    return int(np.sum(np.linalg.svd(a, compute_uv=False) > cut))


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


def _stationary(t, a, target, t_min, t_max, cut, tol, exact) -> bool:
    """First-order (KKT) check of ``min |T - target|^2`` on ``a T = const``.

    The gradient ``T - target`` must equal ``a^T mu`` on the free lines, and
    the remaining bound multipliers must have the right sign: at least
    ``-tol`` at the lower bound and at most ``tol`` at the upper bound (kN).
    The problem is convex, so a point that passes and satisfies the equations
    is the minimum. If the cutoff drops a real direction of the free columns
    (``exact``), the multipliers cannot be established and the check fails.
    """
    lo = t <= t_min + tol
    hi = t >= t_max - tol
    free = ~(lo | hi)
    if exact.lost(free, _kept(a[:, free], cut)):
        return False
    g = t - target
    mu = _pinv(a[:, free].T, cut) @ g[free]
    nu = g - a.T @ mu
    return bool(
        np.all(np.abs(nu[free]) <= tol)
        and np.all(nu[lo & ~hi] >= -tol)
        and np.all(nu[hi & ~lo] <= tol)
    )


def _nearest(a, t0, target, t_min, t_max, cut, tol, exact):
    """Tensions nearest ``target`` with ``a T = a t0`` and bounds (active set).

    Primal active-set method for this convex QP, started from the feasible
    point ``t0``. Lines at a bound are held there; each step moves the free
    lines toward the target inside the null space of their columns, up to the
    first bound reached. When no step is possible, the bound multiplier with
    the wrong sign is released. Returns ``(T, converged)``; ``converged``
    means the KKT conditions hold at ``T`` (so ``T`` is optimal). If the
    cutoff would drop a real direction of the free columns (``exact``), a
    step could change an equation that decides the split, so the method
    stops unconverged and the caller keeps the attained balance.
    """
    n = t0.size
    t = np.clip(t0.astype(float), t_min, t_max)
    snap = 1e-12 * max(1.0, abs(target), t_max)
    lo, hi = t <= t_min + snap, t >= t_max - snap
    t[lo], t[hi] = t_min, t_max
    for _ in range(50 * (n + 3)):
        free = ~(lo | hi)
        af = a[:, free]
        if exact.lost(free, _kept(af, cut)):
            return t, False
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
    - ``determinate``: False when an equilibrium direction proven above
      round-off but below the 1e-12 relative cutoff was dropped (e.g. two
      moment arms differing by 3e-10 m, or by 2**-46 m with exact headings,
      on a 100 m lever); ``optimal`` is then False;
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

    a_full, err, lever = _matrix(lines)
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
        exact = _ExactRank(a_full, err, lever)
        basis, cut, determinate = _independent_rows(a_s, exact)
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
            and _stationary(tension, a_s, target, t_min, t_max, cut, kkt_tol, exact)
        )
        if not optimal:
            from scipy.optimize import lsq_linear

            # Retry. (1) Bounded least squares: the smallest attainable
            # unbalance; the attained a_s @ t is unique. (2) Active set: the
            # tensions nearest the target that attain it, verified by KKT.
            ls = lsq_linear(a_s, b_s, bounds=(t_min, t_max), method="bvls", tol=1e-12)
            t_ls = np.clip(ls.x, t_min, t_max)
            t_as, ok_as = _nearest(a_s, t_ls, target, t_min, t_max, cut, kkt_tol, exact)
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
