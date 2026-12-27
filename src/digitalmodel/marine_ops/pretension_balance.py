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
the largest are dropped. A dropped direction is accepted as round-off only
when an upper bound on the rank of the true matrix, proven from exact facts
about the supplied floats (exact entries for multiples of 90 degrees, exactly
parallel headings, shared lines of action, rational arithmetic), equals the
number of directions kept. Otherwise the dropped direction is real or
unresolved, the split is indeterminate and no certificate is given. Every
answer is then checked: it must meet the equations and the first-order (KKT)
optimality conditions. If the requested solver fails either check, the tensions are
recomputed exactly: bounded least squares (``lsq_linear``, BVLS) finds the
smallest attainable unbalance, then an active-set step finds the tensions
nearest the target that attain it. ``solver`` in the result names the method
whose tensions are returned. A layout that cannot balance the load within the
bounds returns ``feasible=False`` with those tensions and their residuals.
"""

from __future__ import annotations

import math
import numbers
import time
from collections.abc import Mapping, Sequence
from fractions import Fraction
from typing import Any

import numpy as np

from digitalmodel.marine_ops._checks import finite, finite_all, positive

COLUMNS = ("x", "y", "heading_deg")
_TOL = 1e-6  # relative equilibrium tolerance
_RANK_TOL = 1e-12  # relative singular-value cutoff on the scaled rows
_QUADRANT_COS = np.array([1.0, 0.0, -1.0, 0.0])
_QUADRANT_SIN = np.array([0.0, 1.0, 0.0, -1.0])


def _headings(raw: Any) -> np.ndarray:
    """Headings (deg) reduced modulo 360 in their own exact type, as floats.

    Casting first would round a large integer heading: at 360 * 2**47 the
    float spacing is 8 deg, so 2**47 * 360 + 1 and - 2 both became one float
    and two distinct directions were certified parallel. Integers (NumPy or
    Python, including Fraction) are reduced exactly with ``%``; floats of any
    width with ``fmod`` (exact) before the cast. The result is in
    (-360, 360) and equals the supplied heading modulo 360 up to one float
    rounding of a value below 360.
    """
    if isinstance(raw, np.ndarray) and raw.dtype.kind in "iu":
        if raw.dtype.itemsize == 1:
            raw = raw.astype(np.int16)
        return np.mod(raw, 360).astype(float).ravel()
    if isinstance(raw, np.ndarray) and raw.dtype.kind == "f":
        return np.fmod(raw, raw.dtype.type(360)).astype(float).ravel()
    values = np.asarray(raw, dtype=object).ravel()
    return np.array(
        [
            float((int(v) if isinstance(v, np.integer) else v) % 360)
            if isinstance(v, numbers.Rational)
            else float(np.asarray(v, dtype=float))
            for v in values
        ],
        dtype=float,
    )


def _matrix(
    lines: Mapping[str, Sequence[float]],
) -> tuple[np.ndarray, float, tuple[np.ndarray, ...]]:
    """Return the equilibrium matrix (kN, kN, kN.m rows), L (m) and geometry.

    The geometry is ``(exact, x, y, deg)``: the mask of exact columns, the
    fairleads and the reduced headings, for ``_RankBound``.

    Headings are reduced with ``fmod(h, 360)`` (exact). Multiples of 90 deg
    get exact cosines and sines; their moment ``x s - y c`` is then one exact
    product, so the whole column is exact (``True`` in the mask).
    """
    for key in COLUMNS:
        if key not in lines:
            raise ValueError(f"lines is missing column '{key}'")
        if any(isinstance(v, (bool, np.bool_)) for v in np.asarray(lines[key], dtype=object).flat):
            raise ValueError(f"{key} must not contain booleans")
    cols = [np.asarray(lines[key], dtype=float).ravel() for key in COLUMNS[:2]]
    cols.append(_headings(lines["heading_deg"]))
    n = cols[0].size
    if n == 0 or any(c.size != n for c in cols):
        raise ValueError("lines columns must be non-empty and the same length")
    for key, col in zip(COLUMNS, cols):
        finite_all(key, col)
    x, y = cols[0], cols[1]
    deg = np.fmod(cols[2], 360.0)  # exact
    rad = np.radians(deg)
    # fmod is exact, so this tests the supplied heading itself. A quotient
    # test (deg / 90 == floor) fails for subnormal headings: 2**-1070 / 90
    # underflows to zero and a nonzero angle would be taken as 0 deg.
    exact = np.fmod(deg, 90.0) == 0.0
    quarter = np.where(exact, deg, 0.0) / 90.0  # an exact integer in (-4, 4)
    k = np.mod(quarter.astype(int), 4)
    c = np.where(exact, _QUADRANT_COS[k], np.cos(rad))
    s = np.where(exact, _QUADRANT_SIN[k], np.sin(rad))
    moment = x * s - y * c  # exact when one of c, s is 0 and the other +-1
    lever = max(1.0, float(np.max(np.hypot(x, y))))
    return np.vstack([c, s, moment]), lever, (exact, x, y, deg)


def _rank(vectors: list[list[Fraction]]) -> int:
    """Exact rank of rational vectors (Gaussian elimination)."""
    rows = [list(v) for v in vectors]
    rank = 0
    for j in range(len(rows[0]) if rows else 0):
        piv = next((i for i in range(rank, len(rows)) if rows[i][j] != 0), None)
        if piv is None:
            continue
        rows[rank], rows[piv] = rows[piv], rows[rank]
        for i in range(rank + 1, len(rows)):
            f = rows[i][j] / rows[rank][j]
            if f:
                rows[i] = [a - f * b for a, b in zip(rows[i], rows[rank])]
        rank += 1
    return rank


def _cross_zero(u: Fraction, v: Fraction, cls: Fraction) -> bool:
    """True only if ``u sin h - v cos h`` is exactly zero for heading class ``cls``.

    ``cls`` is the heading modulo 180 deg. At 0 and 90 the sine and cosine
    are 0 and +-1; at 45 they are equal and at 135 opposite. Any other
    heading proves zero only for ``u = v = 0``.
    """
    if cls == 0:
        return v == 0
    if cls == 90:
        return u == 0
    if cls == 45:
        return u == v
    if cls == 135:
        return u == -v
    return u == 0 and v == 0


class _RankBound:
    """Proven upper bound on the rank of the true equilibrium matrix.

    The float SVD drops directions below the cutoff. A dropped direction is
    round-off only if the true matrix has no more independent directions
    than were kept; a lower bound on the true rank cannot show that, since
    any matrix near a deficient one is also near a full-rank one. So the
    check needs an upper bound, and it uses only exact facts about the
    supplied floats (rational arithmetic, no trigonometric error estimate):

    - columns whose headings are multiples of 90 deg are exact, so a set of
      such columns has its exact rational rank;
    - headings that differ by a multiple of 180 deg (exactly) are parallel:
      the force rows have rank at most the number of such classes (and 2);
    - two lines that are parallel and whose fairlead offset lies along the
      line (proved exactly: see ``_cross_zero``) share one line of action,
      so their true columns are equal up to sign;
    - the yaw row adds no direction when every line of action provably
      passes through one point ``P`` (the origin or a fairlead): then
      ``x s - y c = P_x s - P_y c`` on every line, so the yaw row is
      ``P_x`` times the sway row minus ``P_y`` times the surge row (a turret
      with all fairleads at one point; the origin gives a zero yaw row).

    The bound is the smallest of: the exact rank (all columns exact), the
    number of lines of action, the force bound plus the yaw bound, and 3.
    """

    def __init__(self, a: np.ndarray, geometry: tuple[np.ndarray, ...]) -> None:
        exact, lines_x, lines_y, deg = geometry
        self._cols = [[Fraction(float(v)) for v in col] for col in a.T]
        self._exact = np.asarray(exact, dtype=bool)
        self._x = [Fraction(float(v)) for v in lines_x]
        self._y = [Fraction(float(v)) for v in lines_y]
        self._cls = [Fraction(float(v)) % 180 for v in deg]
        self._cache: dict[bytes, int] = {}

    def upper(self, mask: np.ndarray) -> int:
        """Proven upper bound on the true rank of the columns in ``mask``."""
        mask = np.asarray(mask, dtype=bool)
        key = mask.tobytes()
        if key not in self._cache:
            self._cache[key] = self._upper([int(i) for i in np.flatnonzero(mask)])
        return self._cache[key]

    def _upper(self, idx: list[int]) -> int:
        if not idx:
            return 0
        if all(self._exact[j] for j in idx):
            return _rank([self._cols[j] for j in idx])
        reps: list[int] = []  # one line per line of action
        for j in idx:
            if not any(
                self._cls[j] == self._cls[r]
                and _cross_zero(
                    self._x[j] - self._x[r], self._y[j] - self._y[r], self._cls[j]
                )
                for r in reps
            ):
                reps.append(j)
        classes = len({self._cls[j] for j in idx})
        points = [(Fraction(0), Fraction(0))] + [(self._x[r], self._y[r]) for r in reps]
        yaw = not any(
            all(
                _cross_zero(self._x[r] - px, self._y[r] - py, self._cls[r])
                for r in reps
            )
            for px, py in points
        )
        return min(3, len(reps), min(2, classes) + int(yaw))

    def lost(self, mask: np.ndarray, kept: int) -> bool:
        """True unless the columns in ``mask`` provably have only ``kept`` directions.

        ``True`` covers both a real equation that was dropped and one whose
        independence cannot be resolved from the supplied floats; either way
        the dropped direction may decide the split.
        """
        return self.upper(mask) > kept


def _independent_rows(
    a: np.ndarray, exact: _RankBound
) -> tuple[np.ndarray, float, bool]:
    """Orthonormal basis of the row space of the scaled rows ``a`` (all kN).

    Directions with a singular value at or below ``_RANK_TOL`` times the
    largest are dropped; a moment arm that differs by 2**-26 m on a 100 m
    lever (relative 3.7e-11) is kept. Returns the basis, the absolute cutoff
    (for the pseudo-inverses of the exact retry) and whether the drop was
    clean: ``False`` unless ``exact`` proves that the true matrix has no
    more directions than were kept; a dropped direction that is real, or
    whose independence is unresolved, makes the answer indeterminate.
    """
    u, s, _ = np.linalg.svd(a, full_matrices=False)
    s0 = max(float(s[0]), 1.0)
    cut = _RANK_TOL * s0
    kept = int(np.sum(s > cut))
    clean = not exact.lost(np.ones(a.shape[1], dtype=bool), kept)
    return u[:, s > cut], cut, clean


class _Kept:
    """One SVD of ``a`` and its retained directions (singular value > ``cut``).

    The count, the null-space projection and the transposed multiplier solve
    all use this single decomposition and mask. Separate SVD calls (with and
    without vectors) can round a singular value at the cutoff to opposite
    sides, so the count could keep a direction that the projection drops.
    """

    def __init__(self, a: np.ndarray, cut: float) -> None:
        if a.size == 0:
            self.u = np.zeros((a.shape[0], 0))
            self.s = np.zeros(0)
            self.vt = np.zeros((0, a.shape[1]))
        else:
            u, s, vt = np.linalg.svd(a, full_matrices=False)
            keep = s > cut
            self.u, self.s, self.vt = u[:, keep], s[keep], vt[keep]
        self.count = int(self.s.size)

    def project(self, d: np.ndarray) -> np.ndarray:
        """``d`` minus its component in the retained row space of ``a``."""
        return d - self.vt.T @ (self.vt @ d)

    def multipliers(self, g: np.ndarray) -> np.ndarray:
        """Least-squares ``mu`` with ``a^T mu = g`` on the retained directions."""
        return self.u @ ((self.vt @ g) / self.s)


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
    is the minimum. Unless ``exact`` proves that the cutoff dropped only
    round-off from the free columns, the multipliers cannot be established
    and the check fails.
    """
    lo = t <= t_min + tol
    hi = t >= t_max - tol
    free = ~(lo | hi)
    kept = _Kept(a[:, free], cut)
    if exact.lost(free, kept.count):
        return False
    g = t - target
    mu = kept.multipliers(g[free])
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
    means the KKT conditions hold at ``T`` (so ``T`` is optimal). Unless
    ``exact`` proves that the cutoff drops only round-off from the free
    columns, a step could change an equation that decides the split, so the
    method stops unconverged and the caller keeps the attained balance.
    """
    n = t0.size
    t = np.clip(t0.astype(float), t_min, t_max)
    snap = 1e-12 * max(1.0, abs(target), t_max)
    lo, hi = t <= t_min + snap, t >= t_max - snap
    t[lo], t[hi] = t_min, t_max
    for _ in range(50 * (n + 3)):
        free = ~(lo | hi)
        kept = _Kept(a[:, free], cut)
        if exact.lost(free, kept.count):
            return t, False
        p = kept.project(target - t[free])
        if np.max(np.abs(p), initial=0.0) <= tol * 1e-3:
            g = t - target
            mu = kept.multipliers(g[free])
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
    - ``determinate``: False when a direction below the 1e-12 relative
      cutoff was dropped and is not proven to be round-off (e.g. two moment
      arms differing by 3e-10 m on a 100 m lever, or a 2**-42 m arm on a
      60 deg line); ``optimal`` is then False;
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

    a_full, lever, geometry = _matrix(lines)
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
        exact = _RankBound(a_full, geometry)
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
