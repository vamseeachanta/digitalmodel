"""Quadratic thrust allocation for one steady demand (#3929, QP slice).

Finds thruster forces (Fx_i, Fy_i) that deliver a body-frame demand
(Fx kN, Fy kN, Mz kN m) at least cost

    J = sum_i w_i (Fx_i^2 + Fy_i^2)

subject to the force and moment balance and the thrust limits of
``dp_capability``: an azimuth disc as its inscribed ``n_sides`` polygon,
forbidden azimuth sectors by sector splitting (one program per allowed wedge
combination, cheapest kept), and fixed or tunnel thrusters along their line.
Squared thrust is a common quadratic stand-in for power; propeller power
varies about as thrust to the power 3/2, which is not modelled. A power
limit and thruster interaction are not modelled in this slice.

Rate limits (optional): with ``previous_kN`` and ``max_change_kN`` each
thrust vector stays within ``max_change_kN`` of its previous value, the most
it may move in one allocation step (rate limit times time step, supplied by
the caller). For an azimuth the change vector lies in the inscribed
``n_sides`` polygon of that radius, as the thrust limit does; for a fixed
thruster the change along its line lies within +/- ``max_change_kN``. This
bounds the change of the thrust vector only; separate limits on azimuth
turning rate and on thrust magnitude rate are not modelled.

Each combination is first checked for feasibility with the linear program of
``dp_capability`` (rate rows added). The quadratic program is then solved
exactly (#6954 after-merge read): the weights are divided by the largest and
the forces by the largest thrust limit, the balance rows are reduced to their
independent part (an SVD; a dependent row, such as the perpendicular row of a
fixed thruster or a balance row a single thruster cannot vary, is dropped),
and the rest is a least-distance program solved by non-negative least squares
(Lawson and Hanson, Solving Least Squares Problems, 1974, ch. 23). That
method does not need the active limits to be independent of the balance rows
(thrust forced along a sector edge) and works with fewer free variables than
balance rows. The result is checked for optimality (KKT complementarity) and
against the balance and the limits in the caller's units. A demand the linear
program accepts within its tolerance but that is just outside a limit is
solved with the limits widened in steps up to half of ``_LIMIT_RTOL``. When
NNLS or the KKT check stops short at one widening (a thruster held by
``max_change_kN`` = 0 puts every polygon row on one point), the next widening
is tried; the failure is raised only when every widening stops. Weights are
accepted up to a ratio of 1e12, largest to smallest: past a ratio of about
1e24 the rank test drops an independent balance row.
"""

from __future__ import annotations

import math
from collections.abc import Mapping, Sequence
from dataclasses import dataclass
from itertools import product

import numpy as np
from scipy.optimize import linprog

from digitalmodel.common import validate
from digitalmodel.marine_ops.dp_capability import (
    _MAX_COMBINATIONS,
    Thruster,
    _check_balance,
    _program,
    _solve,
)

__all__ = ["Allocation", "allocate_thrust"]

# Limit violation allowed, relative to the largest thrust limit.
_LIMIT_RTOL = 1e-6
# Singular values of the balance rows below this fraction of the largest are
# treated as zero (dependent rows).
_RANK_RTOL = 1e-10
# KKT complementarity allowed in the normalised program.
_KKT_TOL = 1e-8
# Limit widenings tried in turn, relative to the largest thrust limit.
_WIDEN = (0.0, 1e-12, 1e-10, 1e-8, 0.5 * _LIMIT_RTOL)
# Largest ratio of the largest to the smallest weight accepted. The scaled
# balance rows lose about sqrt(ratio) times the rounding unit: on the two-thruster
# check (weights 1 and 1/ratio, surge 120 kN) the thrust error is 2e-9 kN at
# 1e12, 1.2e-6 kN at 1e16, and the rank test drops a row from 1e24 on (#7090 read).
_MAX_WEIGHT_RATIO = 1e12


class _NotConverged(RuntimeError):
    """NNLS or its KKT check stopped short; the next limit widening is tried."""


def _nnls(e: np.ndarray, f: np.ndarray) -> np.ndarray:
    """Minimise ||e u - f|| over u >= 0 (Lawson and Hanson, 1974, ch. 23, algorithm NNLS).

    Written out because ``scipy.optimize.nnls`` in SciPy 1.15.3 stopped with
    an active variable whose gradient was -0.013 on a four-thruster case
    (#6954 after-merge read). The problems here are small: e has at most
    2 n + 1 rows.
    """
    m = e.shape[1]
    u = np.zeros(m)
    passive = np.zeros(m, dtype=bool)
    tol = 1e-12 * max(1.0, float(np.max(np.abs(e), initial=0.0)))
    # A column whose own coefficient comes out <= 0 when it enters (rounding in
    # a degenerate problem) is set aside until u moves, so the loop cannot cycle.
    aside = np.zeros(m, dtype=bool)
    for _ in range(3 * m + 10):
        grad = e.T @ (f - e @ u)
        grad[passive | aside] = -np.inf
        j = int(np.argmax(grad))
        if grad[j] <= tol:
            return u
        passive[j] = True
        first = True
        while True:
            s = np.zeros(m)
            s[passive] = np.linalg.lstsq(e[:, passive], f, rcond=None)[0]
            if first and s[j] <= 0.0:
                passive[j] = False
                aside[j] = True
                s = u
                break
            first = False
            aside[:] = False
            if np.all(s[passive] > 0.0):
                break
            neg = passive & (s <= 0.0)
            alpha = float(np.min(u[neg] / (u[neg] - s[neg])))
            u = u + alpha * (s - u)
            passive &= u > tol * 1e-3
            u[~passive] = 0.0
            if not passive.any():
                s = np.zeros(m)
                break
        u = s
    raise _NotConverged("thrust allocation did not converge: NNLS iteration limit")


def _least_distance(g: np.ndarray, h: np.ndarray,
                    bound: float) -> tuple[np.ndarray, np.ndarray] | None:
    """Minimise ||y|| subject to g @ y >= h; return (y, multipliers), or None.

    Lawson and Hanson (1974), ch. 23: with E = [g^T; h^T] and f = (0, ..., 0, 1),
    the non-negative least squares solution u of E u ~ f gives the residual
    r = E u - f, and y = -r[:-1] / r[-1]; r = 0 means no y exists. None is
    also returned when ||y||^2 exceeds ``bound``, the most a feasible point
    can have: a problem infeasible by rounding leaves a small nonzero r.
    """
    k = g.shape[1]
    e = np.vstack([g.T, h[None, :]])
    f = np.zeros(k + 1)
    f[-1] = 1.0
    u = _nnls(e, f)
    r = e @ u - f
    # ||y||^2 = (1 + r[-1]) / -r[-1]
    if -r[-1] * (1.0 + bound) <= 1.0:
        return None
    return -r[:-1] / r[-1], u / -r[-1]


def _quadratic(cost_w: np.ndarray, a_eq: np.ndarray, b_eq: np.ndarray, a_ub: np.ndarray,
               b_ub: np.ndarray) -> np.ndarray | None:
    """Minimise sum(cost_w z^2) with a_eq z = b_eq, a_ub z <= b_ub; None when infeasible.

    The inputs are normalised (largest weight 1, forces in units of the
    largest limit). With v = sqrt(cost_w) z the cost is ||v||^2; the balance
    gives v = v0 + N y, v0 its least-norm solution and N an orthonormal basis
    of its null space, so the cost is ||v0||^2 + ||y||^2 and the limits are a
    least-distance program in y.
    """
    root = np.sqrt(cost_w)
    e = a_eq / root
    norm = np.linalg.norm(e, axis=1)
    keep = norm > 0.0
    e, rhs = e[keep] / norm[keep, None], b_eq[keep] / norm[keep]
    _, sv, vt = np.linalg.svd(e)
    rank = int(np.sum(sv > _RANK_RTOL * sv[0])) if sv.size else 0
    v0 = np.linalg.lstsq(e, rhs, rcond=_RANK_RTOL)[0]
    null = vt[rank:].T
    a = a_ub / root
    rows = np.linalg.norm(a, axis=1)
    rows[rows == 0.0] = 1.0
    g = -(a @ null) / rows[:, None]
    h = -(b_ub - a @ v0) / rows
    # |z| <= 1 per thruster and cost_w <= 1, so a feasible point has
    # ||v||^2 <= number of thrusters, and ||y||^2 <= ||v||^2.
    solved = _least_distance(g, h, 1.01 * cost_w.size / 2)
    if solved is None:
        return None
    y, lam = solved
    slack = g @ y - h
    if np.min(slack, initial=0.0) < -_KKT_TOL:
        return None
    # KKT: y = g^T lam holds by construction and lam >= 0; check complementarity,
    # so a stopped NNLS is never returned as the minimum.
    if float(lam @ np.abs(slack)) > _KKT_TOL * (1.0 + float(y @ y)):
        raise _NotConverged("thrust allocation did not converge: KKT conditions not met")
    return (v0 + null @ y) / root


@dataclass(frozen=True)
class Allocation:
    """Cheapest allocation; ``thrust_kN`` is empty and ``cost`` inf when infeasible."""

    feasible: bool
    thrust_kN: dict[str, tuple[float, float]]
    cost: float


def _rate_rows(thrusters: Sequence[Thruster], previous_kN: object, max_change_kN: object,
               n_sides: int) -> tuple[np.ndarray, np.ndarray]:
    """Rows a @ (fx_1, fy_1, ...) <= b bounding each thrust change; empty without limits."""
    n = len(thrusters)
    if previous_kN is None and max_change_kN is None:
        return np.zeros((0, 2 * n)), np.zeros(0)
    if previous_kN is None or max_change_kN is None:
        name = "previous_kN" if previous_kN is None else "max_change_kN"
        raise ValueError(f"{name} is required with the other rate-limit input")
    if not isinstance(previous_kN, Mapping):
        raise TypeError(f"previous_kN must map thruster names to (Fx, Fy), got {previous_kN!r}")
    names = [t.name for t in thrusters]
    if set(previous_kN) != set(names):
        raise ValueError(f"previous_kN must name every thruster and no other, got "
                         f"{sorted(map(str, previous_kN))}")
    change = validate.non_negative_values("max_change_kN", max_change_kN)
    if change.shape != (n,):
        raise ValueError(f"max_change_kN must hold one value per thruster, got shape {change.shape}")
    apothem = math.cos(math.pi / n_sides)
    normals = [(k + 0.5) * 2.0 * math.pi / n_sides for k in range(n_sides)]
    rows: list[np.ndarray] = []
    rhs: list[float] = []
    for i, t in enumerate(thrusters):
        label = f"previous_kN[{t.name!r}]"
        prev = validate.finite_values(label, previous_kN[t.name])
        if prev.shape != (2,):
            raise ValueError(f"{label} must hold (Fx, Fy), got shape {prev.shape}")
        if t.azimuth:
            directions = [(math.cos(phi), math.sin(phi)) for phi in normals]
            limit = change[i] * apothem
        else:
            d = math.radians(t.direction_deg)
            c, s = math.cos(d), math.sin(d)
            if abs(-s * prev[0] + c * prev[1]) > _LIMIT_RTOL * t.max_thrust_kN:
                raise ValueError(f"{label} must lie along direction_deg of the fixed thruster")
            directions = [(c, s), (-c, -s)]
            limit = change[i]
        for u, v in directions:  # (u, v) . (f - prev) <= limit
            row = np.zeros(2 * n)
            row[2 * i], row[2 * i + 1] = u, v
            rows.append(row)
            rhs.append(limit + u * prev[0] + v * prev[1])
    return np.array(rows), np.array(rhs)


def allocate_thrust(
    thrusters: Sequence[Thruster],
    demand: object,
    *,
    weights: object = None,
    n_sides: int = 72,
    previous_kN: Mapping[str, object] | None = None,
    max_change_kN: object = None,
) -> Allocation:
    """Least-cost thrust that delivers ``demand`` = (Fx kN, Fy kN, Mz kN m).

    ``demand`` is the load the thrusters must give (the negative of the
    environment load): three finite reals. ``weights`` holds one finite
    positive cost weight per thruster, in thruster order (default 1 each),
    the largest at most 1e12 times the smallest.
    ``n_sides`` is an integer, a multiple of 4 and at least 8.
    ``previous_kN`` and ``max_change_kN`` are given together or not at all:
    ``previous_kN`` maps every thruster name, and no other, to two finite
    reals (Fx, Fy), on the thrust line for a fixed thruster;
    ``max_change_kN`` holds one finite value >= 0 per thruster, in thruster
    order (0 holds that thruster at its previous thrust).
    """
    if not thrusters:
        raise ValueError("at least one thruster is required")
    names = [t.name for t in thrusters]
    if len(set(names)) != len(names):
        raise ValueError("thruster names must be unique")
    tau = validate.finite_values("demand", demand)
    if tau.shape != (3,):
        raise ValueError(f"demand must hold (Fx, Fy, Mz), got shape {tau.shape}")
    if weights is None:
        w = np.ones(len(thrusters))
    else:
        w = validate.non_negative_values("weights", weights)
        if w.shape != (len(thrusters),):
            raise ValueError(f"weights must hold one value per thruster, got shape {w.shape}")
        if np.any(w == 0.0):
            raise ValueError("weights must be positive")
        if np.max(w) / _MAX_WEIGHT_RATIO > np.min(w):  # no overflow at 1e300
            raise ValueError(f"weights must lie within a ratio of {_MAX_WEIGHT_RATIO:g} "
                             f"(largest to smallest)")
    if isinstance(n_sides, (bool, np.bool_)) or not isinstance(n_sides, (int, np.integer)):
        raise TypeError(f"n_sides must be an integer, got {n_sides!r}")
    if n_sides < 8 or n_sides % 4:
        raise ValueError("n_sides must be a multiple of 4 and >= 8")
    n_sides = int(n_sides)
    options = [t.allowed_wedges() for t in thrusters]
    if any(not o for o in options):
        raise ValueError("a thruster has every azimuth forbidden")
    if math.prod(len(o) for o in options) > _MAX_COMBINATIONS:
        raise ValueError("too many forbidden-zone sector combinations")
    rate_a, rate_b = _rate_rows(thrusters, previous_kN, max_change_kN, n_sides)

    scale = max(t.max_thrust_kN for t in thrusters)  # solve in units of the largest limit
    # Weights divided by the largest, so the solve does not depend on their unit;
    # the cost is reported with the caller's weights (#6954 after-merge read).
    cost_w = np.repeat(w, 2)
    unit_w = cost_w / np.max(cost_w)
    zero = np.zeros(3)
    best: tuple[float, np.ndarray] | None = None
    for wedges in product(*options):
        a_ub, b_ub, a_eq, b_eq, _ = _program(thrusters, wedges, -tau, zero, n_sides, True)
        a_ub = np.vstack([a_ub[:, :-1], rate_a])
        b_ub = np.concatenate([b_ub, rate_b])
        a_eq = a_eq[:, :-1]
        if rate_b.size:
            lp = linprog(np.zeros(a_eq.shape[1]), A_ub=a_ub, b_ub=b_ub, A_eq=a_eq, b_eq=b_eq,
                         bounds=(None, None), method="highs")
        else:
            lp = _solve(thrusters, wedges, -tau, zero, n_sides, pin_level=True)
        if lp.status != 0:
            continue
        # A demand the LP accepts within its tolerance can lie just outside a
        # limit: the limits are then widened in steps up to half _LIMIT_RTOL. A
        # degenerate point (a thruster held by max_change_kN = 0 has every polygon
        # row active) can stop NNLS; the next widening is then tried, and only when
        # every widening stops is the failure raised (#7090 read).
        stopped: _NotConverged | None = None
        for widen in _WIDEN:
            try:
                z = _quadratic(unit_w, a_eq, b_eq / scale, a_ub, b_ub / scale + widen)
            except _NotConverged as err:
                stopped, z = err, None
            if z is not None:
                break
        else:
            if stopped is not None:
                raise RuntimeError(str(stopped)) from stopped
            continue
        x = z * scale
        # Limits, and the perpendicular-zero row of each fixed thruster (balance
        # rows 3 onward; force and moment are checked by _check_balance).
        if (np.max(a_ub @ x - b_ub, initial=0.0) > _LIMIT_RTOL * scale
                or np.max(np.abs(a_eq[3:] @ x), initial=0.0) > _LIMIT_RTOL * scale):
            continue
        cost = float(np.sum(cost_w * x * x))
        if best is None or cost < best[0]:
            best = (cost, x)
    if best is None:
        return Allocation(False, {}, math.inf)
    cost, x = best
    thrust = {t.name: (float(x[2 * i]), float(x[2 * i + 1])) for i, t in enumerate(thrusters)}
    _check_balance(thrusters, thrust, -tau, zero, 0.0)
    return Allocation(True, thrust, cost)
