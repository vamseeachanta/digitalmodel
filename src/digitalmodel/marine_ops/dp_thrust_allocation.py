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

Each combination uses the constraints of ``dp_capability`` (rate rows
added). A thruster with zero change is held at its previous thrust and leaves
the program. The solver first preserves the least-squares balance. If that
balance cannot meet the limits and row tolerances together, it searches
within the individual balance tolerances. A linear program finds a feasible
start for SLSQP. Frank-Wolfe steps can certify a solution if SLSQP fails.
The final balance is checked in the caller's units and the cost uses the
original weights.
"""

from __future__ import annotations

import math
from collections.abc import Mapping, Sequence
from dataclasses import dataclass
from itertools import product

import numpy as np
from scipy.optimize import linprog, minimize

from digitalmodel.common import validate
from digitalmodel.marine_ops.dp_capability import (
    _BALANCE_RTOL,
    _MAX_COMBINATIONS,
    Thruster,
    _check_balance,
    _program,
)

__all__ = ["Allocation", "allocate_thrust"]

# Limit violation allowed, relative to the largest thrust limit.
_LIMIT_RTOL = 1e-6
# Widening of every limit in the retry passes, relative to the largest thrust limit.
# Include the former HiGHS feasibility allowance (1e-7) explicitly in the
# last margin. Both LPs and SLSQP then see the same usable region.
_RELAX = (1e-2 * _LIMIT_RTOL, 0.6 * _LIMIT_RTOL)
_LP_OPTIONS = {"primal_feasibility_tolerance": 1e-10}


@dataclass(frozen=True)
class Allocation:
    """Cheapest allocation; ``thrust_kN`` is empty and ``cost`` inf when infeasible."""

    feasible: bool
    thrust_kN: dict[str, tuple[float, float]]
    cost: float


def _rate_rows(thrusters: Sequence[Thruster], previous_kN: object, max_change_kN: object,
               n_sides: int) -> tuple[np.ndarray, np.ndarray, np.ndarray, np.ndarray]:
    """Rows a @ (fx_1, fy_1, ...) <= b bounding each thrust change, the previous thrust
    (fx_1, fy_1, ...) and the change per thruster; all empty without limits."""
    n = len(thrusters)
    if previous_kN is None and max_change_kN is None:
        return np.zeros((0, 2 * n)), np.zeros(0), np.zeros(0), np.zeros(0)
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
    previous = np.zeros(2 * n)
    for i, t in enumerate(thrusters):
        label = f"previous_kN[{t.name!r}]"
        prev = validate.finite_values(label, previous_kN[t.name])
        if prev.shape != (2,):
            raise ValueError(f"{label} must hold (Fx, Fy), got shape {prev.shape}")
        previous[2 * i: 2 * i + 2] = prev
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
    return np.array(rows), np.array(rhs), previous, change


def _least_cost(a_ub: np.ndarray, b_ub: np.ndarray, a_eq: np.ndarray, b_eq: np.ndarray,
                cost_w: np.ndarray, eq_tol: float | np.ndarray) -> np.ndarray | None:
    """Minimise sum(cost_w z^2) subject to thrust limits and balance in scaled units.

    All arrays contain finite reals. For n variables, the limit matrix and
    vector have shapes (m, n) and (m,), the balance pair (k, n) and (k,),
    and ``cost_w`` has n positive entries. ``eq_tol`` is a non-negative finite
    scalar or a vector of one or k non-negative finite row tolerances.

    First solve along the null space of the balance, z = z0 + N y. If no
    such point meets the limits or the least-squares residual misses a row,
    solve for z directly with both bounds on every balance row. Only thrust
    and rate limits widen on retries. Return None for infeasibility.

    SLSQP uses coordinates scaled by the square roots of the relative
    weights. If SLSQP fails, try Frank-Wolfe before widening the limits.
    Its gap bounds the error in cost divided by the largest weight. In
    original weights the bound is ``_LIMIT_RTOL`` times max(largest weight,
    cost). Failure to certify on the last pass raises RuntimeError.
    """
    a_ub = validate.finite_values("a_ub", a_ub)
    b_ub = validate.finite_values("b_ub", b_ub)
    a_eq = validate.finite_values("a_eq", a_eq)
    b_eq = validate.finite_values("b_eq", b_eq)
    cost_w = validate.non_negative_values("cost_w", cost_w)
    if np.isscalar(eq_tol):
        try:
            eq_tol = validate.non_negative("eq_tol", eq_tol)
        except TypeError as exc:
            raise ValueError(str(exc)) from exc
    else:
        eq_tol = validate.non_negative_values("eq_tol", eq_tol)
    eq_tol = np.broadcast_to(eq_tol, b_eq.shape)
    if (a_eq.ndim != 2 or a_ub.ndim != 2 or a_ub.shape[1] != a_eq.shape[1]
            or b_ub.shape != (a_ub.shape[0],) or b_eq.shape != (a_eq.shape[0],)
            or cost_w.shape != (a_eq.shape[1],) or np.any(cost_w == 0.0)):
        raise ValueError("least-cost program arrays do not agree in shape or weight")
    n = a_eq.shape[1]
    # Rows with no free variable constrain only the held thrusters. Check
    # them directly so LP roundoff cannot change the tolerance boundary.
    free_ub, free_eq = a_ub.any(axis=1), a_eq.any(axis=1)
    if np.any(b_ub[~free_ub] < -_LIMIT_RTOL) or np.any(np.abs(b_eq[~free_eq]) > eq_tol[~free_eq]):
        return None
    if n == 0:
        return np.zeros(0)
    a_ub, b_ub = a_ub[free_ub], b_ub[free_ub]
    a_eq, b_eq, eq_tol = a_eq[free_eq], b_eq[free_eq], eq_tol[free_eq]

    # Take roots before dividing to avoid underflow in the weight ratio.
    root = np.sqrt(cost_w)
    root /= root.min()
    _, s, vt = np.linalg.svd(a_eq)
    rank = int(np.sum(s > s.max(initial=0.0) * max(a_eq.shape) * np.finfo(float).eps))
    inverse = np.linalg.pinv(a_eq)
    z0 = inverse @ b_eq
    if np.any(eq_tol == 0):
        # One refinement step can recover an exactly representable balance.
        z0 += inverse @ (b_eq - a_eq @ z0)
    basis = vt[rank:].T
    for use_bands in (False, True):
        if use_bands:
            if not eq_tol.size:
                return None
            # Minimise t subject to |A z - b| <= t * eq_tol / max_tol.
            # Zero tolerances keep exact rows, even if the SVD rounded.
            max_tol = eq_tol.max()
            fractions = eq_tol / max_tol if max_tol else eq_tol
            z0, basis = np.zeros(n), np.eye(n)
            a_y = np.vstack((a_ub, a_eq, -a_eq))
            b_y = np.concatenate((b_ub, b_eq, -b_eq))
            a_lp = np.column_stack((a_y, np.r_[np.zeros(b_ub.size), -fractions, -fractions]))
            objective = np.r_[np.zeros(n), 1.0]
            bounds = [(None, None)] * n + [(0, None)]
        else:
            if np.any(np.abs(a_eq @ z0 - b_eq) > eq_tol):
                continue
            a_y, b_y = a_ub @ basis, b_ub - a_ub @ z0
            if basis.shape[1] == 0:
                if np.all(b_y >= -_LIMIT_RTOL):
                    return z0
                continue
            a_lp = a_y
            objective = np.zeros(basis.shape[1])
            bounds = (None, None)

        # Factor diag(root) @ basis = Q R. For q = R y the cost divided
        # by the smallest weight is ||q + Q' diag(root) z0||^2 plus a
        # constant. Cheap directions stay visible to SLSQP's absolute
        # stopping test even with a very expensive thruster.
        orthogonal, transform = np.linalg.qr(root[:, None] * basis)
        offset = orthogonal.T @ (root * z0)
        a_q = np.linalg.solve(transform.T, a_y.T).T
        start = None
        message = ""
        for margin in (0.0, *_RELAX):
            rhs = b_y.copy()
            rhs[:b_ub.size] += margin
            lp = linprog(objective, A_ub=a_lp if rhs.size else None,
                         b_ub=rhs if rhs.size else None, bounds=bounds,
                         method="highs", options=_LP_OPTIONS)
            if lp.status != 0:
                if lp.status != 2:  # not a proof of infeasibility (#7071 read)
                    message = f"feasibility check: {lp.message}"
                continue
            y_lp = lp.x[:basis.shape[1]]
            if use_bands:
                if lp.x[-1] > max_tol:
                    continue
                # Keep the optimum just inside the balance bounds to survive
                # rounding back to kN and kN m. Never exclude the LP witness.
                slack = eq_tol - np.abs(a_eq @ y_lp - b_eq)
                guard = np.clip(slack / 2, 0, _LP_OPTIONS["primal_feasibility_tolerance"])
                rhs[b_ub.size:] += np.tile(eq_tol - guard, 2)
            if start is None:
                start = transform @ y_lp
            # Include any HiGHS residual on limit rows only.
            rhs[:b_ub.size] = np.maximum(rhs[:b_ub.size], a_y[:b_ub.size] @ y_lp)
            constraints = []
            if rhs.size:
                constraints.append({"type": "ineq", "fun": lambda q: rhs - a_q @ q,
                                    "jac": lambda q: -a_q})
            res = minimize(lambda q: float((q + offset) @ (q + offset)), start,
                           jac=lambda q: 2.0 * (q + offset), method="SLSQP",
                           constraints=constraints, options={"ftol": 1e-14, "maxiter": 500})
            y_qp = np.linalg.solve(transform, res.x)
            if res.success:
                z = z0 + basis @ y_qp
                if (np.all(a_ub @ z - b_ub <= _LIMIT_RTOL)
                        and np.all(np.abs(a_eq @ z - b_eq) <= eq_tol)):
                    return z
                message = "solution outside row tolerances"
            else:
                message = res.message

            # Roundoff at a tight face can discard a nearly optimal start.
            # Moving a fraction t towards the LP witness leaves excess
            # (1-t) * excess - t * slack. Double the largest crossing
            # fraction for roundoff, stopping at the witness.
            excess = a_y @ y_qp - rhs
            outside = excess > 0
            if outside.any():
                slack = np.maximum(0.0, (rhs - a_y @ y_lp)[outside])
                fraction = np.max(excess[outside] / (excess[outside] + slack))
                y_qp = y_qp + min(1.0, 2 * fraction) * (y_lp - y_qp)

            # Certify against the current limits before relaxing them.
            weights = cost_w / cost_w.max()
            w_y = basis.T * weights
            y = _frank_wolfe(y_lp, y_qp, a_y, rhs, w_y @ basis, w_y @ z0,
                             float(z0 @ (weights * z0)))
            if y is None:
                message = f"{message}; Frank-Wolfe gap above tolerance"
                continue
            z = z0 + basis @ y
            if (np.all(a_ub @ z - b_ub <= _LIMIT_RTOL)
                    and np.all(np.abs(a_eq @ z - b_eq) <= eq_tol)):
                return z
            message = "solution outside row tolerances"
        if message:
            raise RuntimeError(f"thrust allocation did not converge: {message}")
    return None


def _frank_wolfe(y_lp: np.ndarray, y_qp: np.ndarray, a_y: np.ndarray, b_y: np.ndarray,
                 hess: np.ndarray, grad0: np.ndarray, cost0: float,
                 max_steps: int = 200) -> np.ndarray | None:
    """Least y'Hy + 2 g'y + cost0 over a_y y <= b_y from a feasible start, or None.

    Frank-Wolfe with exact line search: s minimises the gradient over the
    region (a linear program), and the gap grad . (y - s) bounds the cost
    above its minimum. Returns y once the gap is at most ``_LIMIT_RTOL``
    times max(1, cost); None if it is not reached in ``max_steps`` steps or
    a linear program fails. The SLSQP point starts instead of the
    linear-program point when it meets the limits and costs less.
    """
    starts = [y_lp]
    if np.all(np.isfinite(y_qp)) and np.all(a_y @ y_qp <= b_y):
        starts.append(y_qp)
    costs = [float(y @ hess @ y + 2.0 * grad0 @ y) + cost0 for y in starts]
    y = starts[int(np.argmin(costs))]
    for _ in range(max_steps):
        grad = 2.0 * (hess @ y + grad0)
        lp = linprog(grad, A_ub=a_y, b_ub=b_y, bounds=(None, None), method="highs",
                     options=_LP_OPTIONS)
        if lp.status != 0:
            # Retry in displacements from the known feasible point. Zero is
            # feasible and the same gap still certifies the cost.
            lp = linprog(grad, A_ub=a_y, b_ub=b_y - a_y @ y_lp, bounds=(None, None),
                         method="highs", options={**_LP_OPTIONS, "presolve": False})
            if lp.status != 0:
                return None
            step = y_lp + lp.x - y
        else:
            step = lp.x - y
        gap = -float(grad @ step)
        if gap <= _LIMIT_RTOL * max(1.0, float(y @ hess @ y + 2.0 * grad0 @ y) + cost0):
            return y
        curve = float(step @ hess @ step)
        y = y + (min(1.0, gap / (2.0 * curve)) if curve > 0.0 else 1.0) * step
    return None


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

    ``thrusters`` is a non-empty sequence of ``Thruster`` with unique names.
    ``demand`` is the load the thrusters must give (the negative of the
    environment load): three finite reals. ``weights`` holds one finite
    positive cost weight per thruster, in thruster order (default 1 each).
    ``n_sides`` is a Python or NumPy integer (not a boolean or a time
    value), a multiple of 4 and at least 8.
    ``previous_kN`` and ``max_change_kN`` are given together or not at all:
    ``previous_kN`` maps every thruster name, and no other, to two finite
    reals (Fx, Fy), on the thrust line for a fixed thruster, and should lie
    within that thruster's thrust limits (a thruster held outside them makes
    the demand infeasible); ``max_change_kN`` holds one finite value >= 0 per
    thruster, in thruster order (0 holds that thruster at its previous
    thrust). Booleans, masked entries, NaN, None, time values, complex values
    and text are refused in every numeric input.

    ``feasible`` means the force balance (Fx, Fy) and each limit hold within
    ``_LIMIT_RTOL`` times the largest thrust limit (1e-4 kN for 100 kN), and
    each fixed thruster's perpendicular force is within ``_LIMIT_RTOL`` times
    its own rating. The moment balance is within ``_BALANCE_RTOL`` times the
    largest absolute demand component or thrust limit. The solver prefers
    exact balance.
    If that fails it can use each row's tolerance together with the limits.
    A feasible linear program supplies a starting point. If SLSQP fails
    and Frank-Wolfe cannot certify the cost within its step budget,
    allocation raises RuntimeError.
    """
    if isinstance(thrusters, (str, bytes)) or not isinstance(thrusters, Sequence):
        raise TypeError(f"thrusters must be a sequence of Thruster, got {thrusters!r}")
    if not thrusters:
        raise ValueError("at least one thruster is required")
    if not all(isinstance(t, Thruster) for t in thrusters):
        raise TypeError("thrusters must be a sequence of Thruster")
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
    validate.finite("n_sides", n_sides)  # refuses booleans, time values, None, text, complex
    if not isinstance(n_sides, (int, np.integer)):
        raise TypeError(f"n_sides must be an integer, got {n_sides!r}")
    n_sides = int(n_sides)
    if n_sides < 8 or n_sides % 4:
        raise ValueError("n_sides must be a multiple of 4 and >= 8")
    options = [t.allowed_wedges() for t in thrusters]
    if any(not o for o in options):
        raise ValueError("a thruster has every azimuth forbidden")
    if math.prod(len(o) for o in options) > _MAX_COMBINATIONS:
        raise ValueError("too many forbidden-zone sector combinations")
    rate_a, rate_b, previous, change = _rate_rows(thrusters, previous_kN, max_change_kN, n_sides)

    # A thruster with zero change is held at its previous thrust: its load
    # joins the demand and its variables leave the program (#7071 read).
    held = np.repeat(change == 0.0, 2) if change.size else np.zeros(2 * len(thrusters), bool)
    x_held = previous[held] if change.size else np.zeros(0)
    scale = max(t.max_thrust_kN for t in thrusters)  # solve in units of the largest limit
    # Balance residual allowed per row of _program, scaled: Fx, Fy, Mz, then
    # one line row (perpendicular thrust, kN) per fixed thruster. Force rows
    # keep _LIMIT_RTOL of the largest limit, as the docstring states; a large
    # moment demand loosened them to 1.9e-3 kN (#7632 read, CHANGES 2). The
    # moment row uses the largest demand component or thrust limit.
    eq_tol = np.full(3 + sum(not t.azimuth for t in thrusters), _LIMIT_RTOL)
    eq_tol[2] = _BALANCE_RTOL * max(1.0, float(np.max(np.abs(tau))) / scale)
    # Match the previous-thrust check in _rate_rows, in _program row order.
    eq_tol[3:] = [_LIMIT_RTOL * t.max_thrust_kN / scale for t in thrusters if not t.azimuth]
    cost_w = np.repeat(w, 2)
    zero = np.zeros(3)
    best: tuple[float, np.ndarray] | None = None
    for wedges in product(*options):
        a_ub, b_ub, a_eq, b_eq, _ = _program(thrusters, wedges, -tau, zero, n_sides, True)
        a_ub = np.vstack([a_ub[:, :-1], rate_a])
        b_ub = np.concatenate([b_ub, rate_b])
        a_eq = a_eq[:, :-1]
        if a_eq.shape[0] != eq_tol.size:
            raise RuntimeError(f"balance has {a_eq.shape[0]} rows, expected {eq_tol.size}")
        b_ub = (b_ub - a_ub[:, held] @ x_held) / scale
        b_eq = (b_eq - a_eq[:, held] @ x_held) / scale
        z = _least_cost(a_ub[:, ~held], b_ub, a_eq[:, ~held], b_eq, cost_w[~held], eq_tol)
        if z is None:
            continue
        x = np.empty(2 * len(thrusters))
        x[held], x[~held] = x_held, z * scale
        cost = float(np.sum(cost_w * x * x))
        if best is None or cost < best[0]:
            best = (cost, x)
    if best is None:
        return Allocation(False, {}, math.inf)
    cost, x = best
    thrust = {t.name: (float(x[2 * i]), float(x[2 * i + 1])) for i, t in enumerate(thrusters)}
    _check_balance(thrusters, thrust, -tau, zero, 0.0)
    return Allocation(True, thrust, cost)
