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
the program. The balance is solved through its null space, a linear program
finds a feasible start and SLSQP the least cost from it; if either fails, the
limits are widened by a small fraction of ``_LIMIT_RTOL`` and the solve is
repeated. The result is checked against the balance and the limits in the
caller's units.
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
_RELAX = (1e-2 * _LIMIT_RTOL, 0.5 * _LIMIT_RTOL)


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
                cost_w: np.ndarray, eq_tol: float) -> np.ndarray | None:
    """Least sum(cost_w z^2) with a_ub z <= b_ub and a_eq z = b_eq, in scaled units.

    None when no z meets the balance within ``eq_tol`` and the limits within
    ``_LIMIT_RTOL``. The balance is solved first: z = z0 + N y, with z0 its
    least-norm solution and N a basis of its null space (from the SVD), so
    held thrusters, fixed thruster lines and a fully determined layout leave
    no equality rows for SLSQP. The first pass then solves the limits as
    given: a linear program finds a feasible start and SLSQP the least cost
    from it. If the linear program finds none, or SLSQP fails, the next pass
    widens every limit by the next ``_RELAX`` margin and starts from the
    first feasible start found. A limit that is just met (a rate limit a
    hair below the change the demand needs, or a demand on the thrust-limit
    boundary) then leaves SLSQP room to move instead of a single point.
    Only a linear program that reports infeasibility in every pass gives
    None; any other failure raises RuntimeError.
    """
    n = a_eq.shape[1]
    if n == 0:
        return np.zeros(0)
    _, s, vt = np.linalg.svd(a_eq)
    rank = int(np.sum(s > s.max(initial=0.0) * max(a_eq.shape) * np.finfo(float).eps))
    z0 = np.linalg.pinv(a_eq) @ b_eq
    if np.max(np.abs(a_eq @ z0 - b_eq), initial=0.0) > eq_tol:
        return None  # held thrusters leave a balance the others cannot give
    basis = vt[rank:].T
    a_y, b_y = a_ub @ basis, b_ub - a_ub @ z0
    if basis.shape[1] == 0:
        return z0 if np.max(-b_y, initial=0.0) <= _LIMIT_RTOL else None
    w_y = basis.T * cost_w  # cost in y: (z0 + N y)' W (z0 + N y)
    hess, grad0 = w_y @ basis, w_y @ z0
    start = None
    message = ""
    for margin in (0.0, *_RELAX):
        lp = linprog(np.zeros(basis.shape[1]), A_ub=a_y if b_y.size else None,
                     b_ub=b_y + margin if b_y.size else None, bounds=(None, None),
                     method="highs")
        if lp.status != 0:
            if lp.status != 2:  # not a proof of infeasibility (#7071 read)
                message = f"feasibility check: {lp.message}"
            continue
        if start is None:
            start = lp.x
        constraints = []
        if b_y.size:
            constraints.append({"type": "ineq", "fun": lambda y, m=margin: b_y + m - a_y @ y,
                                "jac": lambda y: -a_y})
        res = minimize(lambda y: float(y @ hess @ y + 2.0 * grad0 @ y), start,
                       jac=lambda y: 2.0 * (hess @ y + grad0), method="SLSQP",
                       constraints=constraints, options={"ftol": 1e-14, "maxiter": 500})
        if res.success and np.max(a_y @ res.x - b_y, initial=0.0) <= _LIMIT_RTOL:
            return z0 + basis @ res.x
        message = res.message
    if start is None and not message:
        return None
    raise RuntimeError(f"thrust allocation did not converge: {message}")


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

    ``feasible`` means the balance and the limits hold within
    ``_LIMIT_RTOL`` times the largest thrust limit (1e-4 kN for 100 kN); a
    demand within that tolerance of a limit may return a feasible result just
    outside it.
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
    # Balance residual allowed, scaled; within what _check_balance accepts.
    eq_tol = _BALANCE_RTOL * max(1.0, float(np.max(np.abs(tau))) / scale)
    cost_w = np.repeat(w, 2)
    zero = np.zeros(3)
    best: tuple[float, np.ndarray] | None = None
    for wedges in product(*options):
        a_ub, b_ub, a_eq, b_eq, _ = _program(thrusters, wedges, -tau, zero, n_sides, True)
        a_ub = np.vstack([a_ub[:, :-1], rate_a])
        b_ub = np.concatenate([b_ub, rate_b])
        a_eq = a_eq[:, :-1]
        b_ub = (b_ub - a_ub[:, held] @ x_held) / scale
        b_eq = (b_eq - a_eq[:, held] @ x_held) / scale
        a_ub, a_eq = a_ub[:, ~held], a_eq[:, ~held]
        # Rows left with no variable bound the held thrusters alone.
        fixed_ub = ~np.any(a_ub, axis=1)
        fixed_eq = ~np.any(a_eq, axis=1)
        if np.any(b_ub[fixed_ub] < -_LIMIT_RTOL) or np.any(np.abs(b_eq[fixed_eq]) > eq_tol):
            continue
        z = _least_cost(a_ub[~fixed_ub], b_ub[~fixed_ub], a_eq[~fixed_eq], b_eq[~fixed_eq],
                        cost_w[~held], eq_tol)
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
