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
``dp_capability`` (rate rows added); its solution starts the SLSQP solve, and
the result is checked against the balance and the limits in the caller's
units.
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
    _MAX_COMBINATIONS,
    Thruster,
    _check_balance,
    _program,
    _solve,
)

__all__ = ["Allocation", "allocate_thrust"]

# Limit violation allowed, relative to the largest thrust limit.
_LIMIT_RTOL = 1e-6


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
    positive cost weight per thruster, in thruster order (default 1 each).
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
    cost_w = np.repeat(w, 2)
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
            start = lp.x
        else:
            lp = _solve(thrusters, wedges, -tau, zero, n_sides, pin_level=True)
            start = None if lp.status else lp.x[:-1]
        if lp.status != 0:
            continue
        res = minimize(
            lambda z: float(np.sum(cost_w * z * z)), start / scale,
            jac=lambda z: 2.0 * cost_w * z, method="SLSQP",
            constraints=[
                {"type": "eq", "fun": lambda z: a_eq @ z - b_eq / scale, "jac": lambda z: a_eq},
                {"type": "ineq", "fun": lambda z: b_ub / scale - a_ub @ z,
                 "jac": lambda z: -a_ub},
            ],
            options={"ftol": 1e-14, "maxiter": 500})
        x = res.x * scale
        if not res.success or np.max(a_ub @ x - b_ub, initial=0.0) > _LIMIT_RTOL * scale:
            raise RuntimeError(f"thrust allocation did not converge: {res.message}")
        cost = float(np.sum(cost_w * x * x))
        if best is None or cost < best[0]:
            best = (cost, x)
    if best is None:
        return Allocation(False, {}, math.inf)
    cost, x = best
    thrust = {t.name: (float(x[2 * i]), float(x[2 * i + 1])) for i, t in enumerate(thrusters)}
    _check_balance(thrusters, thrust, -tau, zero, 0.0)
    return Allocation(True, thrust, cost)
