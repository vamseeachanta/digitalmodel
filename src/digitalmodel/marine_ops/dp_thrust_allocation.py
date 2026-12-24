"""Quadratic thrust allocation for one steady demand (#3929, QP slice).

Finds thruster forces (Fx_i, Fy_i) that deliver a body-frame demand
(Fx kN, Fy kN, Mz kN m) at least cost

    J = sum_i w_i (Fx_i^2 + Fy_i^2)

subject to the force and moment balance and the thrust limits of
``dp_capability``: an azimuth disc as its inscribed ``n_sides`` polygon,
forbidden azimuth sectors by sector splitting (one program per allowed wedge
combination, cheapest kept), and fixed or tunnel thrusters along their line.
Squared thrust is a common quadratic stand-in for power; propeller power
varies about as thrust to the power 3/2, which is not modelled. Rate limits,
a power limit and thruster interaction are not modelled in this slice.

Each combination is first checked for feasibility with the linear program of
``dp_capability``; its solution starts the SLSQP solve, and the result is
checked against the balance and the limits in the caller's units.
"""

from __future__ import annotations

import math
from collections.abc import Sequence
from dataclasses import dataclass
from itertools import product

import numpy as np
from scipy.optimize import minimize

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


def allocate_thrust(
    thrusters: Sequence[Thruster],
    demand: object,
    *,
    weights: object = None,
    n_sides: int = 72,
) -> Allocation:
    """Least-cost thrust that delivers ``demand`` = (Fx kN, Fy kN, Mz kN m).

    ``demand`` is the load the thrusters must give (the negative of the
    environment load): three finite reals. ``weights`` holds one finite
    positive cost weight per thruster, in thruster order (default 1 each).
    ``n_sides`` is an integer, a multiple of 4 and at least 8.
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

    scale = max(t.max_thrust_kN for t in thrusters)  # solve in units of the largest limit
    cost_w = np.repeat(w, 2)
    zero = np.zeros(3)
    best: tuple[float, np.ndarray] | None = None
    for wedges in product(*options):
        lp = _solve(thrusters, wedges, -tau, zero, n_sides, pin_level=True)
        if lp.status != 0:
            continue
        a_ub, b_ub, a_eq, b_eq, _ = _program(thrusters, wedges, -tau, zero, n_sides, True)
        a_ub, a_eq = a_ub[:, :-1], a_eq[:, :-1]
        res = minimize(
            lambda z: float(np.sum(cost_w * z * z)), lp.x[:-1] / scale,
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
