"""Closed-form S-lay relations used as the surrogate baseline and as hand checks.

* Catenary: ``installation.pipelay.screening.lay_geometry`` (natural catenary).
* Sagbend: a rigid body of length L and submerged weight W in a tensioned beam
  of uniform weight w and horizontal tension H. Outside the body the curvature
  returns to w/H over the bending length lambda = sqrt(EI/H).
* Overbend: a straight rigid body resting on a convex arc of radius R. The pipe
  leaves the arc at both ends of the body and lands again at distance l; the
  lift-off length l follows from zero displacement, slope and extra curvature
  there.

Both end formulas are linear elastic. ``end_flexibility_m`` is EI/k for a
rotational end stiffness k: the pipe length with the same rotation.
"""

from __future__ import annotations

import math
from dataclasses import dataclass

from scipy.optimize import brentq
from digitalmodel.common import validate as _v


@dataclass(frozen=True)
class LayLine:
    """Pipe without structure: frictionless arc followed by a natural catenary."""

    horizontal_tension_n: float
    catenary_parameter_m: float
    lift_off_angle_rad: float
    departure_height_m: float
    suspended_length_m: float
    layback_m: float  # from lift-off to touchdown


def lay_line(*, tension_n: float, top_height_m: float, submerged_weight_n_per_m: float,
             stinger_radius_m: float) -> LayLine:
    """Lift-off where the arc slope equals the catenary slope."""
    horizontal = tension_n - submerged_weight_n_per_m * top_height_m
    if horizontal <= 0:
        raise ValueError("lay tension does not exceed the weight of the pipe column: "
                         "no catenary reaches the seabed at this tension")
    a = horizontal / submerged_weight_n_per_m
    r, h = stinger_radius_m, top_height_m

    def gap(phi: float) -> float:
        return a * (1 / math.cos(phi) - 1) + r * (1 - math.cos(phi)) - h

    phi = brentq(gap, 0.0, math.pi / 2 - 1e-9, xtol=1e-13)
    tan = math.tan(phi)
    return LayLine(horizontal, a, phi, a * (1 / math.cos(phi) - 1), a * tan, a * math.asinh(tan))


def sagbend_end_curvature(*, horizontal_tension_n: float, submerged_weight_n_per_m: float,
                          bending_stiffness_nm2: float, structure_weight_n: float,
                          end_flexibility_m: float) -> float:
    """Pipe curvature at the structure end, structure at the lowest slope.

    Vertical balance of half the structure: H*theta - EI*dk/ds = W/2, with
    theta = c*k_end the end rotation, gives
    ``k_end = (W/(2H) + lambda*w/H) / (lambda + c)``.
    """
    _v.positive("submerged_weight_n_per_m", submerged_weight_n_per_m)
    _v.non_negative("structure_weight_n", structure_weight_n)
    h = horizontal_tension_n
    bending_length = math.sqrt(bending_stiffness_nm2 / h)
    return ((structure_weight_n / (2 * h) + bending_length * submerged_weight_n_per_m / h)
            / (bending_length + end_flexibility_m))


def overbend_end_curvature(*, tension_n: float, normal_weight_n_per_m: float,
                           bending_stiffness_nm2: float, stinger_radius_m: float,
                           structure_length_m: float, end_flexibility_m: float) -> float:
    """Hogging pipe curvature at the structure end, structure resting on the arc.

    Deviation v from the arc obeys EI*v'''' - T*v'' = -(T/R + w) with
    v = L**2/(8R), v' = L/(2R) - c*k_end at the structure and v = v' = v'' = 0
    at the landing point; the pipe curvature is 1/R - v''.
    """
    lam = math.sqrt(bending_stiffness_nm2 / tension_n)
    r, half = stinger_radius_m, structure_length_m / 2
    q = 1 / r + normal_weight_n_per_m / tension_n  # curvature of an unsupported string
    if half <= 0:
        return 1 / r

    # Measured back from the landing point: v = q*(z**2/2 - lam**2*(cosh(z/lam)-1))
    # + c3*(lam*sinh(z/lam) - z) satisfies the three landing conditions. c3 comes
    # from the height at the structure, the length from its slope.
    def solve(length: float) -> tuple[float, float]:
        t = length / lam
        ch, sh = math.cosh(t), math.sinh(t)
        c3 = (half**2 / (2 * r) - q * (length**2 / 2 - lam**2 * (ch - 1))) / (lam * sh - length)
        slope = q * (length - lam * sh) + c3 * (ch - 1)  # dv/dz = -dv/ds
        second = q * (1 - ch) + c3 * sh / lam
        return slope, second

    def residual(length: float) -> float:
        slope, second = solve(length)
        return -slope - (half / r - end_flexibility_m * (1 / r - second))

    grid = [lam * 10 ** (-3 + 0.05 * i) for i in range(90)]
    values = [residual(x) for x in grid]
    for x0, x1, f0, f1 in zip(grid, grid[1:], values, values[1:]):
        if f0 * f1 <= 0:
            length = brentq(residual, x0, x1, xtol=1e-12)
            return 1 / r - solve(length)[1]
    raise ValueError("no lift-off length satisfies the overbend end conditions")
