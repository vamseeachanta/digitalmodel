# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Uniform external metal loss in an idealised closed cylindrical shell.

Primary basis: first-principles static force equilibrium. For a longitudinal
diametral cut of length L, pressure p acts on projected area 2*r*L and the
two walls carry 2*t*L*sigma_h. Equating forces gives sigma_h = p*r/t.
For a closed-end transverse cut, pressure thrust p*pi*r**2 balances the
thin-wall membrane force sigma_l*2*pi*r*t, giving sigma_l = p*r/(2*t).
The axial wall area neglects terms of order t**2: both stresses are thin-shell
approximations, away from ends and discontinuities. Units: mm and MPa (N/mm2).
Reference: MIT Mechanics of Materials, Pressure Vessels (2001 edition),
section "Stresses", equations (2) and (3), page 3:
https://web.mit.edu/course/3/3.11/www/modules/pv.pdf

Metal loss is an ASSUMED uniform reduction from nominal thickness:
t_remaining = t_nominal - loss. The inner radius stays fixed, representing
external loss. Pressure is internal minus external pressure, nonnegative.
There are no other axial forces, moments, thermal loads or local defects.

Only membrane stresses and remaining thickness are calculated. Acceptance
criteria, material/temperature qualification, future allowance and inspection
uncertainty remain data gaps; no service verdict or assessment level is supplied.
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from fractions import Fraction

from digitalmodel.common.validate import exact, real


@dataclass(frozen=True)
class ShellInputs:
    """Explicit shell inputs; example values are ASSUMED, not material data."""

    pressure_mpa: float
    inner_radius_mm: float
    nominal_thickness_mm: float


@dataclass(frozen=True)
class ShellLossResult:
    """Membrane demands and remaining thickness without a service verdict."""

    metal_loss_mm: float
    remaining_thickness_mm: float
    hoop_stress_mpa: float
    longitudinal_stress_mpa: float


def _checked(name: str, value: float, *, positive: bool = False) -> tuple[float, Fraction]:
    """Return the float and the exact value of a validated input.

    Accepted domain: a finite real scalar as ``exact`` accepts it, nonnegative
    (positive if dimensional). The sign is checked on the exact value:
    Decimal("-1e-400") rounds to -0.0. A Decimal with more than 20000
    decimal places is refused (``exact``).
    """
    message = f"{name} must be finite and nonnegative; positive if dimensional"
    try:
        number = real(name, value)
    except (TypeError, ValueError) as exc:
        raise ValueError(f"{name} must be a finite number") from exc
    # Reject nonfinite input before exact(): it is cheap, and exact() only
    # needs to handle values that already fit in a float.
    if not math.isfinite(number) or (positive and number == 0):
        raise ValueError(message)
    exact_value = exact(name, value)
    if exact_value < 0:
        raise ValueError(message)
    return number, exact_value


def evaluate_shell_loss(inputs: ShellInputs, metal_loss_mm: float) -> ShellLossResult:
    """Calculate one loss case using the force balances in the module docstring.

    The caller establishes applicability of the thin-shell approximation.
    An absent wall is rejected. Results supply no service decision.
    """
    if not isinstance(inputs, ShellInputs):
        raise ValueError("inputs must be ShellInputs")
    _, pressure = _checked("pressure_mpa", inputs.pressure_mpa)
    _, radius = _checked("inner_radius_mm", inputs.inner_radius_mm, positive=True)
    _, exact_nominal = _checked("nominal_thickness_mm", inputs.nominal_thickness_mm,
                                positive=True)
    loss, exact_loss = _checked("metal_loss_mm", metal_loss_mm)
    # Subtract the exact operands and round once: rounding each wall first
    # turns (2**53 + 3) - (2**53 + 2) = 1 mm into 2 mm.
    exact_remaining = exact_nominal - exact_loss
    if exact_remaining <= 0:
        raise ValueError("metal loss consumes the whole wall")
    remaining = float(exact_remaining)
    if remaining == 0:
        raise ValueError("remaining wall is below the float range")
    # The product p*r can overflow or underflow even when both stresses fit.
    # Round each force balance only after division by the exact wall.
    hoop = pressure * radius / exact_remaining
    try:
        hoop_mpa = float(hoop)
    except OverflowError as exc:
        raise ValueError("membrane stress is nonfinite for these inputs") from exc
    return ShellLossResult(
        metal_loss_mm=loss,
        remaining_thickness_mm=remaining,
        hoop_stress_mpa=hoop_mpa,
        longitudinal_stress_mpa=float(hoop / 2),
    )
