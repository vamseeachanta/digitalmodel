"""Quasi-static wind and current loads on a barge and the resulting heel, one step per function.

* Wind pressure on a block (ABS Rules for Building and Classing Mobile
  Offshore Drilling Units, Part 3, Ch. 1, Sec. 2): ``P = f V^2 C_h C_s`` with
  ``f = 0.0623`` for ``P`` in kgf/m2 and ``V`` in m/s (0.00338 for lbf/ft2
  and knots). Force ``F = P A`` on the projected area.
* Current drag on the wetted hull: ``F = 1/2 rho C_d V^2 A`` with the area
  exposed at heading ``beta`` from the bow ``A = (B |cos beta| + L |sin beta|) T``.
* A force at heading ``beta`` from end-on and side-on values,
  ``F = F_end cos beta + F_side sin beta``, and the resultant of two
  orthogonal components with its direction from the end axis.
* Small-angle hydrostatics: displaced volume ``C_B L B T``, transverse
  waterplane inertia ``c L B^3 / 12`` and metacentric radius ``BM = I / V``;
  heel from a heeling lever ``theta = asin(lever / GM)``.

Source status: the wind-pressure form is cited to the ABS MODU Rules as the
source workbook did; the edition was not verified. The same 0.0623 (kgf/m2,
m/s) and 0.00338 (lbf/ft2, knots) coefficients appear in the ABS Guide for
Position Mooring Systems. The block-coefficient hydrostatics are textbook.

Units: any consistent set unless stated. ``abs_wind_pressure`` returns
kgf/m2 with the default factor and V in m/s, or lbf/ft2 with
``ABS_WIND_PRESSURE_FACTOR_PSF_KNOTS`` and V in knots; multiply kgf/m2 by
9.80665 for Pa before using it with SI areas and forces.
"""

from __future__ import annotations

import math

__all__ = [
    "abs_wind_pressure",
    "drag_force",
    "exposed_current_area",
    "force_at_heading",
    "resultant_force",
    "block_displaced_volume",
    "waterplane_transverse_inertia",
    "metacentric_radius",
    "heel_angle_deg",
]

ABS_WIND_PRESSURE_FACTOR_KGF_M2 = 0.0623
ABS_WIND_PRESSURE_FACTOR_PSF_KNOTS = 0.00338


def _nonneg(**values: float) -> None:
    for name, value in values.items():
        if not (math.isfinite(value) and value >= 0.0):
            raise ValueError(f"{name} must be finite and >= 0, got {value}")


def abs_wind_pressure(speed: float, height_coefficient: float = 1.0, shape_coefficient: float = 1.0,
                      factor: float = ABS_WIND_PRESSURE_FACTOR_KGF_M2) -> float:
    """Wind pressure ``f V^2 C_h C_s``: kgf/m2 for V in m/s (default factor 0.0623),
    or lbf/ft2 for V in knots (factor 0.00338). Not Pa: 1 kgf/m2 = 9.80665 Pa.
    """
    _nonneg(speed=speed, height_coefficient=height_coefficient, shape_coefficient=shape_coefficient, factor=factor)
    return factor * float(speed)**2 * height_coefficient * shape_coefficient


def drag_force(density: float, drag_coefficient: float, speed: float, area: float) -> float:
    """Drag force ``1/2 rho C_d V |V| A``."""
    _nonneg(density=density, drag_coefficient=drag_coefficient, area=area)
    return 0.5 * density * drag_coefficient * speed * abs(speed) * area


def exposed_current_area(length: float, beam: float, draft: float, heading_rad: float) -> float:
    """Hull area facing a current at ``heading`` from the bow: ``(B |cos b| + L |sin b|) T``."""
    _nonneg(length=length, beam=beam, draft=draft)
    return (beam * abs(math.cos(heading_rad)) + length * abs(math.sin(heading_rad))) * draft


def force_at_heading(end_force: float, side_force: float, heading_rad: float) -> float:
    """``F_end cos b + F_side sin b`` for a load at heading ``b`` from end-on."""
    return end_force * math.cos(heading_rad) + side_force * math.sin(heading_rad)


def resultant_force(side_force: float, end_force: float) -> tuple[float, float]:
    """Resultant ``sqrt(F_side^2 + F_end^2)`` and its angle from the end axis in degrees."""
    return math.hypot(side_force, end_force), math.degrees(math.atan2(side_force, end_force))


def block_displaced_volume(length: float, beam: float, draft: float, block_coefficient: float = 1.0) -> float:
    """Displaced volume ``C_B L B T``."""
    _nonneg(length=length, beam=beam, draft=draft, block_coefficient=block_coefficient)
    if block_coefficient > 1:
        raise ValueError("block_coefficient must be <= 1")
    return block_coefficient * length * beam * draft


def waterplane_transverse_inertia(waterline_length: float, beam: float, coefficient: float = 1.0) -> float:
    """Transverse waterplane inertia ``c L B^3 / 12`` (``c = 1`` for a rectangle)."""
    _nonneg(waterline_length=waterline_length, beam=beam, coefficient=coefficient)
    if coefficient > 1:
        raise ValueError("waterplane coefficient must be <= 1")
    return coefficient * waterline_length * beam**3 / 12.0


def metacentric_radius(waterplane_inertia: float, displaced_volume: float) -> float:
    """Transverse metacentric radius ``BM = I / V``."""
    if not displaced_volume > 0.0:
        raise ValueError("displaced_volume must be > 0")
    return waterplane_inertia / displaced_volume


def heel_angle_deg(heeling_lever: float, metacentric_height: float) -> float:
    """Heel angle ``asin(lever / GM)`` in degrees (lever and GM in the same unit)."""
    if not metacentric_height > 0.0:
        raise ValueError("metacentric_height must be > 0")
    ratio = heeling_lever / metacentric_height
    if abs(ratio) > 1.0:
        raise ValueError("heeling lever exceeds GM: no equilibrium in this approximation")
    return math.degrees(math.asin(ratio))
