"""Quadratic wind and current load coefficients for a moored or berthed vessel.

Steady wind or current loads are written ``F = c V^2`` with a dimensional
coefficient ``c`` that a frequency- or time-domain solver takes as input.
With a non-dimensional drag coefficient ``C`` (from model tests, e.g. the
OCIMF *Mooring Equipment Guidelines* coefficient sets) and fluid density
``rho``:

* wind force ``c = 1/2 rho C A`` on the projected (frontal or lateral) area
  ``A``, and wind yaw moment ``c = 1/2 rho C A_L L``;
* current force ``c = 1/2 rho C L T`` (length times draft), and current yaw
  moment ``c = 1/2 rho C L^2 T``;
* for a single drag coefficient on a heading-dependent area, the components
  ``c_x = 1/2 rho C A cos(beta)`` and ``c_y = 1/2 rho C A sin(beta)``;
* the moment of a force about an axis at lever ``z_c - z_g`` and the yaw
  moment of the resultant acting at an offset from midships.

Mass radii of gyration estimated from main dimensions (typical ranges for
ship-shaped hulls: ``k_xx`` about 0.30 to 0.40 B, ``k_yy`` and ``k_zz`` about
0.25 to 0.26 L) and the mass moment of inertia ``I = m k^2`` are included.

Any consistent units may be used.
"""

from __future__ import annotations

import math

__all__ = [
    "force_coefficient",
    "wind_yaw_coefficient",
    "current_force_coefficient",
    "current_yaw_coefficient",
    "heading_force_coefficients",
    "lever_moment",
    "offset_yaw_moment",
    "radii_of_gyration",
    "mass_moment_of_inertia",
]


def force_coefficient(drag_coefficient: float, density: float, area: float) -> float:
    """``c = 1/2 C rho A`` (force per speed squared)."""
    return 0.5 * drag_coefficient * density * area


def wind_yaw_coefficient(drag_coefficient: float, density: float, lateral_area: float, length: float) -> float:
    """``c = 1/2 C rho A_L L`` (moment per speed squared)."""
    return 0.5 * drag_coefficient * density * lateral_area * length


def current_force_coefficient(drag_coefficient: float, density: float, length: float, draft: float) -> float:
    """``c = 1/2 C rho L T``."""
    return 0.5 * drag_coefficient * density * length * draft


def current_yaw_coefficient(drag_coefficient: float, density: float, length: float, draft: float) -> float:
    """``c = 1/2 C rho L^2 T``."""
    return 0.5 * drag_coefficient * density * length**2 * draft


def heading_force_coefficients(density: float, area: float, drag_coefficient: float,
                               heading_deg: float) -> tuple[float, float]:
    """``(1/2 rho A C cos(beta), 1/2 rho A C sin(beta))`` for heading ``beta`` in degrees."""
    q = 0.5 * density * area * drag_coefficient
    beta = math.radians(heading_deg)
    return q * math.cos(beta), q * math.sin(beta)


def lever_moment(force: float, point_height: float, axis_height: float) -> float:
    """Moment ``F (z_c - z_g)`` of a force at ``z_c`` about an axis at ``z_g``."""
    return force * (point_height - axis_height)


def offset_yaw_moment(force_x: float, force_y: float, offset: float) -> float:
    """Yaw moment of the resultant ``sqrt(F_x^2 + F_y^2)`` acting at ``offset`` from midships."""
    return math.sqrt(force_x**2 + force_y**2) * offset


def radii_of_gyration(beam: float, length: float, roll_ratio: float = 0.34,
                      pitch_ratio: float = 0.25, yaw_ratio: float = 0.26) -> tuple[float, float, float]:
    """Estimated ``(k_xx, k_yy, k_zz) = (a B, b L, c L)``."""
    return roll_ratio * beam, pitch_ratio * length, yaw_ratio * length


def mass_moment_of_inertia(mass: float, radius_of_gyration: float) -> float:
    """``I = k^2 m``."""
    return radius_of_gyration * radius_of_gyration * mass
