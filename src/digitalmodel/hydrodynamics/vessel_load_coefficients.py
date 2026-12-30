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
* the moment of a force about an axis at lever ``z_c - z_g``, and the signed
  yaw moment ``N = x F_y - y F_x`` of a horizontal force applied at
  ``(x, y)`` from midships (axes: ``x`` forward, ``y`` to port, ``z`` up;
  ``N`` positive bow to port, anticlockwise seen from above).

Mass radii of gyration are estimated from main dimensions, with ``B`` the
moulded beam and ``L`` the length between perpendiculars. Typical ranges for
ship-shaped hulls are ``k_xx`` about 0.30 to 0.40 B and ``k_yy``, ``k_zz``
about 0.22 to 0.28 L (Journee and Massie, *Offshore Hydromechanics*, TU Delft,
2001, Sec. 8.2, p. 8-2). The defaults 0.34 B, 0.25 L and 0.26 L are mid-range screening
values, not vessel data; replace them with the vessel's mass distribution
when it is known. The mass moment of inertia is ``I = m k^2``.

Any consistent units may be used.
"""

from __future__ import annotations

import math

from digitalmodel.common.validate import finite, positive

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
    return 0.5 * finite("drag_coefficient", drag_coefficient) * positive("density", density) * positive("area", area)


def wind_yaw_coefficient(drag_coefficient: float, density: float, lateral_area: float, length: float) -> float:
    """``c = 1/2 C rho A_L L`` (moment per speed squared)."""
    return force_coefficient(drag_coefficient, density, lateral_area) * positive("length", length)


def current_force_coefficient(drag_coefficient: float, density: float, length: float, draft: float) -> float:
    """``c = 1/2 C rho L T``."""
    area = positive("length", length) * positive("draft", draft)
    return force_coefficient(drag_coefficient, density, area)


def current_yaw_coefficient(drag_coefficient: float, density: float, length: float, draft: float) -> float:
    """``c = 1/2 C rho L^2 T``."""
    return current_force_coefficient(drag_coefficient, density, length, draft) * length


def heading_force_coefficients(density: float, area: float, drag_coefficient: float,
                               heading_deg: float) -> tuple[float, float]:
    """``(1/2 rho A C cos(beta), 1/2 rho A C sin(beta))`` for heading ``beta`` in degrees."""
    q = force_coefficient(drag_coefficient, density, area)
    beta = math.radians(finite("heading_deg", heading_deg))
    return q * math.cos(beta), q * math.sin(beta)


def lever_moment(force: float, point_height: float, axis_height: float) -> float:
    """Moment ``F (z_c - z_g)`` of a force at ``z_c`` about an axis at ``z_g``."""
    lever = finite("point_height", point_height) - finite("axis_height", axis_height)
    return finite("force", force) * lever


def offset_yaw_moment(force_x: float, force_y: float, longitudinal_offset: float,
                      transverse_offset: float = 0.0) -> float:
    """Signed yaw moment ``N = x F_y - y F_x`` about midships.

    ``(force_x, force_y)`` is the horizontal force (``x`` forward, ``y`` to
    port) applied at ``longitudinal_offset`` ``x`` forward of midships and
    ``transverse_offset`` ``y`` to port of the centreline. Positive ``N`` turns
    the bow to port. A force along the line through midships gives zero.
    """
    x = finite("longitudinal_offset", longitudinal_offset)
    y = finite("transverse_offset", transverse_offset)
    return x * finite("force_y", force_y) - y * finite("force_x", force_x)


def radii_of_gyration(beam: float, length: float, roll_ratio: float = 0.34,
                      pitch_ratio: float = 0.25, yaw_ratio: float = 0.26) -> tuple[float, float, float]:
    """Estimated ``(k_xx, k_yy, k_zz) = (a B, b L, c L)``."""
    length = positive("length", length)
    return (positive("roll_ratio", roll_ratio) * positive("beam", beam),
            positive("pitch_ratio", pitch_ratio) * length,
            positive("yaw_ratio", yaw_ratio) * length)


def mass_moment_of_inertia(mass: float, radius_of_gyration: float) -> float:
    """``I = k^2 m``."""
    return positive("radius_of_gyration", radius_of_gyration)**2 * positive("mass", mass)
