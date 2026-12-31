"""Rudder area, rudder force and the yaw moment it gives, in a simple empirical textbook form.

Ship Design and Performance for Masters and Mates (2004),
ch. 9 (rudder forces): the force along the ship's centreline from a rudder of
area ``A_R`` at inflow speed ``V`` is ``F = beta A_R V^2 C_r`` (``beta``
in N s^2/m^4, about 580 in sea water; ``C_r`` a rudder constant, e.g. a
propeller-side factor), the force normal to the rudder plane is
``F_n = F sin(alpha)`` and its transverse (sway) component
``F_t = F_n cos(alpha) = F sin(alpha) cos(alpha)``. A yaw moment follows as a
force times its lever from the pivot point.

Rudder area estimate (same textbook; also a common rule-of-thumb form):
``A_R = (K/100) L_pp d`` with ``K`` about 1.7 % for tankers and bulk carriers.

A rudder outline made of simple pieces (rectangles, triangles) has total area
``sum(A_i)`` and centroid ``sum(A_i x_i) / sum(A_i)``.

Inflow speed with a current: ``V = 0.51444 (V_s - V_c cos(theta))`` m/s for
speeds in knots and ``theta`` the angle between the current direction and the
heading (head current at ``theta = 180`` deg adds to the speed through water).

Source status: the 1.7 % area ratio and ``beta = 580`` are textbook values
taken as the source workbook gave them; the publisher text and edition were
not verified. Both are parameters.
"""

from __future__ import annotations

import math
from collections.abc import Sequence

from digitalmodel.common.validate import finite_values

__all__ = [
    "KNOT",
    "rudder_area_estimate",
    "composite_area_centroid",
    "speed_through_water",
    "rudder_force",
    "rudder_normal_force",
    "rudder_transverse_force",
    "yaw_moment",
]

KNOT = 0.51444  # m/s per knot, as used in the reference


def rudder_area_estimate(k_percent: float, lpp: float, draft: float) -> float:
    """Rudder area ``(K/100) L_pp d``."""
    for name, value in (("k_percent", k_percent), ("lpp", lpp), ("draft", draft)):
        if not (math.isfinite(value) and value > 0.0):
            raise ValueError(f"{name} must be finite and > 0")
    return k_percent / 100.0 * lpp * draft


def composite_area_centroid(areas: Sequence[float], centroids: Sequence[float]) -> tuple[float, float]:
    """Total area and area-weighted centroid of pieces ``(A_i, x_i)``."""
    if len(areas) != len(centroids) or not areas:
        raise ValueError("areas and centroids must be non-empty and of equal length")
    total = math.fsum(areas)
    if total == 0.0:
        raise ValueError("total area is zero")
    return total, math.fsum(a * x for a, x in zip(areas, centroids)) / total


def speed_through_water(ship_speed_knots: float, current_speed_knots: float,
                        current_angle_deg: float, knot: float = KNOT) -> float:
    """``knot * (V_s - V_c cos(theta))`` in m/s, from speeds in knots and an angle in degrees."""
    return knot * (ship_speed_knots - current_speed_knots * math.cos(math.radians(current_angle_deg)))


def rudder_force(beta: float, area: float, speed: float, rudder_constant: float = 1.0) -> float:
    """Force along the centreline ``beta A_R V^2 C_r``.

    Units: ``beta`` in N s^2/m^4, ``area`` in m^2 and ``speed`` in m/s give N. A speed in
    knots must first go through :func:`speed_through_water`: 5 m/s gives 435,000 N at
    beta 580 and 30 m^2, while 5 kn (2.5722 m/s) gives 115,122.10 N.
    """
    beta, area, speed, rudder_constant = finite_values(
        "rudder operands", (beta, area, speed, rudder_constant))
    if area < 0.0 or beta < 0.0:
        raise ValueError("beta and area must be >= 0")
    return beta * area * speed**2 * rudder_constant


def rudder_normal_force(force: float, rudder_angle_deg: float) -> float:
    """Force normal to the rudder plane ``F sin(alpha)``."""
    return force * math.sin(math.radians(rudder_angle_deg))


def rudder_transverse_force(force: float, rudder_angle_deg: float) -> float:
    """Transverse (sway) force ``F sin(alpha) cos(alpha)``."""
    a = math.radians(rudder_angle_deg)
    return force * math.sin(a) * math.cos(a)


def yaw_moment(force: float, lever: float) -> float:
    """Yaw moment ``force * lever`` about the pivot point."""
    force, lever = finite_values("moment operands", (force, lever))
    return force * lever
