"""Pad-eye sling load and its components for a multi-leg lift.

Resultant sling load per pad eye for a lift on ``n`` sling legs, DNV 2.7-1
(Offshore Containers, June 2013), Section 4.2.3:

    RSL = 3 W / ((n - 1) cos v)

where ``W`` is the design weight (``R g``), ``v`` the sling angle from
vertical and ``n`` the number of legs (2 to 4; more legs are counted as 4,
because a statically indeterminate set may share load unevenly). One pad eye
is a different case (5 R g) and is not handled here.

The sling angle follows from the horizontal offsets ``dx`` and ``dz`` of the
pad eye from the hook and the sling length ``L``:
``sin v = sqrt(dx**2 + dz**2) / L``. The force on the pad eye then has a
vertical component ``RSL cos v`` and a horizontal component ``RSL sin v``
split along ``dx`` and ``dz`` in proportion to the offsets.

Any consistent units may be used. Angles are in radians.
"""

from __future__ import annotations

import math


def sling_angle_from_vertical(dx: float, dz: float, sling_length: float) -> float:
    """Sling angle from vertical, ``asin(sqrt(dx**2 + dz**2) / L)``, radians."""
    if not (math.isfinite(sling_length) and sling_length > 0.0):
        raise ValueError("sling_length must be finite and positive")
    horizontal = math.hypot(dx, dz)
    if horizontal > sling_length:
        raise ValueError("horizontal offset exceeds sling length")
    return math.asin(horizontal / sling_length)


def resultant_sling_load(weight: float, n_legs: int, angle: float) -> float:
    """DNV 2.7-1 (2013) Section 4.2.3 resultant sling load per pad eye."""
    if n_legs < 2:
        raise ValueError("n_legs must be at least 2 (one pad eye uses 5 R g)")
    if not 0.0 <= angle < math.pi / 2.0:
        raise ValueError("angle must lie in [0, pi/2)")
    n = min(n_legs, 4)
    return 3.0 * weight / ((n - 1) * math.cos(angle))


def sling_force_components(load: float, angle: float, dx: float, dz: float) -> tuple[float, float, float]:
    """Components ``(F_x, F_vertical, F_z)`` of a sling load at ``angle`` from vertical.

    The horizontal part ``load sin(angle)`` is split along the offsets
    ``dx`` and ``dz`` of the pad eye from the hook.
    """
    horizontal = math.hypot(dx, dz)
    vertical = load * math.cos(angle)
    if horizontal == 0.0:
        return 0.0, vertical, 0.0
    h = load * math.sin(angle)
    return h * dx / horizontal, vertical, h * dz / horizontal
