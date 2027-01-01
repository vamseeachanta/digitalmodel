"""Pad-eye sling load and its components for a multi-leg lift.

Resultant sling load per pad eye for a lift on ``n`` sling legs, DNV 2.7-1
(Offshore Containers, June 2013), Section 4.2.3:

    RSL = 3 W / ((n - 1) cos v)

where ``W`` is the design weight (``R g``), ``v`` the sling angle from
vertical and ``n`` the number of legs (2 to 4; more legs are counted as 4,
because a statically indeterminate set may share load unevenly). One pad eye
is a different case (5 R g) and is not handled here. DNV 2.7-1 covers sling
angles up to 45 degrees from vertical, so ``resultant_sling_load`` rejects
larger angles.

The sling angle follows from the horizontal offsets ``dx`` and ``dz`` of the
pad eye from the hook and the sling length ``L``. These two functions are
plain geometry and accept any angle below 90 degrees:
``sin v = sqrt(dx**2 + dz**2) / L``. The force on the pad eye then has a
vertical component ``RSL cos v`` and a horizontal component ``RSL sin v``
split along ``dx`` and ``dz`` in proportion to the offsets.

Any consistent units may be used. Angles are in radians.
"""

from __future__ import annotations

import math
import numbers

import numpy as np

from digitalmodel.common.validate import finite, in_range, non_negative, positive

MAX_SLING_ANGLE = math.radians(45.0)
"""Largest sling angle from vertical covered by DNV 2.7-1 (June 2013), radians."""


def sling_angle_from_vertical(dx: float, dz: float, sling_length: float) -> float:
    """Sling angle from vertical, ``asin(sqrt(dx**2 + dz**2) / L)``, radians."""
    sling_length = positive("sling_length", sling_length)
    horizontal = math.hypot(finite("dx", dx), finite("dz", dz))
    if horizontal >= sling_length:
        raise ValueError("horizontal offset must be less than sling length")
    return math.asin(horizontal / sling_length)


def resultant_sling_load(weight: float, n_legs: int, angle: float) -> float:
    """DNV 2.7-1 (2013) Section 4.2.3 resultant sling load per pad eye.

    Accepted inputs:

    * ``weight``: a finite real number above zero (Python or NumPy).
    * ``n_legs``: an integer of at least 2 (Python ``int`` or a NumPy
      integer). Floats, even whole-valued ones such as ``3.0``, are refused.
    * ``angle``: a finite real number, from vertical in radians, in 0 to 45
      degrees.

    Booleans (``bool`` and ``numpy.bool_``), ``None``, text and NaN are
    refused for all three with ``TypeError`` or ``ValueError``.
    """
    for name, value in (("weight", weight), ("angle", angle)):
        if isinstance(value, (bool, np.bool_)) or not isinstance(value, numbers.Real):
            raise TypeError(f"{name} must be a real number, not {type(value).__name__}")
    if isinstance(n_legs, (bool, np.bool_, np.timedelta64)) or not isinstance(n_legs, numbers.Integral):
        raise TypeError(f"n_legs must be an integer, not {type(n_legs).__name__}")
    if not (math.isfinite(weight) and weight > 0.0):
        raise ValueError("weight must be finite and positive")
    if n_legs < 2:
        raise ValueError("n_legs must be at least 2 (one pad eye uses 5 R g)")
    if not (math.isfinite(angle) and 0.0 <= angle <= MAX_SLING_ANGLE + 1e-12):
        raise ValueError("angle must lie in [0, 45] degrees from vertical (DNV 2.7-1)")
    n = min(int(n_legs), 4)
    return 3.0 * weight / ((n - 1) * math.cos(angle))


def sling_force_components(load: float, angle: float, dx: float, dz: float) -> tuple[float, float, float]:
    """Components ``(F_x, F_vertical, F_z)`` of a sling load at ``angle`` from vertical.

    The horizontal part ``load sin(angle)`` is split along the offsets
    ``dx`` and ``dz`` of the pad eye from the hook.
    """
    load = non_negative("load", load)
    angle = in_range("angle", angle, 0, math.pi / 2, high_inclusive=False)
    dx, dz = finite("dx", dx), finite("dz", dz)
    horizontal = math.hypot(dx, dz)
    if (horizontal == 0) != (angle == 0):
        raise ValueError("angle must be zero exactly when both horizontal offsets are zero")
    vertical = load * math.cos(angle)
    if horizontal == 0.0:
        return 0.0, vertical, 0.0
    h = load * math.sin(angle)
    return h * dx / horizontal, vertical, h * dz / horizontal
