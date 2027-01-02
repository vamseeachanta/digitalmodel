"""Tensioner geometry, riser clearance and viscous damping in SI units."""

import math
from typing import Tuple

from digitalmodel.common import _screening as _checks
from digitalmodel.common._screening import at_limit, decimal_fraction


def riser_tensioner_stroke(
    length: float,
    delta_vert: float,
    delta_horiz: float,
) -> float:
    """Compute tensioner stroke required to accommodate riser displacement.

    s = sqrt((L - delta_vert)^2 + delta_horiz^2) - L

    The stroke accounts for both vertical (heave) and horizontal (offset)
    platform displacement components.

    Args:
        length: Nominal riser length from tensioner to wellhead [m].
        delta_vert: Vertical displacement (positive downward) [m].
        delta_horiz: Horizontal offset [m].

    Returns:
        Required tensioner stroke [m].

    Raises:
        ValueError: If length is non-positive.

    Reference: derived here from the geometry: the distance from the
    wellhead to the displaced tensioner, sqrt((L - dv)^2 + dh^2), minus the
    nominal length L, all in m.
    """
    length = _checks.require_positive("length", length)
    delta_vert = _checks.require_finite("delta_vert", delta_vert)
    delta_horiz = _checks.require_finite("delta_horiz", delta_horiz)
    # Rationalise the difference so a small extension survives subtraction.
    displaced = math.hypot(length - delta_vert, delta_horiz)
    return (delta_horiz**2 - delta_vert * (2 * length - delta_vert)) / (
        displaced + length
    )


def riser_interference_check(
    tensioned_riser_od: float,
    drilling_riser_od: float,
    centre_to_centre: float,
    min_gap: float = 0.0,
) -> Tuple[bool, float]:
    """Check whether tensioned and drilling risers maintain adequate separation.

    Computes the clear gap between riser outer surfaces:
        gap = centre_to_centre - (tensioned_riser_od / 2) - (drilling_riser_od / 2)

    Args:
        tensioned_riser_od: Outer diameter of the tensioned production riser [m].
        drilling_riser_od: Outer diameter of the drilling riser [m].
        centre_to_centre: Centre-to-centre distance between risers [m].
        min_gap: Minimum acceptable clear gap [m]. Defaults to 0.0 (no contact).

    Returns:
        Tuple of (is_clear: bool, minimum_separation: float [m]).
        is_clear is True when gap > min_gap.

    Raises:
        ValueError: If either diameter is non-positive, the distance or gap
            requirement is negative, or any input is non-finite.

    Reference: derived here from the geometry of two parallel circles: the
    clear gap is the centre distance minus both radii, in m.
    """
    _checks.require_non_negative("centre_to_centre", centre_to_centre)
    _checks.require_non_negative("min_gap", min_gap)
    if not (
        math.isfinite(tensioned_riser_od)
        and tensioned_riser_od > 0
        and math.isfinite(drilling_riser_od)
        and drilling_riser_od > 0
    ):
        raise ValueError(
            "outer diameter must be positive and finite, "
            f"got tensioned_riser_od={tensioned_riser_od}, "
            f"drilling_riser_od={drilling_riser_od}"
        )
    # Compare the supplied decimals exactly. Subtracting two binary radii
    # in sequence can turn contact into clearance or depend on riser order.
    d1, d2, spacing, required = (
        decimal_fraction(x)
        for x in (tensioned_riser_od, drilling_riser_od, centre_to_centre, min_gap)
    )
    separation = spacing - (d1 + d2) / 2
    return separation > required, at_limit(separation, min_gap)


def critical_damping_ratio(
    C: float,
    K: float,
    M: float,
) -> float:
    """Compute the critical damping ratio for a TLP hull or riser system.

    zeta = C / (2 * sqrt(K * M))

    Args:
        C: Damping coefficient [N·s/m].
        K: Stiffness [N/m].
        M: Mass (including added mass) [kg].

    Returns:
        Critical damping ratio zeta (dimensionless).

    Raises:
        ValueError: If K or M are non-positive.

    Reference: derived here, the damping ratio of a linear single-degree-of-
    freedom oscillator, zeta = C / C_cr with C_cr = 2 * sqrt(K * M);
    (N·s/m) / sqrt(N/m * kg) is dimensionless.
    """
    K = _checks.require_positive("K", K)
    M = _checks.require_positive("M", M)
    C = _checks.require_non_negative("C", C)
    zeta = C / (2.0 * math.sqrt(K * M))
    return float(zeta)
