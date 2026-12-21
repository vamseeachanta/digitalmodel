"""Area equivalence, shielding and spacing of parallel risers."""
# ABOUTME: Covers equivalent diameter, de-equivalencing, shadow factor, and spacing.

import math

from digitalmodel.common import _screening as _checks
from digitalmodel.common._screening import decimal_fraction


def equivalent_diameter(n: int, diameter: float) -> float:
    """Compute the equivalent hydrodynamic diameter for a bundle of n risers.

    Equate the total circular area to that of one cylinder.
        D_eq = sqrt(n) * D

    Args:
        n: Number of risers in the array (positive integer).
        diameter: Individual riser outer diameter (m).

    Returns:
        Equivalent array diameter (m).

    Raises:
        ValueError: If n is not a positive integer or diameter is not positive.

    Reference: area equivalence. D_eq = sqrt(n) * D
    is the diameter of one cylinder with the cross-section area of n risers
    of diameter D (n * pi * D² / 4 = pi * D_eq² / 4), in m.
    """
    if not isinstance(n, int) or n < 1:
        raise ValueError(f"n must be a positive integer, got {n!r}")
    _checks.require_positive("diameter", diameter)
    return math.sqrt(n) * diameter


def de_equivalencing_factor(n: int) -> float:
    """Compute the load de-equivalencing factor from array to individual riser.

    When an array of n risers is represented by a single equivalent riser,
    the equivalent load must be divided back among individual risers using:
        factor = 1 / sqrt(n)

    Args:
        n: Number of risers in the array (positive integer).

    Returns:
        De-equivalencing factor (dimensionless, 0 < factor <= 1).

    Raises:
        ValueError: If n is not a positive integer.

    Reference: area equivalence. The factor is the
    inverse of the sqrt(n) of :func:`equivalent_diameter`.
    """
    if not isinstance(n, int) or n < 1:
        raise ValueError(f"n must be a positive integer, got {n!r}")
    return 1.0 / math.sqrt(n)


def hydrodynamic_shadow_factor(spacing_ratio: float) -> float:
    """Compute the hydrodynamic shadow factor between parallel risers in current.

    The downstream riser is partially shielded by the upstream riser. The
    shadow factor (0 to 1) scales the effective drag on the downstream riser:
        - factor = 1.0 : no shielding (large spacing or reference riser)
        - factor < 1.0 : partial shielding from upstream riser

    Uses the empirical exponential decay model:
        shadow = 1 - exp(-alpha * (s/D - 1))
    with alpha = 0.55.

    Reference: calibration of the inherited coefficient is not established.

    Args:
        spacing_ratio: Centre-to-centre spacing normalised by diameter (s/D),
            a dimensionless ratio.

    Returns:
        Shadow factor, dimensionless (0 <= factor <= 1.0; 0 for s/D <= 1).

    Raises:
        ValueError: If spacing_ratio is not positive and finite, or is
            missing; NaN is refused (assetutilities #319).
    """
    _checks.require_positive("spacing_ratio", spacing_ratio)
    ALPHA = 0.55
    factor = 1.0 - math.exp(-ALPHA * (spacing_ratio - 1.0))
    return max(0.0, min(1.0, factor))


def check_minimum_spacing(
    centre_to_centre: float,
    diameter: float,
    min_multiplier: float = 3.0,
) -> bool:
    """Check whether the riser centre-to-centre spacing meets the minimum requirement.

    The default screening distance is three diameters.

    Args:
        centre_to_centre: Measured spacing between riser centrelines (m).
        diameter: Riser outer diameter (m).
        min_multiplier: Required minimum spacing as a multiple of D, a
            dimensionless ratio (default 3.0). Positive and finite
            (assetutilities #323).

    Returns:
        True if the spacing exceeds the minimum requirement, False otherwise.

    Raises:
        ValueError: If diameter, centre_to_centre or min_multiplier is not
            positive and finite (assetutilities #323); the message names the argument.

    Reference: source for the 3D default not established.
    """
    _checks.require_positive("diameter", diameter)
    _checks.require_positive("centre_to_centre", centre_to_centre)
    _checks.require_positive("min_multiplier", min_multiplier)
    # Preserve decimal equality (e.g. 3 * 0.3 = 0.9) without a tolerance
    # that would also discard a genuinely larger spacing.
    minimum_spacing = decimal_fraction(min_multiplier) * decimal_fraction(diameter)
    return decimal_fraction(centre_to_centre) > minimum_spacing
