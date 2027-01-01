"""Shared input checks and shear branches for the legacy plate scripts."""

from math import isfinite
from numbers import Real


def validate_plate(length, breadth, thickness, depth, fy, modulus, poisson,
                   sigma_x, sigma_y, shear, **factors):
    """Dimensions in ft, depth in m, stresses in ksi."""
    positive = dict(length=length, breadth=breadth, thickness=thickness,
                    fy=fy, modulus=modulus, **factors)
    values = dict(depth=depth, poisson=poisson, sigma_x=sigma_x, sigma_y=sigma_y,
                  shear=shear, **positive)
    for name, value in values.items():
        if isinstance(value, bool) or not isinstance(value, Real) or not isfinite(value):
            raise ValueError(f"{name} must be a finite real number")
        if name in positive and value <= 0:
            raise ValueError(f"{name} must be positive")
    if depth < 0:
        raise ValueError("depth must be nonnegative")
    if not -1 < poisson < .5:
        raise ValueError("poisson must be between -1 and 0.5")
    if breadth >= 2 * length:
        raise ValueError("breadth must be below twice length for a positive interaction exponent")


def shear_factors(slenderness):
    """Return separate reduction factors for pure and combined shear."""
    if slenderness <= 0.8:
        return 1.0, 1.0
    shear = 0.9/slenderness if slenderness > 1.2 else 1 - 0.625*(slenderness - 0.8)
    combined = 1/slenderness**2 if slenderness > 1.25 else 1 - 0.8*(slenderness - 0.8)
    return shear, combined
