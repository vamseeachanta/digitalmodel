"""Static catenary of a riser and the touchdown zone on an elastic seabed.

Simple (inextensible, zero bending stiffness) catenary from the hang-off down
to the touchdown point (TDP), plus a Hetenyi beam on an elastic (Winkler)
foundation for the pipe resting on the seabed beyond the TDP.

Catenary (Irvine, *Cable Structures*, MIT Press 1981, Ch. 1), with ``w`` the
submerged weight per unit length, ``H`` the horizontal tension (constant along
the span), ``a = H / w`` the catenary parameter and ``x`` measured
horizontally from the TDP, where the line is tangent to the seabed:

* height above the TDP ``y = a (cosh(x/a) - 1)``;
* arc length from the TDP ``s = a sinh(x/a)``;
* effective tension ``T = H + w y``;
* curvature ``kappa = (1/a) cosh(x/a) / (1 + sinh(x/a)^2)^(3/2)``.

With the hang-off at height ``y_A`` above the TDP and the line at angle
``alpha`` to the horizontal there, eliminating ``a`` gives

* horizontal distance to the TDP ``x_TDP = y_A cos(alpha) asinh(tan alpha) / (1 - cos alpha)``;
* suspended length ``S = y_A cos(alpha) tan(alpha) / (1 - cos alpha)``;
* ``H = w S / tan(alpha)`` and the top tension ``T_top = H / cos(alpha)``.

Seabed (Hetenyi, *Beams on Elastic Foundation*, Univ. of Michigan Press 1946):
with foundation modulus ``k`` (force per unit length per unit deflection) and
bending stiffness ``EI`` the characteristic ``lambda = (k / (4 EI))^(1/4)``.
For a moment ``M_0`` at the TDP decaying as
``M(xi) = M_0 exp(-lambda xi) cos(lambda xi)`` along the seabed distance
``xi``, the deflection is ``z(xi) = M_0 / (2 EI lambda^2) exp(-lambda xi) sin(lambda xi)``,
the shear at the TDP is ``-lambda M_0``, the extreme reverse moment occurs at
``xi = 3 pi / (4 lambda)`` and the extreme deflection at ``xi = pi / (4 lambda)``.

These are screening relations. They ignore bending stiffness in the suspended
span, axial stretch, current and dynamics. Bending moments use the sign
convention ``M = -EI kappa``. Any consistent units may be used.
"""

from __future__ import annotations

import math

__all__ = [
    "catenary_span_to_touchdown",
    "catenary_length_to_touchdown",
    "length_minus_span_ratio",
    "top_angle_from_length_ratio",
    "catenary_horizontal_tension",
    "catenary_top_tension",
    "catenary_height",
    "catenary_arc_length",
    "catenary_effective_tension",
    "catenary_curvature",
    "catenary_bending_moment",
    "touchdown_moment",
    "hydrostatic_pressure",
    "winkler_characteristic",
    "seabed_moment",
    "seabed_deflection",
    "touchdown_shear",
    "reverse_moment_distance",
    "max_reverse_moment",
    "max_seabed_deflection",
    "bending_stress",
]


def _check_angle(top_angle: float) -> None:
    if not (0.0 < top_angle < math.pi / 2.0):
        raise ValueError("top angle to the horizontal must be in (0, pi/2) rad")


def _positive(**values: float) -> None:
    for name, value in values.items():
        if not (math.isfinite(value) and value > 0.0):
            raise ValueError(f"{name} must be finite and positive, got {value}")


def catenary_span_to_touchdown(height: float, top_angle: float) -> float:
    """Horizontal distance from the hang-off to the TDP.

    ``x_TDP = y_A cos(alpha) asinh(tan alpha) / (1 - cos alpha)``, with
    ``alpha`` the angle of the line to the horizontal at the hang-off [rad].
    """
    _positive(height=height)
    _check_angle(top_angle)
    c = math.cos(top_angle)
    return height * c * math.asinh(math.tan(top_angle)) / (1.0 - c)


def catenary_length_to_touchdown(height: float, top_angle: float) -> float:
    """Suspended length from the hang-off to the TDP.

    ``S = y_A cos(alpha) tan(alpha) / (1 - cos alpha)``.
    """
    _positive(height=height)
    _check_angle(top_angle)
    c = math.cos(top_angle)
    return height * c * math.tan(top_angle) / (1.0 - c)


def length_minus_span_ratio(top_angle: float) -> float:
    """``(S - x_TDP) / y_A`` as a function of the top angle alone.

    ``cos(alpha) (tan(alpha) - asinh(tan alpha)) / (1 - cos alpha)``. It rises
    monotonically from 0 to 1 as ``alpha`` goes from 0 to pi/2, so a known
    suspended length and a horizontal vessel offset ``dx`` toward the TDP
    (``(S - x_TDP + dx) / y_A``) give the new top angle.
    """
    _check_angle(top_angle)
    c = math.cos(top_angle)
    t = math.tan(top_angle)
    return c * (t - math.asinh(t)) / (1.0 - c)


def top_angle_from_length_ratio(ratio: float, tol: float = 1e-14) -> float:
    """Invert :func:`length_minus_span_ratio` for the top angle [rad] by bisection."""
    _positive(ratio=ratio)
    if ratio >= 1.0:
        raise ValueError("ratio must be below 1 for a simple catenary")
    lo, hi = 1e-6, math.pi / 2.0 - 1e-12
    for _ in range(200):
        mid = 0.5 * (lo + hi)
        if length_minus_span_ratio(mid) < ratio:
            lo = mid
        else:
            hi = mid
        if hi - lo < tol:
            break
    return 0.5 * (lo + hi)


def catenary_horizontal_tension(submerged_weight: float, length: float, top_angle: float) -> float:
    """Horizontal tension ``H = w S / tan(alpha)``."""
    _positive(submerged_weight=submerged_weight, length=length)
    _check_angle(top_angle)
    return submerged_weight * length / math.tan(top_angle)


def catenary_top_tension(horizontal_tension: float, top_angle: float) -> float:
    """Top effective tension ``T_top = H / cos(alpha)``."""
    _check_angle(top_angle)
    return horizontal_tension / math.cos(top_angle)


def catenary_height(horizontal_tension: float, submerged_weight: float, x: float) -> float:
    """Height above the TDP ``y = a (cosh(x/a) - 1)``, ``a = H / w``."""
    _positive(horizontal_tension=horizontal_tension, submerged_weight=submerged_weight)
    a = horizontal_tension / submerged_weight
    return a * (math.cosh(x / a) - 1.0)


def catenary_arc_length(horizontal_tension: float, submerged_weight: float, x: float) -> float:
    """Arc length from the TDP ``s = a sinh(x/a)``."""
    _positive(horizontal_tension=horizontal_tension, submerged_weight=submerged_weight)
    a = horizontal_tension / submerged_weight
    return a * math.sinh(x / a)


def catenary_effective_tension(horizontal_tension: float, submerged_weight: float, height: float) -> float:
    """Effective tension at height ``y`` above the TDP, ``T = H + w y``."""
    return horizontal_tension + submerged_weight * height


def catenary_curvature(horizontal_tension: float, submerged_weight: float, x: float) -> float:
    """Curvature ``kappa = (1/a) cosh(x/a) / (1 + sinh(x/a)^2)^(3/2)``."""
    _positive(horizontal_tension=horizontal_tension, submerged_weight=submerged_weight)
    a = horizontal_tension / submerged_weight
    return (1.0 / a) * math.cosh(x / a) / (1.0 + math.sinh(x / a) ** 2) ** 1.5


def catenary_bending_moment(bending_stiffness: float, horizontal_tension: float,
                            submerged_weight: float, x: float) -> float:
    """Bending moment implied by the catenary shape, ``M = -EI kappa``."""
    return -bending_stiffness * catenary_curvature(horizontal_tension, submerged_weight, x)


def touchdown_moment(bending_stiffness: float, horizontal_tension: float, submerged_weight: float) -> float:
    """Moment at the TDP, ``M_TDP = -EI w / H`` (the catenary curvature at ``x = 0``)."""
    _positive(horizontal_tension=horizontal_tension)
    return -bending_stiffness * submerged_weight / horizontal_tension


def hydrostatic_pressure(density: float, head: float, gravity: float = 9.81) -> float:
    """Hydrostatic pressure ``p = rho g h``."""
    return density * gravity * head


def winkler_characteristic(foundation_modulus: float, bending_stiffness: float) -> float:
    """Hetenyi characteristic ``lambda = (k / (4 EI))^(1/4)`` [1/length]."""
    _positive(foundation_modulus=foundation_modulus, bending_stiffness=bending_stiffness)
    return (foundation_modulus / (4.0 * bending_stiffness)) ** 0.25


def seabed_moment(touchdown_moment: float, lam: float, xi: float) -> float:
    """Moment on the seabed ``M(xi) = M_0 exp(-lambda xi) cos(lambda xi)``."""
    return touchdown_moment * math.exp(-lam * xi) * math.cos(lam * xi)


def seabed_deflection(touchdown_moment: float, bending_stiffness: float, lam: float, xi: float) -> float:
    """Deflection ``z(xi) = M_0 / (2 EI lambda^2) exp(-lambda xi) sin(lambda xi)``."""
    return (touchdown_moment / (2.0 * bending_stiffness * lam**2)
            * math.exp(-lam * xi) * math.sin(lam * xi))


def touchdown_shear(touchdown_moment: float, lam: float) -> float:
    """Shear at the TDP, ``V_0 = -lambda M_0``."""
    return -lam * touchdown_moment


def reverse_moment_distance(lam: float) -> float:
    """Seabed distance of the extreme reverse moment, ``3 pi / (4 lambda)``."""
    _positive(lam=lam)
    return 3.0 * math.pi / (4.0 * lam)


def max_reverse_moment(touchdown_moment: float) -> float:
    """Extreme reverse moment ``M_0 exp(-3 pi/4) cos(3 pi/4)`` (about ``-0.0670 M_0``)."""
    u = 3.0 * math.pi / 4.0
    return touchdown_moment * math.exp(-u) * math.cos(u)


def max_seabed_deflection(touchdown_moment: float, bending_stiffness: float, lam: float) -> float:
    """Extreme deflection, at ``xi = pi / (4 lambda)``: about ``0.1612 M_0 / (EI lambda^2)``."""
    return seabed_deflection(touchdown_moment, bending_stiffness, lam, math.pi / (4.0 * lam))


def bending_stress(moment: float, outer_diameter: float, second_moment: float) -> float:
    """Extreme-fibre bending stress ``sigma_b = M D / (2 I)``."""
    _positive(second_moment=second_moment)
    return moment * outer_diameter / (2.0 * second_moment)
