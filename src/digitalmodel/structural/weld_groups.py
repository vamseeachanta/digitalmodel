"""Fillet weld groups treated as lines: throat, group properties and stresses.

The weld is idealised as a line (zero width) whose properties per unit throat
are multiplied by the effective throat ``t`` to give throat area, section
modulus and polar moment:

    A = t * L_u,    Z = t * S_u,    J = t * J_u

Unit (line) properties follow Shigley's Mechanical Engineering Design
(Budynas and Nisbett, 9th ed., Tables 9-1 and 9-2) and the same table in
Khurmi and Gupta, A Textbook of Machine Design (Table 10.7). The stress
combinations are the elementary ones used with that method:

* direct (primary) shear ``tau_1 = P / A``;
* bending stress ``sigma_b = M / Z``;
* torsional (secondary) shear ``tau_2 = T r / J``;
* resultant of two shears at angle ``theta``:
  ``tau = sqrt(tau_1**2 + tau_2**2 + 2 tau_1 tau_2 cos(theta))``;
* maximum normal stress ``sigma_b/2 + sqrt(sigma_b**2 + 4 tau**2)/2`` and
  maximum shear stress ``sqrt(sigma_b**2 + 4 tau**2)/2`` (Mohr's circle).

The fillet throat defaults to ``0.707 * leg`` (AWS D1.1, equal-leg fillet);
pass ``factor=1/math.sqrt(2)`` for the exact value or another factor if a
reference uses one (for example 0.85 for a "reinforced" weld in Khurmi).

Any consistent units may be used (N and mm, or lbf and in).
"""

from __future__ import annotations

import math
from dataclasses import dataclass

from digitalmodel.common._screening import (
    require_finite,
    require_non_negative,
    require_positive,
)

AWS_FILLET_THROAT_FACTOR = 0.707


# --- throat, length, area -------------------------------------------------


def fillet_throat(leg: float, factor: float = AWS_FILLET_THROAT_FACTOR) -> float:
    """Effective throat of a fillet weld, ``factor * leg`` (default 0.707)."""
    leg = require_positive("leg", leg)
    factor = require_positive("factor", factor)
    return factor * leg


def effective_weld_length(length: float, end_allowance: float = 0.0) -> float:
    """Weld length plus an allowance for starts and stops.

    Some textbook methods (for example Khurmi and Gupta, sec. 10.12) add a
    fixed allowance, e.g. 12.5 mm, to the length needed for strength. Give it
    in the same unit as ``length``; the default adds nothing.
    """
    length = require_positive("length", length)
    end_allowance = require_non_negative("end_allowance", end_allowance)
    return length + end_allowance


def weld_throat_area(throat: float, length: float, count: int = 1) -> float:
    """Throat area of ``count`` identical welds: ``count * t * L``."""
    throat = require_positive("throat", throat)
    length = require_positive("length", length)
    count = require_positive("count", count)
    if not count.is_integer():
        raise ValueError("count must be a whole number")
    return count * throat * length


def required_weld_length(load: float, allowable_stress: float, throat: float) -> float:
    """Total weld length so that ``load / (t * L)`` equals the allowable stress."""
    allowable_stress = require_positive("allowable_stress", allowable_stress)
    throat = require_positive("throat", throat)
    load = require_non_negative("load", load)
    return load / (allowable_stress * throat)


def angle_weld_lengths(
    total_length: float, width: float, top_distance: float, bottom_distance: float
) -> tuple[float, float]:
    """Split the weld of an axially loaded angle so it is balanced about its centroid.

    For an angle of leg ``width`` whose centroidal axis lies ``top_distance``
    from the top weld and ``bottom_distance`` from the bottom weld (their sum
    equals ``width``), moments about the centroid give
    ``l_top = l * bottom_distance / width`` and
    ``l_bottom = l * top_distance / width`` (Khurmi and Gupta, sec. 10.15).

    Returns ``(l_top, l_bottom)``.
    """
    total_length = require_positive("total_length", total_length)
    width = require_positive("width", width)
    top_distance = require_non_negative("top_distance", top_distance)
    bottom_distance = require_non_negative("bottom_distance", bottom_distance)
    if not math.isclose(top_distance + bottom_distance, width):
        raise ValueError("top_distance and bottom_distance must sum to width")
    return (
        total_length * bottom_distance / width,
        total_length * top_distance / width,
    )


def weld_load_capacity(allowable_stress: float, throat: float, length: float, count: int = 1) -> float:
    """Load carried at a given throat stress: ``stress * count * t * L``."""
    allowable_stress = require_positive("allowable_stress", allowable_stress)
    return allowable_stress * weld_throat_area(throat, length, count)


# --- line (unit) properties ---------------------------------------------


@dataclass(frozen=True)
class WeldLineProperties:
    """Properties of a weld group treated as a line (per unit throat).

    ``length`` is the total line length (throat area per unit throat),
    ``x_bar``/``y_bar`` locate the centroid from the reference edge named in
    each constructor, ``unit_polar`` is J_u about the centroid, and
    ``unit_modulus_top``/``unit_modulus_bottom`` are S_u = I_u / c for
    bending about the horizontal centroidal axis at the top and bottom
    extreme fibres (equal for symmetric groups).
    """

    length: float
    x_bar: float
    y_bar: float
    unit_polar: float
    unit_modulus_top: float
    unit_modulus_bottom: float

    def __post_init__(self) -> None:
        for name in ("length", "unit_polar", "unit_modulus_top", "unit_modulus_bottom"):
            object.__setattr__(self, name, require_positive(name, getattr(self, name)))
        for name in ("x_bar", "y_bar"):
            object.__setattr__(self, name, require_finite(name, getattr(self, name)))

    def area(self, throat: float) -> float:
        throat = require_positive("throat", throat)
        return throat * self.length

    def polar_moment(self, throat: float) -> float:
        throat = require_positive("throat", throat)
        return throat * self.unit_polar

    def section_modulus(self, throat: float, fibre: str = "top") -> float:
        throat = require_positive("throat", throat)
        if fibre == "top":
            return throat * self.unit_modulus_top
        if fibre == "bottom":
            return throat * self.unit_modulus_bottom
        raise ValueError("fibre must be 'top' or 'bottom'")


def single_line(d: float) -> WeldLineProperties:
    """One straight weld of length ``d`` (vertical), loaded in its plane.

    L_u = d, J_u = d**3/12, S_u = d**2/6 (Shigley Tables 9-1/9-2, case 1).
    Centroid at mid-length (x_bar = 0, y_bar = d/2 from the bottom end).
    """
    d = require_positive("d", d)
    s = d * d / 6.0
    return WeldLineProperties(d, 0.0, d / 2.0, d**3 / 12.0, s, s)


def two_vertical_lines(b: float, d: float) -> WeldLineProperties:
    """Two parallel vertical welds of length ``d`` a distance ``b`` apart.

    L_u = 2d, J_u = d (3 b**2 + d**2) / 6, S_u = d**2 / 3 (bending about the
    horizontal axis). Centroid midway, x_bar = b/2 from either weld.
    ``b = 0`` gives two coincident welds (both sides of one plate).
    """
    d = require_positive("d", d)
    b = require_non_negative("b", b)
    s = d * d / 3.0
    return WeldLineProperties(2.0 * d, b / 2.0, d / 2.0, d * (3.0 * b * b + d * d) / 6.0, s, s)


def two_horizontal_lines(b: float, d: float) -> WeldLineProperties:
    """Two parallel horizontal welds of length ``b`` a distance ``d`` apart.

    L_u = 2b, J_u = b (b**2 + 3 d**2) / 6, S_u = b d (bending about the
    horizontal axis). Centroid midway, x_bar = b/2 from either end.
    """
    b = require_positive("b", b)
    d = require_positive("d", d)
    s = b * d
    return WeldLineProperties(2.0 * b, b / 2.0, d / 2.0, b * (b * b + 3.0 * d * d) / 6.0, s, s)


def c_shape(b: float, d: float) -> WeldLineProperties:
    """Two horizontal welds of length ``b`` joined by one vertical weld ``d``.

    L_u = 2b + d, x_bar = b**2 / (2b + d) from the vertical weld,
    J_u = (2b + d)**3 / 12 - b**2 (b + d)**2 / (2b + d),
    S_u = b d + d**2 / 6 (Shigley Tables 9-1/9-2).
    """
    b = require_positive("b", b)
    d = require_positive("d", d)
    n = 2.0 * b + d
    s = b * d + d * d / 6.0
    return WeldLineProperties(
        n, b * b / n, d / 2.0, n**3 / 12.0 - b * b * (b + d) ** 2 / n, s, s
    )


def l_shape(b: float, d: float) -> WeldLineProperties:
    """One horizontal weld ``b`` (at the top) and one vertical weld ``d``.

    L_u = b + d, x_bar = b**2 / (2 (b + d)) from the vertical weld,
    y_bar = d**2 / (2 (b + d)) from the horizontal weld,
    J_u = ((b + d)**4 - 6 b**2 d**2) / (12 (b + d)),
    S_u = (4 b d + d**2) / 6 at the top fibre and
    d**2 (4 b + d) / (6 (2 b + d)) at the bottom fibre (Shigley Tables 9-1/9-2).
    """
    b = require_positive("b", b)
    d = require_positive("d", d)
    s = b + d
    return WeldLineProperties(
        s,
        b * b / (2.0 * s),
        d * d / (2.0 * s),
        (s**4 - 6.0 * b * b * d * d) / (12.0 * s),
        (4.0 * b * d + d * d) / 6.0,
        d * d * (4.0 * b + d) / (6.0 * (2.0 * b + d)),
    )


def box(b: float, d: float) -> WeldLineProperties:
    """Rectangle of welds, width ``b`` and depth ``d``.

    L_u = 2 (b + d), J_u = (b + d)**3 / 6, S_u = b d + d**2 / 3.
    """
    b = require_positive("b", b)
    d = require_positive("d", d)
    s = b * d + d * d / 3.0
    return WeldLineProperties(2.0 * (b + d), b / 2.0, d / 2.0, (b + d) ** 3 / 6.0, s, s)


def circle(d: float) -> WeldLineProperties:
    """Circular weld of diameter ``d``: L_u = pi d, J_u = pi d**3 / 4, S_u = pi d**2 / 4."""
    d = require_positive("d", d)
    s = math.pi * d * d / 4.0
    return WeldLineProperties(math.pi * d, d / 2.0, d / 2.0, math.pi * d**3 / 4.0, s, s)


# --- stresses -------------------------------------------------------------


def direct_stress(force: float, area: float) -> float:
    """Primary (direct) stress ``P / A`` on the weld throat."""
    area = require_positive("area", area)
    force = require_finite("force", force)
    return force / area


def bending_stress(moment: float, section_modulus: float) -> float:
    """Bending stress ``M / Z`` on the weld throat."""
    section_modulus = require_positive("section_modulus", section_modulus)
    moment = require_finite("moment", moment)
    return moment / section_modulus


def torsional_shear(torque: float, radius: float, polar_moment: float) -> float:
    """Secondary (torsional) shear ``T r / J`` at distance ``r`` from the centroid."""
    polar_moment = require_positive("polar_moment", polar_moment)
    torque = require_finite("torque", torque)
    radius = require_non_negative("radius", radius)
    return torque * radius / polar_moment


def couple_shear_two_welds(torque: float, spacing: float, throat: float, length: float) -> float:
    """Shear in two short welds a distance ``spacing`` apart that resist a torque.

    The torque is carried as a couple of forces ``T / spacing``; each weld of
    throat ``t`` and length ``L`` then sees ``T / (spacing * t * L)``. Valid
    when the weld length is small compared with the spacing.
    """
    spacing = require_positive("spacing", spacing)
    torque = require_finite("torque", torque)
    return torque / (spacing * weld_throat_area(throat, length))


def radius_and_cosine(dx: float, dy: float) -> tuple[float, float]:
    """Distance ``r`` from the centroid to a weld point and ``cos(theta) = dx / r``.

    With a vertical direct shear and ``dx`` the horizontal offset of the point,
    ``theta`` is the angle between the direct shear and the torsional shear
    (which acts perpendicular to the radius).
    """
    dx = require_finite("dx", dx)
    dy = require_finite("dy", dy)
    r = math.hypot(dx, dy)
    r = require_positive("r", r)
    return r, dx / r


def resultant_shear(primary: float, secondary: float, cos_theta: float) -> float:
    """Vector sum of two shear stresses at angle theta (law of cosines)."""
    primary = require_finite("primary", primary)
    secondary = require_finite("secondary", secondary)
    cos_theta = require_finite("cos_theta", cos_theta)
    if not -1.0 <= cos_theta <= 1.0:
        raise ValueError("cos_theta must lie in [-1, 1]")
    # Resolve along the angle bisector and its perpendicular to avoid
    # subtracting nearly equal squares when the shears cancel.
    return math.hypot(
        (primary + secondary) * math.sqrt((1.0 + cos_theta) / 2.0),
        (primary - secondary) * math.sqrt((1.0 - cos_theta) / 2.0),
    )


def max_normal_stress(normal: float, shear: float) -> float:
    """Maximum principal stress ``sigma/2 + sqrt(sigma**2 + 4 tau**2)/2``."""
    normal = require_finite("normal", normal)
    shear = require_finite("shear", shear)
    radius = math.hypot(normal / 2.0, shear)
    if normal < 0:
        # Rationalize the difference when compression dominates.
        return shear * (shear / (radius - normal / 2.0))
    return normal / 2.0 + radius


def max_shear_stress(normal: float, shear: float) -> float:
    """Maximum shear stress ``sqrt(sigma**2 + 4 tau**2)/2``."""
    normal = require_finite("normal", normal)
    shear = require_finite("shear", shear)
    return math.sqrt(normal**2 + 4.0 * shear**2) / 2.0


def factor_of_safety(strength: float, stress: float) -> float:
    """Strength for the applied load direction divided by stress magnitude."""
    strength = require_positive("strength", strength)
    stress = require_finite("stress", stress)
    if stress == 0.0:
        raise ValueError("stress must be non-zero")
    return strength / abs(stress)

