"""Plane stress state at a point: stress transformation and Mohr's circle.

Screening engine of the Deckhand MCP tool ``plane_stress_state``
(vamseeachanta/aceengineer-website#649).

Method
------
In-plane stresses ``sigma_x``, ``sigma_y`` and ``tau_xy`` with the
through-thickness stresses zero (plane stress). For an element turned
counter-clockwise by ``theta`` from the x-axis, the transformation equations
(Lord et al., Sec. 12.2) give

    sigma_x' = c + d cos 2 theta + tau_xy sin 2 theta
    sigma_y' = c - d cos 2 theta - tau_xy sin 2 theta
    tau_x'y' = -d sin 2 theta + tau_xy cos 2 theta

with ``c = (sigma_x + sigma_y) / 2`` (Mohr centre) and
``d = (sigma_x - sigma_y) / 2``. The in-plane principal stresses and the
largest in-plane shear (Sec. 12.3, 12.4) are

    sigma_1,2 = c +/- R,    R = sqrt(d^2 + tau_xy^2),    tau_max,in-plane = R

and sigma_1 acts on the plane turned by
``theta_p = 0.5 atan2(2 tau_xy, sigma_x - sigma_y)``. With the third principal
stress zero (Sec. 12.5), the largest shear overall is
``max(|sigma_1 - sigma_2|, |sigma_1|, |sigma_2|) / 2``; it exceeds the
in-plane value when sigma_1 and sigma_2 have the same sign. Tresca equivalent
stress is twice the largest shear overall. Von Mises equivalent stress comes
from the existing
``VonMisesStressCalculator.calculate_from_principal_stresses`` with
(sigma_1, sigma_2, 0).

No code allowable is built in. When the caller gives an allowable stress, the
von Mises and Tresca utilisations are the equivalent stress over it.
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field
from fractions import Fraction

from digitalmodel.structural.stress.vm_stress import VonMisesStressCalculator

__all__ = ["PlaneStressResult", "plane_stress_state", "REFERENCES"]

REFERENCES = (
    "Lord, J.K., Richardson, A., Davison, S. and Dillard, D.A. Strength of "
    "Materials, Engineering LibreTexts (CC BY-NC-SA 4.0), Chapter 12 'Stress "
    "Transformation': Sec. 12.2 Stress Transformation Equations, Sec. 12.3 "
    "Principal Stresses and Max/Min Shear Stress, Sec. 12.4 Mohr's Circle, "
    "Sec. 12.5 Mohr's Circle in 3D and Absolute Maximum Shear Stress. "
    "https://eng.libretexts.org/Bookshelves/Mechanical_Engineering/"
    "Strength_of_Materials/12%3A_Stress_Transformation, retrieved 26 Dec 2026.",
)

THICK_WALL_WARNING = (
    "Plane stress assumes the through-thickness stress is small: it does not "
    "hold for thick walls, where the radial stress must be included."
)


@dataclass(frozen=True)
class PlaneStressResult:
    """Stresses at a point in plane stress (MPa, degrees)."""

    sigma_x_mpa: float
    sigma_y_mpa: float
    tau_xy_mpa: float
    angle_deg: float | None
    sigma_x_turned_mpa: float | None
    sigma_y_turned_mpa: float | None
    tau_turned_mpa: float | None
    mohr_centre_mpa: float
    mohr_radius_mpa: float
    sigma_1_mpa: float
    sigma_2_mpa: float
    principal_angle_deg: float
    max_in_plane_shear_mpa: float
    max_shear_overall_mpa: float
    von_mises_mpa: float
    tresca_mpa: float
    allowable_mpa: float | None
    von_mises_utilisation: float | None
    tresca_utilisation: float | None
    warnings: tuple[str, ...] = field(default_factory=tuple)
    method: str = "Plane stress transformation and Mohr's circle (closed form)"
    references: tuple[str, ...] = REFERENCES


def _finite(name: str, value: float) -> float:
    value = float(value)
    if not math.isfinite(value):
        raise ValueError(f"{name} must be a finite number, got {value!r}")
    return value


def plane_stress_state(
    sigma_x_mpa: float,
    sigma_y_mpa: float,
    tau_xy_mpa: float,
    angle_deg: float | None = None,
    allowable_mpa: float | None = None,
) -> PlaneStressResult:
    """Principal stresses, shear and equivalent stresses of a plane stress state.

    Args:
        sigma_x_mpa, sigma_y_mpa: normal stresses, tension positive [MPa].
        tau_xy_mpa: in-plane shear stress [MPa].
        angle_deg: optional counter-clockwise turn of the element from x [deg];
            the stresses on the turned element are returned.
        allowable_mpa: optional allowable stress supplied by the user [MPa].

    Raises:
        ValueError: non-finite input or an allowable that is not positive.
    """
    sx = _finite("sigma_x_mpa", sigma_x_mpa)
    sy = _finite("sigma_y_mpa", sigma_y_mpa)
    txy = _finite("tau_xy_mpa", tau_xy_mpa)
    theta_deg = None if angle_deg is None else _finite("angle_deg", angle_deg)
    allow = None
    if allowable_mpa is not None:
        allow = _finite("allowable_mpa", allowable_mpa)
        if allow <= 0.0:
            raise ValueError(f"allowable_mpa must be positive, got {allow!r}")

    centre = 0.5 * (sx + sy)
    half_diff = 0.5 * (sx - sy)
    radius = math.hypot(half_diff, txy)
    s1 = centre + radius
    s2 = centre - radius
    # Near cancellation, recover the small principal from the determinant
    # of the supplied floats. A tolerance on its sign would hide real loads.
    if centre and abs(abs(centre) - radius) <= 4 * math.ulp(radius):
        det = Fraction(sx) * Fraction(sy) - Fraction(txy) ** 2
        if centre > 0:
            s2 = float(det / Fraction(s1))
        else:
            s1 = float(det / Fraction(s2))
        if not det:
            radius = abs(centre)

    warnings = [THICK_WALL_WARNING]
    if radius == 0.0:
        theta_p = 0.0
        warnings.append(
            "Equal in-plane normal stresses and no shear: every direction is "
            "principal; principal_angle_deg is reported as 0."
        )
    else:
        theta_p = 0.5 * math.degrees(math.atan2(2.0 * txy, sx - sy))

    sx_t = sy_t = t_t = None
    if theta_deg is not None:
        two = math.radians(2.0 * theta_deg)
        c2, s2t = math.cos(two), math.sin(two)
        sx_t = centre + half_diff * c2 + txy * s2t
        sy_t = centre - half_diff * c2 - txy * s2t
        t_t = -half_diff * s2t + txy * c2

    tresca = max(abs(s1 - s2), abs(s1), abs(s2))
    max_shear = 0.5 * tresca
    if s1 * s2 > 0.0:
        warnings.append(
            "Both in-plane principal stresses have the same sign: the largest "
            "shear overall acts out of plane (with the zero through-thickness "
            "stress) and exceeds the largest in-plane shear."
        )
    von_mises = VonMisesStressCalculator.calculate_from_principal_stresses(s1, s2, 0.0)

    return PlaneStressResult(
        sigma_x_mpa=sx,
        sigma_y_mpa=sy,
        tau_xy_mpa=txy,
        angle_deg=theta_deg,
        sigma_x_turned_mpa=sx_t,
        sigma_y_turned_mpa=sy_t,
        tau_turned_mpa=t_t,
        mohr_centre_mpa=centre,
        mohr_radius_mpa=radius,
        sigma_1_mpa=s1,
        sigma_2_mpa=s2,
        principal_angle_deg=theta_p,
        max_in_plane_shear_mpa=radius,
        max_shear_overall_mpa=max_shear,
        von_mises_mpa=von_mises,
        tresca_mpa=tresca,
        allowable_mpa=allow,
        von_mises_utilisation=None if allow is None else von_mises / allow,
        tresca_utilisation=None if allow is None else tresca / allow,
        warnings=tuple(warnings),
    )
