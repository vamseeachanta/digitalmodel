"""Plane stress state at a point: stress transformation and Mohr's circle.

Screening engine of the Deckhand MCP tool ``plane_stress_state``
(vamseeachanta/aceengineer-website#649).

Method
------
Plane stress with the through-thickness stress taken as zero
(sigma_z = tau_xz = tau_yz = 0). For normal stresses ``sigma_x``, ``sigma_y``
and in-plane shear ``tau_xy`` (positive on the positive x face in the positive
y direction), the element turned by the angle ``theta`` (counter-clockwise from
x) carries

    sigma_x' = c + d cos 2 theta + tau_xy sin 2 theta
    sigma_y' = c - d cos 2 theta - tau_xy sin 2 theta
    tau_x'y' = -d sin 2 theta + tau_xy cos 2 theta

with ``c = (sigma_x + sigma_y) / 2`` (Mohr's circle centre) and
``d = (sigma_x - sigma_y) / 2``. The circle radius ``R = sqrt(d^2 + tau_xy^2)``
gives the in-plane principal stresses ``c +/- R``, the largest in-plane shear
``R`` and the direction of sigma_1, ``theta_p = atan2(2 tau_xy, sigma_x - sigma_y) / 2``;
the planes of largest in-plane shear lie at ``theta_p - 45`` degrees (positive
shear) and ``theta_p + 45`` degrees.

These are the public-domain stress-transformation closed forms of elementary
mechanics of materials (for example Gere and Goodno, Mechanics of Materials,
chapter "Analysis of stress and strain", sections on plane stress, principal
stresses and Mohr's circle). Equation numbers are not cited here; the tests check
the expressions against hand values and against the transformation invariants
(sigma_x + sigma_y and sigma_x sigma_y - tau_xy^2).

Third principal and equivalent stresses
---------------------------------------
With the zero through-thickness stress as the third principal, the largest
shear overall is half the spread of (sigma_1, sigma_2, 0). It exceeds the
in-plane value when both in-plane principals have the same sign. Tresca is
twice the largest shear overall; von Mises is evaluated by
:meth:`VonMisesStressCalculator.calculate_from_principal_stresses` with the
third principal zero (no second von Mises implementation here).

No code allowable is built in: utilisation is reported only against an
allowable the caller supplies.
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field

from .vm_stress import VonMisesStressCalculator

__all__ = [
    "PlaneStressResult",
    "plane_stress_state",
    "transform_plane_stress",
]

REFERENCES = (
    "Gere, J.M. and Goodno, B.J. Mechanics of Materials, Cengage Learning: "
    "chapter 'Analysis of stress and strain' (plane stress, principal stresses "
    "and maximum shear stresses, Mohr's circle).",
)

THIN_WALL_WARNING = (
    "Plane stress assumes the through-wall stress is small against the in-plane "
    "stresses; it does not hold for thick walls (for example radial stress near "
    "the bore of a thick-walled pipe under high pressure)."
)

SAME_SIGN_WARNING = (
    "Both in-plane principal stresses have the same sign: the largest shear "
    "overall (with the zero through-wall stress) exceeds the largest in-plane "
    "shear and governs Tresca."
)


@dataclass(frozen=True)
class PlaneStressResult:
    """Result of :func:`plane_stress_state` (stresses in MPa, angles in degrees)."""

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
    max_shear_angle_deg: float
    max_shear_overall_mpa: float
    von_mises_mpa: float
    tresca_mpa: float
    allowable_mpa: float | None
    utilisation_von_mises: float | None
    utilisation_tresca: float | None
    warnings: list[str] = field(default_factory=list)


def _finite(name: str, value: float) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        raise ValueError(f"{name} must be a number")
    v = float(value)
    if not math.isfinite(v):
        raise ValueError(f"{name} must be finite")
    return v


def transform_plane_stress(
    sigma_x_mpa: float, sigma_y_mpa: float, tau_xy_mpa: float, angle_deg: float
) -> tuple[float, float, float]:
    """Stresses (sigma_x', sigma_y', tau_x'y') on the element turned by ``angle_deg``."""
    sx = _finite("sigma_x_mpa", sigma_x_mpa)
    sy = _finite("sigma_y_mpa", sigma_y_mpa)
    txy = _finite("tau_xy_mpa", tau_xy_mpa)
    th = math.radians(_finite("angle_deg", angle_deg))
    c = 0.5 * (sx + sy)
    d = 0.5 * (sx - sy)
    cos2, sin2 = math.cos(2.0 * th), math.sin(2.0 * th)
    return (
        c + d * cos2 + txy * sin2,
        c - d * cos2 - txy * sin2,
        -d * sin2 + txy * cos2,
    )


def plane_stress_state(
    sigma_x_mpa: float,
    sigma_y_mpa: float,
    tau_xy_mpa: float,
    angle_deg: float | None = None,
    allowable_mpa: float | None = None,
) -> PlaneStressResult:
    """Principal stresses, maximum shears and equivalent stresses of a plane stress state.

    ``angle_deg`` (optional) turns the element counter-clockwise from x and
    reports the stresses on it. ``allowable_mpa`` (optional, user supplied,
    > 0) gives von Mises and Tresca utilisation.
    """
    sx = _finite("sigma_x_mpa", sigma_x_mpa)
    sy = _finite("sigma_y_mpa", sigma_y_mpa)
    txy = _finite("tau_xy_mpa", tau_xy_mpa)
    if angle_deg is not None:
        angle_deg = _finite("angle_deg", angle_deg)
    if allowable_mpa is not None:
        allowable_mpa = _finite("allowable_mpa", allowable_mpa)
        if allowable_mpa <= 0.0:
            raise ValueError("allowable_mpa must be greater than zero")

    c = 0.5 * (sx + sy)
    d = 0.5 * (sx - sy)
    radius = math.hypot(d, txy)
    s1, s2 = c + radius, c - radius
    theta_p = 0.5 * math.degrees(math.atan2(2.0 * txy, sx - sy))
    theta_s = theta_p - 45.0

    tau_overall = 0.5 * (max(s1, 0.0) - min(s2, 0.0))
    tresca = 2.0 * tau_overall
    von_mises = VonMisesStressCalculator.calculate_from_principal_stresses(s1, s2, 0.0)

    if angle_deg is not None:
        sxt, syt, txyt = transform_plane_stress(sx, sy, txy, angle_deg)
    else:
        sxt = syt = txyt = None

    warnings = [THIN_WALL_WARNING]
    if s1 * s2 > 0.0:
        warnings.append(SAME_SIGN_WARNING)

    return PlaneStressResult(
        sigma_x_mpa=sx,
        sigma_y_mpa=sy,
        tau_xy_mpa=txy,
        angle_deg=angle_deg,
        sigma_x_turned_mpa=sxt,
        sigma_y_turned_mpa=syt,
        tau_turned_mpa=txyt,
        mohr_centre_mpa=c,
        mohr_radius_mpa=radius,
        sigma_1_mpa=s1,
        sigma_2_mpa=s2,
        principal_angle_deg=theta_p,
        max_in_plane_shear_mpa=radius,
        max_shear_angle_deg=theta_s,
        max_shear_overall_mpa=tau_overall,
        von_mises_mpa=von_mises,
        tresca_mpa=tresca,
        allowable_mpa=allowable_mpa,
        utilisation_von_mises=None if allowable_mpa is None else von_mises / allowable_mpa,
        utilisation_tresca=None if allowable_mpa is None else tresca / allowable_mpa,
        warnings=warnings,
    )
