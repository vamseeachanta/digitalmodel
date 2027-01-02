"""Jumper bending / curvature stress (API 17R, DNV-ST-F101 conventions).

For a rigid jumper bend (or an over-bend on a flexible/vertical jumper) the
bending stress is set by the radius of curvature:

    kappa   = 1 / R                                                 (1)
    sigma_b = E * (D_o / 2) / R = M / Z                             (2)
    M       = E I / R                                               (3)

With a supplied minimum bend radius (MBR), curvature utilisation is MBR/R.
Without MBR the verdict covers stress only.

References
----------
API 17R jumper bend design; flexible-pipe MBR per API 17J/17B.
"""

from __future__ import annotations

from dataclasses import dataclass

from digitalmodel.common._screening import require_positive
from digitalmodel.common.limits import within_limit

from .section_properties import PipeSection


@dataclass
class BendingResult:
    """Bending-from-curvature result."""

    curvature: float            # kappa = 1/R [1/m]
    bending_stress: float       # sigma_b [Pa]
    bending_moment: float       # M [N.m]
    utilisation: float          # maximum of stress and supplied MBR ratios [-]
    passed: bool


def bending_from_radius(
    section: PipeSection,
    radius: float,
    youngs_modulus: float = 207e9,
    allowable_stress: float = float("inf"),
    *,
    minimum_bend_radius: float | None = None,
) -> BendingResult:
    """Bending stress / moment from a bend radius, Eqs. (1)-(3).

    Parameters
    ----------
    section : PipeSection
        Jumper cross section.
    radius : float
        Radius of curvature R [m] (> 0).
    youngs_modulus : float
        E [Pa].
    allowable_stress : float
        Allowable bending stress [Pa] (default inf -> utilisation 0).

    minimum_bend_radius : float, optional
        Manufacturer radius limit [m]. Omit for stress only.

    Returns
    -------
    BendingResult
    """
    radius = require_positive("radius", radius)
    youngs_modulus = require_positive("youngs_modulus", youngs_modulus)
    require_positive("outer_diameter", section.outer_diameter)
    # Positive infinity is the documented default for stress-only calculations.
    if not allowable_stress > 0:
        raise ValueError("allowable_stress must be > 0")
    kappa = 1.0 / radius
    sigma_b = youngs_modulus * (section.outer_diameter / 2.0) / radius
    moment = youngs_modulus * section.moment_of_inertia / radius
    util = sigma_b / allowable_stress
    if minimum_bend_radius is not None:
        util = max(util, require_positive("minimum_bend_radius", minimum_bend_radius) / radius)
    return BendingResult(
        curvature=kappa,
        bending_stress=sigma_b,
        bending_moment=moment,
        utilisation=util,
        passed=within_limit(util, 1.0),
    )
