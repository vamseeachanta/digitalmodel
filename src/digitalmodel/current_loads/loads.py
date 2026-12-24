"""Steady current drag on a vertical circular member.

Drag per metre at depth s:   f(s) = 0.5 rho Cd D V(s)^2           [N/m]
Force from s_top to s_bot:   F    = 0.5 rho Cd D integral V^2 ds   [N]
Moment about the seabed:     M    = 0.5 rho Cd D integral (d - s) V^2 ds  [N m]

The member is vertical, fully submerged between ``s_top`` and ``s_bottom``,
and the current acts normal to it. No wave, no stretching, no shielding or
blockage, no dynamic amplification: this is the mean current drag only.
"""

from __future__ import annotations

import math
from dataclasses import dataclass

from digitalmodel.current_loads.profiles import CurrentProfile, _check_positive, _refuse_bool

#: Sea water density, kg/m3 (register key ``fluid.seawater_density``).
RHO_SEAWATER = 1025.0
#: Sea water kinematic viscosity at about 15 degC, m2/s (``fluid.seawater_kinematic_viscosity``).
NU_SEAWATER = 1.19e-6


def drag_per_metre(speed: float, diameter: float, cd: float, rho: float = RHO_SEAWATER) -> float:
    """Drag per unit length, N/m: Morison term ``0.5 rho Cd D V^2`` for real speed V >= 0 (m/s);
    ValueError for a NaN, infinite or negative speed, or a product that overflows to inf."""
    diameter = _check_positive(diameter, "diameter")
    cd = _check_positive(cd, "cd")
    rho = _check_positive(rho, "rho")
    _refuse_bool(speed, "speed")
    if not math.isfinite(speed) or speed < 0:
        raise ValueError(f"speed must be finite and >= 0, got {speed}")
    if not math.isfinite(force := 0.5 * rho * cd * diameter * float(speed) * float(speed)):
        raise ValueError(f"drag per metre is not finite ({force}); the inputs overflow")
    return force


def reynolds_number(speed: float, diameter: float, nu: float = NU_SEAWATER) -> float:
    """Re = V D / nu for in-line speed ``speed`` >= 0 (m/s)."""
    _check_positive(diameter, "diameter")
    _check_positive(nu, "nu")
    _refuse_bool(speed, "speed")
    if not math.isfinite(speed) or speed < 0:
        raise ValueError(f"speed must be finite and >= 0, got {speed}")
    return speed * diameter / nu


@dataclass(frozen=True)
class MemberLoad:
    force: float  # N
    moment_seabed: float  # N m, about the seabed
    moment_bottom: float  # N m, about the member's lower end (depth s_bottom)
    centre_depth: float  # m below still water, line of action (nan if force is zero)
    s_top: float
    s_bottom: float
    water_depth: float
    diameter: float
    cd: float
    rho: float

    @property
    def lever_above_seabed(self) -> float:
        return self.water_depth - self.centre_depth


def member_load(
    profile: CurrentProfile,
    diameter: float,
    cd: float,
    s_top: float = 0.0,
    s_bottom: float | None = None,
    rho: float = RHO_SEAWATER,
) -> MemberLoad:
    """Integrated drag force and moments on a vertical member from ``s_top`` to ``s_bottom``."""
    _check_positive(diameter, "diameter")
    _check_positive(cd, "cd")
    _check_positive(rho, "rho")
    d = profile.water_depth
    s_bottom = d if s_bottom is None else s_bottom
    i0, i1 = profile.integrals(s_top, s_bottom)
    k = 0.5 * rho * cd * diameter
    force = k * i0
    moment_seabed = k * (d * i0 - i1)
    moment_bottom = k * (s_bottom * i0 - i1)
    centre = i1 / i0 if i0 > 0 else float("nan")
    return MemberLoad(force, moment_seabed, moment_bottom, centre, float(s_top), float(s_bottom), d,
                      float(diameter), float(cd), float(rho))
