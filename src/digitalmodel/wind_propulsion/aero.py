# ABOUTME: Apparent wind, wind height correction and sail forces per rig type
# ABOUTME: (square rig, wing sail, rotor sail) from caller-supplied CL/CD polars.
"""Sail forces from apparent wind.

Velocity triangle (ship heading along +x, angles measured from the bow)::

    u = V_ship + U_true cos(TWA)       (component from ahead)
    v = U_true sin(TWA)
    AWS = sqrt(u^2 + v^2),  AWA = atan2(abs(v), u)

Lift ``L`` acts normal to the apparent wind and drag ``D`` along it::

    L = 0.5 rho AWS^2 A CL,   D = 0.5 rho AWS^2 A CD
    X (thrust, forward) = L sin(AWA) - D cos(AWA)
    Y (side force)      = s (L cos(AWA) + D sin(AWA))
    M_heel              = Y * z_lever

Side convention: the coefficients are for one side and the rig is assumed
mirror-symmetric (sails trimmed, rotor spin reversed, for the other side).
The module folds the angle for the polar and applies s = side_sign(TWA)
to the resolved side force. The multiplier is +1 through 180 degrees and
-1 above 180 degrees (modulo 360). The resolved force can itself be negative.

``X / (0.5 rho AWS^2 A)`` is the wind propulsion coefficient CFx of
MEPC.1/Circ.896 para 2.4.2, and ``F = CFx 0.5 rho Vk^2 A`` is its para
2.4.3.1.6 force, so the two routes give the same number.

Rotor sail: CL, CD and the power coefficient CP are functions of the spin
ratio ``SR = omega R / AWS``; area ``A = height * diameter``; drive power
``P = CP 0.5 rho AWS^3 A``.

Limits: no rig-rig or hull-rig interaction, no hull windage, no wind
gradient across the rig height (a single reference height is used), no
heel or leeway effect on the coefficients (as MEPC.1/Circ.896 para 2.1.2).
"""

from __future__ import annotations

import math
from bisect import bisect_right
from dataclasses import dataclass, field
from numbers import Integral
from typing import Sequence

from digitalmodel.common import validate
from digitalmodel.wind_propulsion.sources import Source

#: Air density [kg/m^3], MEPC.1/Circ.896 para 2.4.3.1.6.2.
RHO_AIR_CIRC896 = 1.225
#: Exponent of the wind power law, MEPC.1/Circ.896 para 2.4.3.1.3.
ALPHA_CIRC896 = 1.0 / 9.0
#: Height above which the wind is held constant [m], same paragraph.
Z_CAP_CIRC896 = 300.0

RIG_TYPES = ("square_rig", "wing_sail", "rotor_sail", "other")


def _finite(name: str, value: float, *, minimum: float | None = None, strict: bool = False) -> float:
    """Accept finite real scalars, with an optional inclusive or strict lower bound."""
    try:
        number = validate.finite(name, value)
        if minimum is not None:
            minimum = validate.finite("minimum", minimum)
    except TypeError as exc:
        # The force and performance APIs report invalid inputs as ValueError.
        raise ValueError(str(exc)) from exc
    if minimum is not None and (number <= minimum if strict else number < minimum):
        relation = ">" if strict else ">="
        raise ValueError(f"{name} must be finite and {relation} {minimum:g}, got {value}")
    return number


def _interp(xs: Sequence[float], ys: Sequence[float], x: float) -> float:
    if x < xs[0] - 1e-9 or x > xs[-1] + 1e-9:
        raise ValueError(
            f"{x:.4g} lies outside the polar range [{xs[0]:.4g}, {xs[-1]:.4g}]"
        )
    x = min(max(x, xs[0]), xs[-1])
    i = min(max(bisect_right(xs, x) - 1, 0), len(xs) - 2)
    f = (x - xs[i]) / (xs[i + 1] - xs[i])
    return ys[i] + f * (ys[i + 1] - ys[i])


def _increasing(name: str, xs: Sequence[float]) -> None:
    if len(xs) < 2 or any(b <= a for a, b in zip(xs, xs[1:])):
        raise ValueError(f"{name} needs at least 2 strictly increasing points")


def fold_angle(angle_deg: float) -> float:
    """Fold any angle to [0, 180] by port/starboard symmetry."""
    a = abs(angle_deg) % 360.0
    return 360.0 - a if a > 180.0 else a


def side_sign(angle_deg: float) -> float:
    """+1.0 for a wind angle in [0, 180] deg (mod 360), -1.0 for (180, 360)."""
    return -1.0 if angle_deg % 360.0 > 180.0 else 1.0


@dataclass(frozen=True)
class ApparentWind:
    speed_mps: float
    angle_deg: float  # 0 = from ahead, folded to [0, 180]


def apparent_wind(ship_speed_mps: float, tws_mps: float, twa_deg: float) -> ApparentWind:
    """Apparent wind from ship speed and true wind (TWA from the bow).

    ``angle_deg`` is folded to [0, 180]; the apparent wind is on the same
    side as the true wind, ``side_sign(twa_deg)``.
    """
    for name, value in (("ship_speed_mps", ship_speed_mps), ("tws_mps", tws_mps)):
        if not math.isfinite(value) or value < 0.0:
            raise ValueError(f"{name} must be finite and non-negative, got {value}")
    if not math.isfinite(twa_deg):
        raise ValueError(f"twa_deg must be finite, got {twa_deg}")
    b = math.radians(fold_angle(twa_deg))
    u = ship_speed_mps + tws_mps * math.cos(b)
    v = tws_mps * math.sin(b)
    aws = math.hypot(u, v)
    awa = math.degrees(math.atan2(v, u)) if aws > 0.0 else 0.0
    return ApparentWind(aws, awa)


def wind_at_height(
    v10_mps: float,
    z_m: float,
    alpha: float = ALPHA_CIRC896,
    z_cap_m: float = Z_CAP_CIRC896,
) -> float:
    """Power-law wind at height ``z`` from the 10 m wind (Circ.896 2.4.3.1.3)."""
    for name, value in (("z_m", z_m), ("z_cap_m", z_cap_m)):
        if not math.isfinite(value) or value <= 0.0:
            raise ValueError(f"{name} must be finite and positive, got {value}")
    for name, value in (("v10_mps", v10_mps), ("alpha", alpha)):
        if not math.isfinite(value) or value < 0.0:
            raise ValueError(f"{name} must be finite and non-negative, got {value}")
    return v10_mps * (min(z_m, z_cap_m) / 10.0) ** alpha


@dataclass(frozen=True)
class AngleCoefficients:
    """CL and CD against apparent wind angle [deg, 0..180] for a sail or wing.

    The polar is the best trim at each angle (the sheeting the source used).
    """

    awa_deg: tuple[float, ...]
    cl: tuple[float, ...]
    cd: tuple[float, ...]
    source: Source

    def __post_init__(self) -> None:
        _increasing("awa_deg", self.awa_deg)
        if not (len(self.cl) == len(self.cd) == len(self.awa_deg)):
            raise ValueError("awa_deg, cl and cd must have the same length")
        if self.awa_deg[0] < 0.0 or self.awa_deg[-1] > 180.0:
            raise ValueError("awa_deg must lie in [0, 180]")
        if not isinstance(self.source, Source):
            raise TypeError("source must be a Source naming where CL/CD are printed")

    def at(self, awa_deg: float) -> tuple[float, float]:
        a = fold_angle(awa_deg)
        return _interp(self.awa_deg, self.cl, a), _interp(self.awa_deg, self.cd, a)


@dataclass(frozen=True)
class RotorCoefficients:
    """Rotor sail CL, CD and power coefficient CP against spin ratio."""

    spin_ratio: tuple[float, ...]
    cl: tuple[float, ...]
    cd: tuple[float, ...]
    source: Source
    cp: tuple[float, ...] | None = None

    def __post_init__(self) -> None:
        _increasing("spin_ratio", self.spin_ratio)
        n = len(self.spin_ratio)
        if len(self.cl) != n or len(self.cd) != n or (self.cp is not None and len(self.cp) != n):
            raise ValueError("spin_ratio, cl, cd (and cp) must have the same length")
        if not isinstance(self.source, Source):
            raise TypeError("source must be a Source naming where CL/CD are printed")

    def at(self, spin_ratio: float) -> tuple[float, float, float]:
        cl = _interp(self.spin_ratio, self.cl, spin_ratio)
        cd = _interp(self.spin_ratio, self.cd, spin_ratio)
        cp = _interp(self.spin_ratio, self.cp, spin_ratio) if self.cp else 0.0
        return cl, cd, cp


@dataclass(frozen=True)
class Rig:
    """One rig installation (``count`` identical units, forces summed).

    Supply a text name and the polar for the rig type. Numeric inputs must
    be finite real scalars. Area and reference height must be positive,
    count a positive integer, and the heel lever may be signed. The wind
    limit and spin ratio are optional except that a rotor needs a spin ratio.

    ``area_m2`` is per unit: sail area for a square rig or wing, projected
    area ``height * diameter`` for a rotor. ``z_ref_m`` is the reference
    height above the waterline used for the wind correction (Circ.896
    2.4.3.1.3: mid-height of each sail or rotor). ``heel_lever_m`` is the
    vertical lever of the side force for the heeling moment (centre of
    effort to the centre of lateral resistance, a caller input).
    ``max_aws_mps``: operational limit; above it the force is zero
    (Circ.896 2.4.3.1.6 item .6 and 2.4.4.2).
    """

    rig_type: str
    area_m2: float
    coefficients: AngleCoefficients | RotorCoefficients
    z_ref_m: float
    heel_lever_m: float
    count: int = 1
    spin_ratio: float | None = None
    max_aws_mps: float | None = None
    name: str = ""

    def __post_init__(self) -> None:
        if not isinstance(self.rig_type, str) or self.rig_type not in RIG_TYPES:
            raise ValueError(f"rig_type must be one of {RIG_TYPES}")
        if not isinstance(self.name, str):
            raise ValueError("name must be text")
        for name in ("area_m2", "z_ref_m"):
            object.__setattr__(self, name, _finite(name, getattr(self, name), minimum=0.0, strict=True))
        object.__setattr__(self, "heel_lever_m", _finite("heel_lever_m", self.heel_lever_m))
        for name in ("max_aws_mps", "spin_ratio"):
            value = getattr(self, name)
            if value is not None:
                object.__setattr__(self, name, _finite(name, value))
        # NumPy durations can satisfy Integral. Validate before converting to int.
        _finite("count", self.count, minimum=1)
        if not isinstance(self.count, Integral):
            raise ValueError("count must be an integer >= 1")
        object.__setattr__(self, "count", int(self.count))
        is_rotor = self.rig_type == "rotor_sail"
        if not isinstance(self.coefficients, RotorCoefficients if is_rotor else AngleCoefficients):
            raise ValueError("coefficients must be RotorCoefficients for rotors and AngleCoefficients otherwise")
        if is_rotor and self.spin_ratio is None:
            raise ValueError("rotor_sail needs a spin_ratio setting")


@dataclass(frozen=True)
class SailForces:
    aws_mps: float
    awa_deg: float
    lift_n: float
    drag_n: float
    thrust_n: float
    side_force_n: float
    heel_moment_nm: float
    drive_power_w: float
    cl: float
    cd: float
    total_area_m2: float = 0.0
    operating: bool = True
    notes: tuple[str, ...] = field(default_factory=tuple)

    @property
    def cfx(self) -> float:
        """Thrust coefficient X / (0.5 rho AWS^2 A) (Circ.896 para 2.4.2.3)."""
        return self.cl * math.sin(math.radians(self.awa_deg)) - self.cd * math.cos(
            math.radians(self.awa_deg)
        )

    @property
    def thrust_per_m2(self) -> float:
        return self.thrust_n / self.total_area_m2 if self.total_area_m2 else 0.0


def sail_forces(rig: Rig, aws_mps: float, awa_deg: float, rho: float = RHO_AIR_CIRC896) -> SailForces:
    """Forces of all units of ``rig`` in one apparent wind (AWS at ``z_ref``).

    Supply a Rig and finite real scalars. Speed must be nonnegative,
    density positive and the angle may be signed.
    ``awa_deg`` of the result is folded to [0, 180]; ``side_force_n`` and
    ``heel_moment_nm`` carry ``side_sign(awa_deg)`` of the input angle.
    """
    if not isinstance(rig, Rig):
        raise ValueError("rig must be a Rig")
    aws_mps = _finite("aws_mps", aws_mps, minimum=0.0)
    rho = _finite("rho", rho, minimum=0.0, strict=True)
    awa_deg = _finite("awa_deg", awa_deg)
    awa = fold_angle(awa_deg)
    if rig.max_aws_mps is not None and aws_mps > rig.max_aws_mps:
        return SailForces(aws_mps, awa, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0,
                          rig.area_m2 * rig.count, False,
                          ("above max_aws_mps: rig stowed, force zero (Circ.896 2.4.4.2)",))
    area = rig.area_m2 * rig.count
    q = 0.5 * rho * aws_mps**2
    if isinstance(rig.coefficients, RotorCoefficients):
        cl, cd, cp = rig.coefficients.at(rig.spin_ratio)  # type: ignore[arg-type]
        power = cp * q * aws_mps * area
    else:
        cl, cd = rig.coefficients.at(awa)
        power = 0.0
    lift, drag = q * area * cl, q * area * cd
    a = math.radians(awa)
    thrust = lift * math.sin(a) - drag * math.cos(a)
    side = side_sign(awa_deg) * (lift * math.cos(a) + drag * math.sin(a))
    return SailForces(aws_mps, awa, lift, drag, thrust, side, side * rig.heel_lever_m,
                      power, cl, cd, area)


def sail_forces_true_wind(
    rig: Rig,
    ship_speed_mps: float,
    tws10_mps: float,
    twa_deg: float,
    rho: float = RHO_AIR_CIRC896,
    height_correction: bool = True,
) -> SailForces:
    """Forces from the true wind at 10 m: height-correct to ``rig.z_ref_m``
    (Circ.896 2.4.3.1.3), then form the apparent wind (2.4.3.1.4)."""
    tws = wind_at_height(tws10_mps, rig.z_ref_m) if height_correction else tws10_mps
    aw = apparent_wind(ship_speed_mps, tws, twa_deg)
    return sail_forces(rig, aw.speed_mps, side_sign(twa_deg) * aw.angle_deg, rho)


def force_from_coefficient(coefficient: float, aws_mps: float, area_m2: float, rho: float = RHO_AIR_CIRC896) -> float:
    """``F = C 0.5 rho AWS^2 A`` [N]: thrust from CFx (Circ.896 para 2.4.3.1.6,
    Li et al. 2021 Eq. 4) or side force from a heel coefficient.

    All inputs are finite real scalars. The coefficient may be signed,
    speed must be nonnegative and area and density must be positive.
    """
    coefficient = _finite("coefficient", coefficient)
    aws_mps = _finite("aws_mps", aws_mps, minimum=0.0)
    area_m2 = _finite("area_m2", area_m2, minimum=0.0, strict=True)
    rho = _finite("rho", rho, minimum=0.0, strict=True)
    return coefficient * 0.5 * rho * aws_mps**2 * area_m2


def heel_angle_deg(heel_moment_nm: float, displacement_t: float, gm_m: float, g: float = 9.80665) -> float:
    """Steady heel angle from the small-angle righting moment ``Delta g GM sin(phi)``.

    Use a finite signed moment and finite positive displacement, GM and
    gravity. The moment magnitude must be below the righting moment scale.
    Screening only: valid while GZ is linear in heel; the stability file of
    the ship governs (Circ.896 2.4.4.4).
    """
    displacement_t = _finite("displacement_t", displacement_t, minimum=0.0, strict=True)
    gm_m = _finite("gm_m", gm_m, minimum=0.0, strict=True)
    g = _finite("g", g, minimum=0.0, strict=True)
    heel_moment_nm = _finite("heel_moment_nm", heel_moment_nm)
    s = heel_moment_nm / (displacement_t * 1000.0 * g * gm_m)
    if abs(s) >= 1.0:
        raise ValueError("heel moment exceeds the linear righting-moment range")
    return math.degrees(math.asin(s))
