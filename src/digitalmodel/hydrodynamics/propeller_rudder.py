"""Propeller-rudder interaction models.

WRK-1149: Implements Söding/Brix (primary) and Actuator-Disk + flat-plate
(fallback) methods for rudder forces in propeller slipstream.
``driveoff_sweep`` exposes their operating regimes, loading and axial inflow.

References:
    - McTaggart (2005), DRDC Atlantic TM 2005-071, Sections 7-9
    - Carlton (2007), Marine Propellers and Propulsion, Ch. 5
    - Molland & Turnock (2007), Marine Rudders and Control Surfaces
"""
from __future__ import annotations

import math
from collections.abc import Iterable
from dataclasses import dataclass


@dataclass(frozen=True)
class VesselPropulsion:
    """Propulsion system parameters."""
    D: float               # propeller diameter [m]
    kt_coeffs: tuple       # K_T polynomial coeffs (a0, a1, a2, ...) in powers of J
    t: float               # thrust deduction fraction [-]
    w: float               # wake fraction [-]
    C_rp: float            # rudder-propeller interaction coefficient [-]
    rho: float = 1025.0    # water density [kg/m³]


@dataclass(frozen=True)
class RudderGeometry:
    """Rudder geometric parameters."""
    area: float            # rudder projected area [m²]
    aspect_ratio: float    # span² / area [-]
    x_R: float             # unsigned CG-to-rudder distance [m, positive]
    gamma_deg: float = 0.0 # dihedral angle [deg], 0 for vertical rudder


@dataclass(frozen=True)
class RudderForces:
    """Rudder interaction forces in ship-fixed axes."""
    F_surge: float   # [N] positive forward
    F_sway: float    # [N] positive to port
    F_yaw: float     # [N·m] positive bow to port
    method: str      # "soding" or "actuator_disk_flat_plate"


def kt_from_poly(J: float, coeffs: tuple) -> float:
    """Evaluate K_T polynomial: K_T = sum(coeffs[i] * J^i)."""
    return sum(c * J**i for i, c in enumerate(coeffs))


def _validate_ahead_inputs(
    V_s: float, n: float, delta_deg: float,
    vessel: VesselPropulsion, rudder: RudderGeometry,
) -> None:
    """Raise ValueError unless the inputs are finite and in the ahead quadrant."""
    for name, value in (
        ("V_s", V_s), ("n", n), ("delta_deg", delta_deg),
        ("vessel.D", vessel.D), ("vessel.rho", vessel.rho), ("vessel.w", vessel.w),
        ("rudder.area", rudder.area), ("rudder.aspect_ratio", rudder.aspect_ratio),
        ("rudder.x_R", rudder.x_R), ("rudder.gamma_deg", rudder.gamma_deg),
    ):
        try:
            finite = math.isfinite(value)
        except (TypeError, ValueError, OverflowError):
            finite = False
        if not finite:
            raise ValueError(f"{name} must be a finite scalar")
    for name, value in (
        ("V_s", V_s), ("n", n), ("rudder.area", rudder.area), ("rudder.x_R", rudder.x_R),
    ):
        if value < 0.0:
            raise ValueError(f"{name} must be nonnegative")
    for name, value in (
        ("vessel.D", vessel.D), ("vessel.rho", vessel.rho),
        ("rudder.aspect_ratio", rudder.aspect_ratio),
    ):
        if value <= 0.0:
            raise ValueError(f"{name} must be positive")
    if vessel.w > 1.0:
        raise ValueError("vessel.w must be at most 1")
    try:
        valid_coeffs = len(vessel.kt_coeffs) > 0 and all(
            math.isfinite(c) for c in vessel.kt_coeffs
        )
    except (TypeError, ValueError, OverflowError):
        valid_coeffs = False
    if not valid_coeffs:
        raise ValueError("vessel.kt_coeffs must be nonempty and finite")


# ---------------------------------------------------------------------------
# Primary method: Söding/Brix
# ---------------------------------------------------------------------------

def soding_forces(
    V_s: float,
    n: float,
    delta_deg: float,
    vessel: VesselPropulsion,
    rudder: RudderGeometry,
) -> RudderForces:
    """Söding/Brix propeller-rudder interaction forces.

    Args:
        V_s: ship speed [m/s]
        n: propeller speed [rev/s]
        delta_deg: rudder deflection angle [deg]
        vessel: propulsion parameters
        rudder: rudder geometry

    Returns:
        RudderForces in ship-fixed axes: the increment due to the propeller,
        which is zero for a stopped shaft.

    Raises:
        ValueError: an input is non-finite or outside the supported domain, the
            ship or shaft runs astern, or the thrust loading C_th is at or below
            -1, where the model is not defined (HY-11).
    """
    _validate_ahead_inputs(V_s, n, delta_deg, vessel, rudder)
    for name, value in (("vessel.t", vessel.t), ("vessel.C_rp", vessel.C_rp)):
        if not math.isfinite(value):
            raise ValueError(f"{name} must be finite")
    if vessel.C_rp < 0.0:
        raise ValueError(f"vessel.C_rp must be finite and >= 0, got {vessel.C_rp!r}")
    forces = _soding_increment(V_s, n, delta_deg, vessel, rudder)
    if forces is None:
        raise ValueError(
            "thrust loading C_th <= -1 (braking propeller): the Söding/Brix "
            "rudder force is not defined there and is not evaluated; "
            "four-quadrant propeller data are required"
        )
    return forces


def _soding_increment(
    V_s: float, n: float, delta_deg: float,
    vessel: VesselPropulsion, rudder: RudderGeometry,
) -> RudderForces | None:
    """Söding/Brix increment for validated inputs; None where C_th <= -1."""
    delta = math.radians(delta_deg)
    gamma = math.radians(rudder.gamma_deg)
    n, diameter = float(n), float(vessel.D)
    V_A = V_s * (1.0 - vessel.w)

    # Engine off: no propeller-augmented force
    if abs(n) < 1e-12:
        return RudderForces(0.0, 0.0, 0.0, method="soding")

    J = V_A / (n * diameter)
    K_T = kt_from_poly(J, vessel.kt_coeffs)
    T = vessel.rho * n**2 * diameter**4 * K_T
    F_prop = (1.0 - vessel.t) * T

    # Thrust loading coefficient
    A_disc = math.pi / 4.0 * diameter**2
    V_A_sq = V_A**2 if abs(V_A) > 1e-12 else 1e-12
    C_th = F_prop / (0.5 * vessel.rho * V_A_sq * A_disc)

    # Braking quadrant: the square root below is undefined
    if 1.0 + C_th <= 0.0:
        return None

    interaction = 1.0 + 1.0 / math.sqrt(1.0 + C_th)

    F_lift = vessel.C_rp * F_prop * interaction * math.sin(delta)
    F_drag = -vessel.C_rp * F_prop * interaction * (1.0 - math.cos(delta))

    F_surge = F_drag
    F_sway = -F_lift * math.cos(gamma)
    F_yaw = -rudder.x_R * F_sway  # rudder is aft of CG: N = x * Y with x = -x_R

    return RudderForces(F_surge, F_sway, F_yaw, method="soding")


# ---------------------------------------------------------------------------
# Fallback method: Actuator-Disk slipstream + flat-plate rudder
# ---------------------------------------------------------------------------

def actuator_disk_velocity(
    V_A: float,
    C_T: float,
    x: float,
    R: float,
) -> float:
    """Axial velocity at rudder plane from actuator-disk theory.

    Args:
        V_A: advance velocity [m/s]
        C_T: thrust loading coefficient [-]
        x: axial distance from disc to rudder [m]
        R: propeller radius [m]

    Returns:
        Va_R: axial slipstream velocity at rudder [m/s]
    """
    for name, value in (("V_A", V_A), ("C_T", C_T), ("x", x), ("R", R)):
        if not math.isfinite(value):
            raise ValueError(f"{name} must be finite, got {value!r}")
    # Astern inflow is outside the model, as in _validate_ahead_inputs (#5364).
    if V_A < 0.0:
        raise ValueError(f"V_A must be finite and >= 0 m/s (ahead inflow), got {V_A!r}")
    if R <= 0.0:
        raise ValueError(f"R must be finite and > 0 m, got {R!r}")
    if C_T < 0.0:
        # No acceleration in braking — return freestream
        return V_A
    a = (math.sqrt(1.0 + C_T) - 1.0) / 2.0
    contraction = 1.0 + x / math.sqrt(x**2 + R**2)
    return V_A * (1.0 + a * contraction)


def flat_plate_rudder_cl(alpha_deg: float, aspect_ratio: float) -> float:
    """Lift coefficient for a flat-plate / thin-airfoil rudder.

    Uses lifting-line correction: dCL/dalpha = 2*pi*AR / (AR + 2).
    Clamps at stall angle (±35°).
    """
    if not math.isfinite(alpha_deg):
        raise ValueError(f"alpha_deg must be finite, got {alpha_deg!r}")
    if not (math.isfinite(aspect_ratio) and aspect_ratio > 0.0):
        raise ValueError(f"aspect_ratio must be finite and > 0, got {aspect_ratio!r}")
    stall = 35.0
    alpha_clamped = max(-stall, min(stall, alpha_deg))
    alpha_rad = math.radians(alpha_clamped)
    dCL_dalpha = 2.0 * math.pi * aspect_ratio / (aspect_ratio + 2.0)
    return dCL_dalpha * alpha_rad


def ad_flat_plate_forces(
    V_s: float,
    n: float,
    delta_deg: float,
    vessel: VesselPropulsion,
    rudder: RudderGeometry,
) -> RudderForces:
    """Actuator-disk + flat-plate rudder forces.

    Computes slipstream velocity via actuator-disk theory, then applies
    flat-plate lift/drag to the rudder in that inflow. Positive thrust retains
    finite induced flow at zero advance. Nonpositive thrust uses freestream
    without acceleration, as in actuator_disk_velocity.

    Astern ship/shaft speeds are unsupported. Inputs must be finite, D, rho
    and aspect_ratio positive, area and x_R nonnegative, and w <= 1.
    The thrust polynomial must be nonempty with finite coefficients.

    Args:
        V_s: ship speed [m/s]
        n: propeller speed [rev/s]
        delta_deg: rudder deflection angle [deg]
        vessel: propulsion parameters
        rudder: rudder geometry

    Returns:
        RudderForces in ship-fixed axes.

    Raises:
        ValueError: an input is empty, non-finite or outside the supported domain.
    """
    _validate_ahead_inputs(V_s, n, delta_deg, vessel, rudder)

    gamma = math.radians(rudder.gamma_deg)
    n, diameter = float(n), float(vessel.D)
    V_A = V_s * (1.0 - vessel.w)
    R = diameter / 2.0
    # Rudder located ~0.5D behind propeller disc (typical)
    x_prop_rudder = 0.5 * diameter

    if n == 0.0:
        # Engine-off: rudder sees ship-speed inflow only
        V_R = V_A
    else:
        J = V_A / (n * diameter)
        K_T = kt_from_poly(J, vessel.kt_coeffs)
        T = vessel.rho * n**2 * diameter**4 * K_T

        if T <= 0.0:
            V_R = V_A
        elif V_A == 0.0:
            V_R = _bollard_slipstream_velocity(T, vessel.rho, diameter, x_prop_rudder)
        else:
            # Far-wake speed from momentum balance, without division by V_A^2.
            A_disc = math.pi / 4.0 * diameter**2
            far_wake_speed = math.hypot(V_A, math.sqrt(2.0 * T / (vessel.rho * A_disc)))
            contraction = 1.0 + x_prop_rudder / math.hypot(x_prop_rudder, R)
            V_R = V_A + 0.5 * (far_wake_speed - V_A) * contraction

    C_L = flat_plate_rudder_cl(delta_deg, rudder.aspect_ratio)
    # Small-angle drag: C_D ≈ C_L * sin(alpha) (induced drag)
    alpha_rad = math.radians(min(abs(delta_deg), 35.0))
    C_D = abs(C_L) * math.sin(alpha_rad)

    q = 0.5 * vessel.rho * V_R**2
    F_lift = q * rudder.area * C_L
    F_drag = q * rudder.area * C_D

    F_surge = -F_drag  # drag opposes forward motion
    F_sway = -F_lift * math.cos(gamma)
    F_yaw = -rudder.x_R * F_sway  # rudder is aft of CG: N = x * Y with x = -x_R

    return RudderForces(F_surge, F_sway, F_yaw, method="actuator_disk_flat_plate")


@dataclass(frozen=True)
class DriveOffPoint:
    """Drive-off diagnostics in SI units; coefficients and J are dimensionless.

    Primary forces are the interaction increment; fallback forces are the total
    rudder force. None denotes an undefined coefficient or unevaluated fallback.
    Bollard loading is undefined at zero thrust and infinite at positive thrust.
    """
    regime: str
    V_s: float  # ship speed [m/s]
    V_A: float  # wake-reduced advance velocity [m/s]
    n: float  # shaft speed [rev/s]
    J: float | None
    K_T: float | None
    T: float  # thrust [N]
    C_th_primary: float | None
    C_T_fallback: float | None
    primary_clamped: bool
    slipstream_axial: float  # rudder-plane axial velocity [m/s]
    primary: RudderForces
    fallback: RudderForces | None


def _bollard_slipstream_velocity(T: float, rho: float, D: float, x: float) -> float:
    """Finite V_A -> 0 limit of actuator_disk_velocity at fixed thrust [m/s]."""
    area = math.pi * D**2 / 4.0
    contraction = 1.0 + x / math.sqrt(x**2 + (D / 2.0)**2)
    return contraction / 2.0 * math.sqrt(2.0 * max(T, 0.0) / (rho * area))


def _driveoff_point(
    V_s: float, n: float, delta_deg: float,
    vessel: VesselPropulsion, rudder: RudderGeometry,
) -> DriveOffPoint:
    """Compose unchanged force models and their diagnostics for one shaft speed."""
    n, diameter = float(n), float(vessel.D)
    V_A = V_s * (1.0 - vessel.w)
    J = K_T = C_th_primary = C_T_fallback = None
    T, slipstream, regime = 0.0, V_A, "engine_off"
    if n > 0.0:
        J = V_A / (n * diameter)
        K_T = kt_from_poly(J, vessel.kt_coeffs)
        T = vessel.rho * n**2 * diameter**4 * K_T
        if abs(V_A) < 1e-12:
            regime = "bollard"
            if T != 0.0:
                C_th_primary = C_T_fallback = math.inf
            slipstream = _bollard_slipstream_velocity(
                T, vessel.rho, diameter, 0.5 * diameter,
            )
        else:
            pressure_area = 0.5 * vessel.rho * V_A**2 * math.pi * diameter**2 / 4.0
            C_th_primary = (1.0 - vessel.t) * T / pressure_area
            C_T_fallback = T / pressure_area
            regime = "braking" if K_T <= 0.0 else "ahead"
            slipstream = actuator_disk_velocity(
                V_A, C_T_fallback, 0.5 * diameter, diameter / 2.0,
            )
    clamped = regime in ("ahead", "braking") and 1.0 + C_th_primary <= 0.0
    # A clamped point keeps zeros; primary_clamped marks them as not evaluated.
    primary = (
        RudderForces(0.0, 0.0, 0.0, method="soding") if clamped
        else soding_forces(V_s, n, delta_deg, vessel, rudder)
    )
    fallback = (
        None if regime == "bollard"
        else ad_flat_plate_forces(V_s, n, delta_deg, vessel, rudder)
    )
    return DriveOffPoint(
        regime, V_s, V_A, n, J, K_T, T, C_th_primary, C_T_fallback,
        clamped, slipstream, primary, fallback,
    )


def driveoff_sweep(
    V_s: float, n_values: Iterable[float], delta_deg: float,
    vessel: VesselPropulsion, rudder: RudderGeometry,
) -> list[DriveOffPoint]:
    """Report a shaft-speed sweep at 0.5 D rudder separation, without new forces.

    Astern quadrants are excluded. Engine-off omits propeller drag/windmilling;
    braking reports the primary increment as computed. At bollard the fallback
    force is not evaluated and the axial velocity uses its finite thrust limit.
    For a turning shaft the sweep reports bollard when abs(V_A) < 1e-12 m/s.
    The direct actuator-disk force model uses its bollard limit only at
    V_A == 0 with positive thrust.
    """
    if not math.isfinite(V_s) or V_s < 0.0:
        raise ValueError("V_s must be finite and nonnegative")
    if not math.isfinite(delta_deg):
        raise ValueError("delta_deg must be finite")
    points = []
    for n in n_values:
        if not math.isfinite(n) or n < 0.0:
            raise ValueError("n must be finite and nonnegative")
        points.append(_driveoff_point(V_s, n, delta_deg, vessel, rudder))
    return points
