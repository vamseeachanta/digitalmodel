# ABOUTME: Tug bollard pull (ahead/astern) and escort steering/braking force prediction
# ABOUTME: Quasi-static estimates from installed power, propulsion type, and escort hull lift
"""Bollard pull and escort-performance prediction (issue #1194).

Bollard pull is the headline capability number for a tug. Class intact-stability
checks for conventional tugs assume the transverse pull is a fraction of the
maximum continuous bollard pull, so the BP estimate sizes both capability and
the heeling load used in girting analysis.

Escort tugs working in *indirect* mode generate steering and braking forces from
hydrodynamic lift on the hull/skeg that can exceed their direct bollard pull;
this module gives a quasi-static first estimate of that envelope.

References:
    - SNAME / ITS tug performance practice
    - DNV / ABS / LR tug and escort class notations
    - Smoker, escort-tug steering/braking force prediction (CFD), UVic
"""

import math
from collections.abc import Iterable
from dataclasses import dataclass

from digitalmodel.tug.constants import (
    AIR_DENSITY_T_M3,
    ASTERN_FRACTION,
    BP_FACTOR_T_PER_KW,
    GRAVITY_M_S2,
    SEAWATER_DENSITY_T_M3,
    TRANSVERSE_PULL_FRACTION,
    Propulsion,
)
from digitalmodel.common.limits import within_limit
from digitalmodel.tug._inputs import _finite, _number


@dataclass
class BollardPullResult:
    """Bollard pull estimate for a tug."""

    propulsion: str
    installed_power_kw: float
    bp_ahead_t: float  # ahead bollard pull, tonnes-force
    bp_astern_t: float  # astern bollard pull, tonnes-force
    transverse_pull_t: float  # class heeling pull for stability checks


@dataclass
class EscortForceResult:
    """Escort steering/braking force in indirect mode."""

    speed_kn: float
    steering_force_t: float  # lateral (steering) force, tonnes-force
    braking_force_t: float  # longitudinal (braking) force, tonnes-force
    exceeds_bollard_pull: bool  # indirect force > direct bollard pull


def bollard_pull(
    installed_power_kw: float,
    propulsion: str,
    factor_t_per_kw: float | None = None,
) -> BollardPullResult:
    """Estimate ahead/astern bollard pull from installed power and propulsion.

    BP_ahead = factor * installed_power
    BP_astern = astern_fraction * BP_ahead

    Args:
        installed_power_kw: total installed propulsion power, kW.
        propulsion: one of the Propulsion enum values (e.g. 'asd').
        factor_t_per_kw: override the typical BP-per-power factor (t/kW).

    Returns:
        BollardPullResult with ahead/astern pull and the class transverse pull.
    """
    # #7113 F1: NaN, inf, booleans and text gave a NaN, inf or wrong pull.
    installed_power_kw = _finite("installed_power_kw", installed_power_kw)
    if installed_power_kw <= 0:
        raise ValueError("installed_power_kw must be positive")
    prop = Propulsion(propulsion.lower())

    factor = BP_FACTOR_T_PER_KW[prop]
    if factor_t_per_kw is not None:
        factor = _finite("factor_t_per_kw", factor_t_per_kw)
        if factor <= 0:
            raise ValueError("factor_t_per_kw must be positive")
    bp_ahead = factor * installed_power_kw
    bp_astern = ASTERN_FRACTION[prop] * bp_ahead
    # Heeling pull for girting depends on how much thrust the tug can vector
    # sideways: ~0.6*BP for conventional screws, ~full BP for azimuth/cycloidal.
    transverse = TRANSVERSE_PULL_FRACTION[prop] * bp_ahead

    return BollardPullResult(
        propulsion=prop.value,
        installed_power_kw=installed_power_kw,
        bp_ahead_t=bp_ahead,
        bp_astern_t=bp_astern,
        transverse_pull_t=transverse,
    )


def escort_force(
    speed_kn: float,
    lateral_area_m2: float,
    bp_ahead_t: float,
    lift_coefficient: float = 1.6,
    drag_coefficient: float = 0.9,
) -> EscortForceResult:
    """Quasi-static escort steering/braking force in indirect mode.

    In indirect mode the tug presents its hull/skeg at a yaw angle to the towed
    vessel's wake; the hull acts as a hydrofoil. The lateral (steering) and
    longitudinal (braking) forces scale with dynamic pressure on the lateral
    underwater area:

        F = 0.5 * rho * V^2 * A * C

    with C the lift coefficient (steering) or drag coefficient (braking).

    Args:
        speed_kn: assisted-vessel through-water speed, knots.
        lateral_area_m2: tug lateral underwater (profile) area, m^2.
        bp_ahead_t: ahead bollard pull, tonnes-force, for the comparison flag.
        lift_coefficient: hull/skeg lift coefficient in indirect mode.
        drag_coefficient: hull drag coefficient.

    Returns:
        EscortForceResult with steering/braking force and whether the indirect
        steering force magnitude exceeds the tug's direct bollard pull.
    """
    # #5364: refuse NaN and values with no physical meaning.
    v = float(drag_coefficient)
    if not (math.isfinite(v) and v >= 0):
        raise ValueError(f"drag_coefficient must be finite and >= 0, got {drag_coefficient!r}")
    v = float(lift_coefficient)
    if not (math.isfinite(v) and True):
        raise ValueError(f"lift_coefficient must be finite, got {lift_coefficient!r}")
    # #7113 F1: NaN or inf speed, area or bollard pull gave a NaN or inf force
    # and a True exceeds flag.
    speed_kn = _finite("speed_kn", speed_kn)
    lateral_area_m2 = _finite("lateral_area_m2", lateral_area_m2)
    bp_ahead_t = _finite("bp_ahead_t", bp_ahead_t)
    if speed_kn < 0 or lateral_area_m2 <= 0:
        raise ValueError("speed_kn must be >= 0 and lateral_area_m2 > 0")
    if bp_ahead_t < 0:
        raise ValueError("bp_ahead_t must be >= 0")

    v_ms = speed_kn * 0.514444
    rho = SEAWATER_DENSITY_T_M3 * 1000.0  # kg/m^3
    q = 0.5 * rho * v_ms**2  # dynamic pressure, Pa

    steering_n = q * lateral_area_m2 * lift_coefficient
    braking_n = q * lateral_area_m2 * drag_coefficient

    # N -> tonnes-force
    g = 9.80665
    steering_t = steering_n / (1000.0 * g)
    braking_t = braking_n / (1000.0 * g)

    return EscortForceResult(
        speed_kn=speed_kn,
        steering_force_t=steering_t,
        braking_force_t=braking_t,
        exceeds_bollard_pull=not within_limit(abs(steering_t), bp_ahead_t),
    )


@dataclass
class WindPart:
    """One exposed part with frontal area and dimensionless Cs and Ch."""

    area_m2: float
    shape_coefficient: float
    height_coefficient: float


@dataclass
class RequiredBollardPull:
    """Head-on environmental loads and continuous pull demand in tonnes-force."""

    wind_t: float
    current_t: float
    wave_drift_t: float
    tow_force_t: float
    required_bp_t: float


def _effective_wind_area(wind_parts: Iterable[WindPart]) -> float:
    effective_area = 0.0
    for part in wind_parts:
        factors = (
            _number("wind part area_m2", part.area_m2),
            _number("wind part shape_coefficient", part.shape_coefficient),
            _number("wind part height_coefficient", part.height_coefficient),
        )
        if not all(math.isfinite(v) and v >= 0 for v in factors):
            raise ValueError(
                "wind areas and coefficients must be finite and nonnegative"
            )
        effective_area += math.prod(float(v) for v in factors)
    return effective_area


def required_bollard_pull(
    *,
    wind_parts: Iterable[WindPart],
    wind_speed_m_s: float,
    current_speed_m_s: float,
    bow_area_m2: float,
    drag_coefficient: float,
    beam_m: float,
    hs_m: float,
    reflection_coefficient: float,
    tug_efficiency: float,
    gravity_m_s2: float = GRAVITY_M_S2,
) -> RequiredBollardPull:
    """Estimate continuous pull to hold a stationary tow against aligned loads.

    Use the submerged frontal area for current and significant wave height
    for drift. Supply R from REFLECTION_COEFFICIENTS or a case-specific value.
    Tug efficiency is the fraction of rated pull available at the towline.
    Compare required_bp_t with bollard_pull(...).bp_ahead_t.

    Det Norske Veritas, DNV-OS-C301 (April 2011), Ch. 2 Sec. 1 B101 gives the
    wind force per part, with air at 1.222 kg/m³. DNV-RP-H103 (2011), §3.2.4.1 gives quadratic drag,
    applied here to the bow, and §§7.2.6.3–4 give efficiency and zero-speed
    wave drift (Table 7-1). Local gravity affects wave drift. With densities
    in t/m³ the forces are in kN. One tonne-force is always 9.80665 kN
    (standard gravity, https://physics.nist.gov/cgi-bin/cuu/Value?gn=).
    """
    wind_speed_m_s = _number("wind_speed_m_s", wind_speed_m_s)
    current_speed_m_s = _number("current_speed_m_s", current_speed_m_s)
    bow_area_m2 = _number("bow_area_m2", bow_area_m2)
    drag_coefficient = _number("drag_coefficient", drag_coefficient)
    beam_m = _number("beam_m", beam_m)
    hs_m = _number("hs_m", hs_m)
    reflection_coefficient = _number("reflection_coefficient", reflection_coefficient)
    tug_efficiency = _number("tug_efficiency", tug_efficiency)
    gravity_m_s2 = _number("gravity_m_s2", gravity_m_s2)
    for name, value in (
        ("wind_speed_m_s", wind_speed_m_s),
        ("current_speed_m_s", current_speed_m_s),
        ("bow_area_m2", bow_area_m2),
        ("drag_coefficient", drag_coefficient),
        ("hs_m", hs_m),
    ):
        if not math.isfinite(value) or value < 0:
            raise ValueError(f"{name} must be finite and nonnegative")
    if not all(math.isfinite(v) and v > 0 for v in (beam_m, gravity_m_s2)):
        raise ValueError("beam_m and gravity_m_s2 must be finite and positive")
    if not 0 <= reflection_coefficient <= 1:
        raise ValueError("reflection_coefficient must be in [0, 1]")
    if not 0 < tug_efficiency <= 1:
        raise ValueError("tug_efficiency must be in (0, 1]")

    effective_area = _effective_wind_area(wind_parts)

    # #6400: work in Python floats, so overflow raises or gives inf without a
    # NumPy warning, and refuse any result that is not finite.
    wind_speed, current_speed, hs, beam = (
        float(v) for v in (wind_speed_m_s, current_speed_m_s, hs_m, beam_m)
    )
    try:
        wind_pressure = 0.5 * AIR_DENSITY_T_M3 * wind_speed**2
        current_pressure = 0.5 * SEAWATER_DENSITY_T_M3 * current_speed**2
        wind = wind_pressure * effective_area / GRAVITY_M_S2
        current = (
            current_pressure * float(bow_area_m2) * float(drag_coefficient)
            / GRAVITY_M_S2
        )
        drift_kn = (
            SEAWATER_DENSITY_T_M3 * float(gravity_m_s2) * beam
            * (float(reflection_coefficient) * hs) ** 2 / 8
        )
        drift = drift_kn / GRAVITY_M_S2
        tow_force = wind + current + drift
        required = tow_force / float(tug_efficiency)
    except OverflowError:
        required = math.inf
    if not math.isfinite(required):
        raise ValueError(
            "required bollard pull is not finite: the inputs overflow a float"
        )
    return RequiredBollardPull(
        wind_t=wind,
        current_t=current,
        wave_drift_t=drift,
        tow_force_t=tow_force,
        required_bp_t=required,
    )
