"""One roll DOF about a symmetric, upright damaged equilibrium (#9478).

Planning screen only. See docs/domains/naval-architecture/damaged-ship-roll.md for the derivation,
assumed dynamic floodwater model, validity limits and model-test discrepancy.
GM and GZ MUST already include static free surface. Inertia includes A44 and
damping excludes the moving floodwater. No progressive flooding or breach flow.
"""

from __future__ import annotations

import math
from collections.abc import Mapping
from dataclasses import dataclass
from pathlib import Path

import numpy as np
from scipy.integrate import solve_ivp

from digitalmodel.common import validate
from digitalmodel.common.limits import strictly_below, within_limit
from digitalmodel.hydrodynamics import roll_damping_screening
from digitalmodel.hydrodynamics.diffraction.roll_damping import critical_damping
from digitalmodel.hydrodynamics.roll_damping_components import RollDampingComponents
from digitalmodel.solvers.openfoam.sloshing_coupling_analysis import (
    coupled_roll_response,
)
from digitalmodel.solvers.openfoam.sloshing_coupling_models import (
    NormalizedRollCoefficients,
)

from . import tank_sloshing
from .compartment_flooding import LostBuoyancyResult
from .damage_stability import interpolate_gz
from .damage_stability_screening import damage_gz_analysis
from .seakeeping import G, encounter_frequency, natural_roll_period
from .tank_gauging.free_surface import rectangular_free_surface_moment_kg_m
from .vessel_stability_screening import GZCurve


@dataclass(frozen=True)
class Floodwater:
    """Equivalent rectangular slack surface. Supply density in kg/m³, damping as a fraction."""

    length_m: float
    breadth_m: float
    depth_m: float
    permeability: float
    density_kg_m3: float
    slosh_damping_ratio: float


@dataclass(frozen=True)
class BargeDamping:
    """Inputs from roll_damping_screening.build_hull for its zero-speed run_case."""

    hull: roll_damping_screening.Hull
    parameters: Mapping
    citation_root: Path | None = None


@dataclass(frozen=True)
class DamagedRollResult:
    """Peak excursion and fundamental moments. Shares use the sum of magnitudes."""

    natural_period_s: float
    encounter_period_s: float
    sloshing_period_s: float
    damaged_gm_m: float
    damping_ratio: float
    linear_limit_deg: float
    linear_amplitude_deg: float
    linear_valid: bool
    integrated_amplitude_deg: float | None
    roll_amplitude_deg: float
    vanishing_angle_deg: float | None
    range_end_deg: float | None
    margin_deg: float | None
    wave_moment_nm: float
    floodwater_moment_nm: float
    wave_share: float | None
    floodwater_share: float | None
    warnings: tuple[str, ...]
    notice: str = (
        "Screening result. Verify with a qualified engineer before use. "
        "Planning only. Do not use for emergency decisions aboard or in place "
        "of damage stability rules. Dynamic floodwater transfer is assumed."
    )


def _linear_limit(curve: GZCurve, gm: float) -> float:
    """First exit from the ±10% band, including exits between GZ knots."""
    previous = 0.0
    for angle, arm in zip(curve.heel_deg[1:], curve.gz_m[1:]):
        tangent = gm * math.radians(angle)
        if not within_limit(abs(arm - tangent), 0.1 * tangent):
            slope = (1.1 if arm > tangent else 0.9) * gm
            if not previous:
                return 0.0
            left = curve.gz_at(previous) - slope * math.radians(previous)
            right = arm - slope * math.radians(angle)
            return previous + (angle - previous) * left / (left - right)
        previous = angle
    return previous


def _stability(
    displacement_t,
    damaged_gm_m,
    gz_curve,
    lost_buoyancy,
    linear_limit_deg,
    limit_angle_deg,
):
    """Use the existing damaged range analysis. A truncated table need not vanish."""
    if limit_angle_deg is not None:
        limit_angle_deg = validate.positive("limit_angle_deg", limit_angle_deg)
    if lost_buoyancy is not None:
        if gz_curve is not None or damaged_gm_m is not None:
            raise ValueError("lost_buoyancy already supplies damaged GM and GZ")
        if not isinstance(lost_buoyancy, LostBuoyancyResult):
            raise ValueError("lost_buoyancy must be a LostBuoyancyResult")
        if not math.isclose(lost_buoyancy.displacement_t, displacement_t):
            raise ValueError("displacement_t differs from lost_buoyancy")
        if lost_buoyancy.equilibrium_heel_deg != 0:
            raise ValueError("lost_buoyancy needs a stable upright equilibrium")
        gz_curve = lost_buoyancy.gz_curve
        damaged_gm_m = lost_buoyancy.gm_m
        opening = lost_buoyancy.downflooding_angle_deg
        if opening is not None:
            limit_angle_deg = min(limit_angle_deg or opening, opening)

    if gz_curve is None:
        if damaged_gm_m is None or linear_limit_deg is None:
            raise ValueError(
                "supply GZ or damaged_gm_m with a verified linear_limit_deg"
            )
        gm = validate.positive("damaged_gm_m", damaged_gm_m)
        limit = validate.positive("linear_limit_deg", linear_limit_deg)
        return gm, None, limit, None, limit_angle_deg

    if linear_limit_deg is not None:
        raise ValueError("linear_limit_deg is derived from the GZ curve")
    if not isinstance(gz_curve, GZCurve) or abs(gz_curve.gz_m[0]) > 1e-10:
        raise ValueError("GZ curve must have upright equilibrium")
    if gz_curve.heel_deg[-1] > 180:
        raise ValueError("GZ curve must end within 180 degrees")
    # The right derivative at zero of the piecewise linear interpolant.
    if damaged_gm_m is None:
        damaged_gm_m = gz_curve.gz_m[1] / math.radians(gz_curve.heel_deg[1])
    gm = validate.positive("damaged_gm_m", damaged_gm_m)
    if gz_curve.gz_m[1] <= 0:
        raise ValueError("GZ curve must be stable at zero")
    analysis = damage_gz_analysis(gz_curve, displacement_t, static_heel_deg=0.0)
    end = validate.positive("positive GZ range", analysis.range_end_deg)
    vanish = end if min(gz_curve.gz_m[1:]) <= 0 else None
    if limit_angle_deg is not None:
        end = min(end, validate.positive("limit_angle_deg", limit_angle_deg))
    return gm, gz_curve, _linear_limit(gz_curve, gm), vanish, end


def _damping(damping, stiffness, inertia, gm, period, speed):
    critical = critical_damping(stiffness, inertia, 0.0)
    warnings = ()
    if isinstance(damping, BargeDamping):
        if speed:
            raise ValueError("BargeDamping requires zero speed_m_s")
        case = roll_damping_screening.run_case(
            damping.hull, damping.parameters, damping.citation_root
        )
        if not (
            math.isclose(gm, case["GM_m"])
            and math.isclose(period, case["Tn_s"])
            and math.isclose(critical, case["critical_MNms"] * 1e6)
        ):
            raise ValueError(
                "BargeDamping must match damaged GM, inertia and stiffness"
            )
        ratio = case["pct_critical"] / 100
        warnings = (*case["flags"], *case["warnings"])
    elif isinstance(damping, RollDampingComponents):
        ratio = damping.percent_critical(stiffness, inertia, 0.0) / 100
        warnings = damping.flags
    else:
        ratio = damping
    return validate.positive("damping", ratio), critical, warnings


def _flood_response(water: Floodwater, omega: float):
    """Assumed single-mode gain relative to static heel. Return only the excess torque/rad."""
    if not isinstance(water, Floodwater):
        raise ValueError("floodwater must be Floodwater")
    breadth = validate.positive("breadth_m", water.breadth_m)
    depth = validate.positive("depth_m", water.depth_m)
    mu = validate.in_range(
        "permeability", water.permeability, 0, 1, low_inclusive=False
    )
    zeta = validate.positive("slosh_damping_ratio", water.slosh_damping_ratio)
    moment = rectangular_free_surface_moment_kg_m(
        validate.positive("length_m", water.length_m),
        breadth,
        validate.positive("density_kg_m3", water.density_kg_m3),
        fill_state="slack",
    )
    frequency = tank_sloshing.tank_natural_frequency_hz(
        tank_sloshing.SloshingInput(breadth, depth, G)
    )
    period = tank_sloshing.natural_period_s(tank_sloshing.FrequencyInput(frequency))
    r = omega * period / math.tau
    if not strictly_below(r, 0.8):
        raise ValueError("encounter frequency must be below 0.8 of sloshing frequency")
    gain = 1 / complex(1 - r * r, 2 * zeta * r)
    # EN400 pp. 4-29–30: the static term mu*g*moment is already in damaged GZ.
    excess = mu * G * moment * (gain - 1)
    if not abs(gain) or not math.isfinite(abs(excess)):
        raise ValueError("floodwater response outside numeric range")
    return period, gain, excess


@dataclass(frozen=True)
class _Equation:
    """I phi'' + B phi' + weight GZ(phi) + K phi = M cos(omega t), SI and radians."""

    curve: GZCurve
    weight: float
    inertia: float
    damping: float
    stiffness: float
    excitation: float
    omega: float
    bound_rad: float

    def rhs(self, t, state):
        angle, rate = state
        # Trial steps may straddle a terminal event. Never extrapolate GZ.
        heel = min(math.degrees(abs(angle)), self.curve.heel_deg[-1])
        gz = interpolate_gz(self.curve.heel_deg, self.curve.gz_m, heel)
        restoring = self.weight * (gz if angle >= 0 else -gz)
        torque = self.excitation * math.cos(self.omega * t)
        return rate, (
            torque - restoring - self.stiffness * angle - self.damping * rate
        ) / self.inertia

    def cycle(self, state, max_step):
        def boundary(t, y):
            return self.bound_rad - abs(y[0])

        boundary.terminal = True

        def turning_point(t, y):
            return y[1]

        period = math.tau / self.omega
        solution = solve_ivp(
            self.rhs,
            (0, period),
            state,
            method="DOP853",
            rtol=1e-9,
            atol=1e-11,
            dense_output=True,
            max_step=max_step,
            events=(boundary, turning_point),
        )
        if solution.status != 0:
            raise ValueError("integration failed or reached the roll validity limit")
        extrema = solution.y_events[1]
        peak = max(abs(solution.y[0]))
        if len(extrema):
            peak = max(peak, max(abs(extrema[:, 0])))
        if peak >= self.bound_rad:
            raise ValueError("integration reached the roll validity limit")
        return solution, float(peak)


def _steady_roll(equation: _Equation, natural_period_s: float):
    """Start at rest. Require three repeat cycles, then extract the first harmonic."""
    period = math.tau / equation.omega
    if not 0.1 <= period / natural_period_s <= 10:
        raise ValueError("encounter period outside integration limits")
    step = min(period, natural_period_s) / 32
    state = np.zeros(2)
    repeats = 0
    for _ in range(300):
        solution, peak = equation.cycle(state, step)
        final = solution.y[:, -1]
        error = math.hypot(final[0] - state[0], (final[1] - state[1]) / equation.omega)
        repeats = repeats + 1 if error <= 1e-8 + 1e-5 * peak else 0
        if repeats == 3:
            samples = solution.sol(np.arange(256) * period / 256)[0]
            return peak, complex(np.fft.rfft(samples)[1] * 2 / len(samples))
        state = final
    raise ValueError("steady periodic roll not established within 300 cycles")


def damaged_ship_roll(
    *,
    displacement_t: float,
    damping: float | RollDampingComponents | BargeDamping,
    wave_height_m: float,
    wave_period_s: float,
    heading_deg: float,
    speed_m_s: float,
    floodwater: Floodwater,
    effective_inertia_kg_m2: float | None = None,
    effective_radius_m: float | None = None,
    damaged_gm_m: float | None = None,
    gz_curve: GZCurve | None = None,
    lost_buoyancy: LostBuoyancyResult | None = None,
    linear_limit_deg: float | None = None,
    limit_angle_deg: float | None = None,
) -> DamagedRollResult:
    """Regular deep-water wave. Heading 0 following, 90 beam, 180 head seas.

    Provide one effective inertia basis, and damping as a fraction of critical,
    SI components or barge screening inputs (g=9.81). Use damaged hydrostatics
    on the same displacement basis. Supply a symmetric GZ table, a lost-buoyancy
    result, or fluid GM with an independently verified 10% linear limit. Pass
    any earlier downflooding limit as limit_angle_deg. Without GZ the end of
    positive stability cannot be inferred. See the report for assumed limits.
    """
    try:
        mass = 1000 * validate.positive("displacement_t", displacement_t)
        height = validate.non_negative("wave_height_m", wave_height_m)
        speed = validate.non_negative("speed_m_s", speed_m_s)
        heading = validate.in_range("heading_deg", heading_deg, 0, 180)
        wave = validate.positive(
            "wave frequency",
            math.tau / validate.positive("wave_period_s", wave_period_s),
        )
        slope = wave**2 * height / (2 * G)
        if not within_limit(slope, 0.1):
            raise ValueError("wave slope kH/2 exceeds 0.1")
        omega = validate.positive(
            "encounter frequency", encounter_frequency(wave, speed, heading)
        )
        if (effective_inertia_kg_m2 is None) == (effective_radius_m is None):
            raise ValueError("supply exactly one effective inertia or radius")
        if effective_inertia_kg_m2 is not None:
            inertia = validate.positive(
                "effective_inertia_kg_m2", effective_inertia_kg_m2
            )
            radius = math.sqrt(inertia / mass)
        else:
            radius = validate.positive("effective_radius_m", effective_radius_m)
            inertia = mass * radius**2
        gm, curve, linear_limit, vanish, end = _stability(
            displacement_t,
            damaged_gm_m,
            gz_curve,
            lost_buoyancy,
            linear_limit_deg,
            limit_angle_deg,
        )
        # Explicit radius overrides the beam-based default (beam is unused).
        period = validate.positive(
            "natural period", natural_roll_period(beam_m=0, gm_m=gm, kxx_m=radius)
        )
        stiffness = mass * G * gm
        ratio, critical, warnings = _damping(
            damping, stiffness, inertia, gm, period, speed
        )
        tank_period, gain, excess = _flood_response(floodwater, omega)
    except (TypeError, OverflowError, ZeroDivisionError) as exc:
        raise ValueError(f"invalid roll input: {exc}") from exc

    encounter_period = validate.positive("encounter period", math.tau / omega)
    # JMSE 14 (2026) 1829, eq. 19. Assume unit effective slope and transverse projection.
    wave_nm = (
        0.0
        if heading in (0, 180)
        else stiffness * slope * math.sin(math.radians(heading))
    )
    coefficient = NormalizedRollCoefficients(
        stiffness=-excess.real,
        damping=-excess.imag / omega,
        omega_rad_s=omega,
        reference_amplitude_rad=math.radians(1),
        frequency_support_rad_s=(omega, omega),
        amplitude_support_rad=(0, math.pi / 2),
        condition=f"Assumed unit static gain for {floodwater}, linear diagnostic only",
        normalization="per_roll_angle_and_rate",
        stiffness_unit="N.m/rad",
        damping_unit="N.m/(rad/s)",
    )
    baseline_damping = validate.positive("baseline damping", ratio * critical)
    if stiffness + coefficient.stiffness <= 0:
        raise ValueError("nonpositive total restoring stiffness")
    response = 0j
    if wave_nm:
        response = coupled_roll_response(
            inertia_kg_m2=inertia,
            restoring_nm_per_rad=stiffness,
            damping_nm_s_per_rad=baseline_damping,
            omega_rad_s=omega,
            excitation_moment_nm=wave_nm,
            coefficients=coefficient,
        ).coupled_response_rad
    linear = math.degrees(abs(response))
    # Assumed small-motion envelope, including estimated wall rise <= 20% depth.
    wall_limit = (
        0.4 * float(floodwater.depth_m) / float(floodwater.breadth_m) / abs(gain)
    )
    bound = min(math.radians(min(end or 90, 15)), wall_limit)
    integrated = None
    peak = abs(response)
    if not within_limit(linear, linear_limit):
        if curve is None:
            raise ValueError("linear_limit_deg exceeded, supply the damaged GZ curve")
        equation = _Equation(
            curve,
            mass * G,
            inertia,
            baseline_damping + coefficient.damping,
            coefficient.stiffness,
            wave_nm,
            omega,
            bound,
        )
        peak, response = _steady_roll(equation, period)
        integrated = math.degrees(peak)
        warnings = (
            *warnings,
            "Linear amplitude exceeds the 10% GZ limit. Use integrated roll.",
        )
    if not strictly_below(peak, bound):
        raise ValueError("roll reaches GZ, downflooding or small-motion validity limit")
    if end is None:
        warnings = (
            *warnings,
            "Range of stability not established without GZ or limit_angle_deg.",
        )
    elif vanish is None:
        warnings = (
            *warnings,
            "Vanishing angle not established. Margin uses available range only.",
        )
    flood_nm = abs(excess * response)
    total = validate.non_negative("moment sum", wave_nm + flood_nm)
    return DamagedRollResult(
        natural_period_s=period,
        encounter_period_s=encounter_period,
        sloshing_period_s=tank_period,
        damaged_gm_m=gm,
        damping_ratio=ratio,
        linear_limit_deg=linear_limit,
        linear_amplitude_deg=linear,
        linear_valid=integrated is None,
        integrated_amplitude_deg=integrated,
        roll_amplitude_deg=math.degrees(peak),
        vanishing_angle_deg=vanish,
        range_end_deg=end,
        margin_deg=None if end is None else end - math.degrees(peak),
        wave_moment_nm=wave_nm,
        floodwater_moment_nm=flood_nm,
        wave_share=wave_nm / total if total else None,
        floodwater_share=flood_nm / total if total else None,
        warnings=warnings,
    )
